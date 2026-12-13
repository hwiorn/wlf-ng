;;; wlf-ng.el --- Modern declarative window-layout engine for Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee <hwiorn@gmail.com>

;; Author: Tim Lee <hwiorn@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: frames, windows, layout, convenience
;; URL: https://github.com/hwiorn/wlf-ng

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `wlf-ng' is a lightweight, zero-dependency, Emacs 29+/31+ native
;; successor to `kiwanami/emacs-window-layout'.
;;
;; Instead of maintaining fragile internal window trees or conflicting
;; with modern Emacs features, `wlf-ng' builds directly on:
;;   - `window-parameter' (`wlf-ng-slot') for stable named window slots
;;   - `window-state-get' / `window-state-put' for maximize/restore snapshots
;;   - `display-buffer-alist' (`wlf-ng-display-buffer-in-slot') for slot routing
;;   - `tab-bar-mode' for per-tab layouts and dedicated App workspaces
;;
;; Example recipe:
;;
;;   (wlf-ng-layout
;;    '(| (:left-size-ratio 0.25)
;;        tree
;;        (- (:upper-size-ratio 0.72)
;;           main
;;           sub))
;;    '((:name tree :buffer "*dired*")
;;      (:name main :buffer "*scratch*")
;;      (:name sub  :buffer "*vterm*")))

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;; Preserve `wlf-ng-slot', `wlf-ng-wm-id', and `wlf-ng-locked' window parameters
;; across `window-state-get/put' and `tab-bar' workspace switches.
(add-to-list 'window-persistent-parameters '(wlf-ng-slot . writable))
(add-to-list 'window-persistent-parameters '(wlf-ng-wm-id . writable))
(add-to-list 'window-persistent-parameters '(wlf-ng-locked . writable))

(defgroup wlf-ng nil
  "Modern declarative window-layout engine."
  :group 'windows
  :prefix "wlf-ng-")

(defcustom wlf-ng-default-min-size 4
  "Minimum columns or lines when splitting a window."
  :type 'integer
  :group 'wlf-ng)

(cl-defstruct (wlf-ng-wm (:constructor wlf-ng-wm--create))
  "Window manager state for a single declarative layout instance."
  id
  recipe
  slots
  hidden-slots
  last-buffers
  last-views
  saved-maximize-state
  maximized-slot
  frame)

(cl-defstruct (wlf-ng-app (:constructor wlf-ng-app--create))
  "Definition for a dedicated `tab-bar' App workspace."
  name
  tab-name
  recipe
  slots
  on-open
  on-quit)

(defvar wlf-ng--wm-registry (make-hash-table :test 'equal)
  "Map session-unique WM ID string to its `wlf-ng-wm' instance.")

(defvar wlf-ng--next-wm-id 0
  "Monotonic counter for generating unique `wlf-ng-wm' IDs.")

(defun wlf-ng--make-wm-id ()
  "Generate a session-unique WM ID that never collides across `desktop' restores."
  (setq wlf-ng--next-wm-id (1+ wlf-ng--next-wm-id))
  (format "%d-%d" (emacs-pid) wlf-ng--next-wm-id))

(defun wlf-ng--live-frame (wm)
  "Return a live frame for WM, falling back to `selected-frame'."
  (let ((fr (and wm (wlf-ng-wm-frame wm))))
    (if (frame-live-p fr) fr (selected-frame))))

(defun wlf-ng--cleanup-deleted-frame (frame)
  "Remove WM entries owned by deleted FRAME from `wlf-ng--wm-registry'."
  (let (dead-ids)
    (maphash (lambda (id wm)
               (when (eq (wlf-ng-wm-frame wm) frame)
                 (push id dead-ids)))
             wlf-ng--wm-registry)
    (dolist (id dead-ids)
      (remhash id wlf-ng--wm-registry))))

(add-hook 'delete-frame-functions #'wlf-ng--cleanup-deleted-frame)

(defcustom wlf-ng-layout-file
  (expand-file-name "wlf-ng-layouts.eld" user-emacs-directory)
  "Optional file used to persist saved `wlf-ng' layouts."
  :type 'file
  :group 'wlf-ng)

(defvar wlf-ng--saved-layouts (make-hash-table :test 'equal)
  "Map saved layout name string to a `window-state-get' snapshot.")

(defvar wlf-ng--layouts-loaded-p nil
  "Non-nil once persisted layouts from `wlf-ng-layout-file' have been merged.")

(defun wlf-ng--ensure-saved-layouts-loaded ()
  "Merge persisted layouts from `wlf-ng-layout-file' into `wlf-ng--saved-layouts'."
  (unless wlf-ng--layouts-loaded-p
    (setq wlf-ng--layouts-loaded-p t)
    (when (file-exists-p wlf-ng-layout-file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents wlf-ng-layout-file)
          (dolist (cell (read (current-buffer)))
            (unless (gethash (car cell) wlf-ng--saved-layouts)
              (puthash (car cell) (cdr cell) wlf-ng--saved-layouts))))))))
(defvar wlf-ng--apps (make-hash-table :test 'eq)
  "Registry of defined `wlf-ng-app' workspaces keyed by symbol.")

(defvar wlf-ng--app-prev-tab (make-hash-table :test 'eq)
  "Map App symbol to the `tab-bar' tab name active before opening it.")

;;; Internal helpers

(defun wlf-ng--current-tab-name ()
  "Return the active `tab-bar' tab name, or nil if `tab-bar-mode' is off."
  (when (and (bound-and-true-p tab-bar-mode)
             (boundp 'tab-bar-tabs-function)
             (functionp tab-bar-tabs-function))
    (let ((current (cl-find-if (lambda (tab) (eq (car tab) 'current-tab))
                               (funcall tab-bar-tabs-function))))
      (alist-get 'name current))))

(defun wlf-ng-current-wm (&optional frame)
  "Return the active `wlf-ng-wm' for the live windows in FRAME, or nil.
Resolution uses the `wlf-ng-wm-id' window parameter so separate `tab-bar'
tabs stay strictly isolated even when tabs share the same name."
  (let ((fr (or frame (selected-frame))))
    (cl-some (lambda (win)
               (when-let* ((id (window-parameter win 'wlf-ng-wm-id)))
                 (gethash id wlf-ng--wm-registry)))
             (window-list fr 'no-minibuf))))

(defun wlf-ng--register-wm (wm)
  "Register WM in `wlf-ng--wm-registry' by its unique ID."
  (puthash (wlf-ng-wm-id wm) wm wlf-ng--wm-registry)
  wm)

(defun wlf-ng-slot-names (wm)
  "Return ordered list of all leaf slot symbols defined in WM's recipe."
  (let (names)
    (cl-labels ((walk (node)
                  (cond
                   ((null node) nil)
                   ((symbolp node)
                    (unless (memq node names) (push node names)))
                   ((and (consp node) (keywordp (car node)))
                    (let ((s (plist-get node :name)))
                      (when (and s (not (memq s names)))
                        (push s names))))
                   ((and (consp node) (memq (car node) '(| -)))
                    (let* ((has-props (and (consp (cadr node))
                                           (keywordp (caadr node))))
                           (children (if has-props (cddr node) (cdr node))))
                      (walk (nth 0 children))
                      (walk (nth 1 children)))))))
      (walk (wlf-ng-wm-recipe wm)))
    (nreverse names)))

(defun wlf-ng-slot-defined-p (wm slot)
  "Return non-nil if SLOT is defined in WM's slots table or recipe."
  (or (and (gethash slot (wlf-ng-wm-slots wm)) t)
      (and (memq slot (wlf-ng-slot-names wm)) t)))

(defun wlf-ng--normalize-slots (slot-specs)
  "Convert SLOT-SPECS list into a hash table keyed by slot symbol."
  (let ((tbl (make-hash-table :test 'eq)))
    (dolist (spec slot-specs)
      (cond
       ((symbolp spec)
        (puthash spec (list :name spec) tbl))
       ((and (listp spec) (plist-get spec :name))
        (puthash (plist-get spec :name) (copy-sequence spec) tbl))))
    tbl))

(defun wlf-ng--slot-spec (wm slot)
  "Return plist spec for SLOT in WM."
  (or (gethash slot (wlf-ng-wm-slots wm))
      (list :name slot)))

(defun wlf-ng--resolve-buffer (spec &optional fallback)
  "Resolve buffer object from slot SPEC, or FALLBACK."
  (let ((buf (plist-get spec :buffer)))
    (cond
     ((buffer-live-p buf) buf)
     ((stringp buf) (get-buffer-create buf))
     ((functionp buf)
      (let ((res (funcall buf)))
        (cond ((buffer-live-p res) res)
              ((stringp res) (get-buffer-create res))
              (t fallback))))
     ((buffer-live-p fallback) fallback)
     (t nil))))

(defun wlf-ng--compute-split-size (total props first-size-key first-ratio-key
                                         second-size-key second-ratio-key
                                         first-max-key second-max-key)
  "Compute pixel/char size for the first child given TOTAL and PROPS.
Returns a positive integer size for the first child, or nil for 50/50."
  (let* ((min-sz (max 2 wlf-ng-default-min-size))
         (max-allowed (max min-sz (- total min-sz)))
         (raw
          (cond
           ((plist-get props first-size-key)
            (plist-get props first-size-key))
           ((plist-get props first-ratio-key)
            (round (* total (plist-get props first-ratio-key))))
           ((plist-get props second-size-key)
            (- total (plist-get props second-size-key)))
           ((plist-get props second-ratio-key)
            (- total (round (* total (plist-get props second-ratio-key)))))
           (t nil))))
    (when raw
      (when-let* ((fmax (plist-get props first-max-key)))
        (setq raw (min raw fmax)))
      (when-let* ((smax (plist-get props second-max-key)))
        (setq raw (max raw (- total smax))))
      (max min-sz (min max-allowed raw)))))

(defun wlf-ng--prune-hidden (node hidden)
  "Return recipe NODE with slots in HIDDEN list pruned out.
Returns nil if the entire subtree is hidden."
  (cond
   ((null node) nil)
   ((symbolp node)
    (unless (memq node hidden) node))
   ((and (consp node) (memq (car node) '(| -)))
    (let* ((op (car node))
           (has-props (and (consp (cadr node)) (keywordp (caadr node))))
           (props (when has-props (cadr node)))
           (children (if has-props (cddr node) (cdr node)))
           (first-child (wlf-ng--prune-hidden (nth 0 children) hidden))
           (second-child (wlf-ng--prune-hidden (nth 1 children) hidden)))
      (cond
       ((and first-child second-child)
        (if props
            (list op props first-child second-child)
          (list op first-child second-child)))
       (first-child first-child)
       (second-child second-child)
       (t nil))))
   ((and (consp node) (keywordp (car node)))
    (let ((name (plist-get node :name)))
      (unless (memq name hidden) node)))
   (t node)))

(defun wlf-ng--build-node (wm node win)
  "Recursively split WIN according to recipe NODE, tagging leaf slots in WM."
  (cond
   ((or (symbolp node) (and (consp node) (keywordp (car node))))
    (let* ((slot (if (symbolp node) node (plist-get node :name)))
           (spec (if (symbolp node)
                     (wlf-ng--slot-spec wm slot)
                   node))
           (saved-buf (gethash slot (wlf-ng-wm-last-buffers wm)))
           (buf (or (when (buffer-live-p saved-buf) saved-buf)
                    (wlf-ng--resolve-buffer spec))))
      (set-window-parameter win 'wlf-ng-slot slot)
      (set-window-parameter win 'wlf-ng-wm-id (wlf-ng-wm-id wm))
      (when buf
        (set-window-buffer win buf)
        (puthash slot buf (wlf-ng-wm-last-buffers wm))
        (when-let* ((view (and (wlf-ng-wm-last-views wm)
                               (gethash slot (wlf-ng-wm-last-views wm)))))
          (when (eq (car view) buf)
            (let ((pt (nth 1 view))
                  (st (nth 2 view)))
              (with-current-buffer buf
                (let ((pmin (point-min))
                      (pmax (point-max)))
                  (when (integerp pt)
                    (set-window-point win (max pmin (min pmax pt))))
                  (when (integerp st)
                    (set-window-start win (max pmin (min pmax st)) t))))))))
      (when (plist-member spec :dedicated)
        (set-window-dedicated-p win (plist-get spec :dedicated)))
      win))
   ((and (consp node) (memq (car node) '(| -)))
    (let* ((op (car node))
           (horiz (eq op '|))
           (has-props (and (consp (cadr node)) (keywordp (caadr node))))
           (props (when has-props (cadr node)))
           (children (if has-props (cddr node) (cdr node)))
           (first-node (nth 0 children))
           (second-node (nth 1 children))
           (total (if horiz (window-total-width win) (window-total-height win)))
           (size (if horiz
                     (wlf-ng--compute-split-size
                      total props
                      :left-size :left-size-ratio
                      :right-size :right-size-ratio
                      :left-max-size :right-max-size)
                   (wlf-ng--compute-split-size
                    total props
                    :upper-size :upper-size-ratio
                    :lower-size :lower-size-ratio
                    :upper-max-size :lower-max-size)))
           (second-win (condition-case nil
                           (split-window win size (if horiz 'right 'below))
                         (error
                          (condition-case nil
                              (split-window win nil (if horiz 'right 'below))
                            (error nil))))))
      (if (window-live-p second-win)
          (progn
            (wlf-ng--build-node wm first-node win)
            (wlf-ng--build-node wm second-node second-win))
        ;; Frame too small to split further: degrade gracefully to primary child
        (wlf-ng--build-node wm
                            (if (wlf-ng--node-contains-slot-p second-node 'main)
                                second-node
                              first-node)
                            win))))
   (t
    (error "wlf-ng: invalid recipe node %S" node))))

(defun wlf-ng--snapshot-live-buffers (wm)
  "Record live buffers, points, and scroll starts in WM's tagged windows."
  (dolist (win (window-list (wlf-ng--live-frame wm) 'no-minibuf))
    (when-let* ((slot (window-parameter win 'wlf-ng-slot)))
      (let ((buf (window-buffer win)))
        (puthash slot buf (wlf-ng-wm-last-buffers wm))
        (when (wlf-ng-wm-last-views wm)
          (puthash slot (list buf (window-point win) (window-start win))
                   (wlf-ng-wm-last-views wm)))))))

(defun wlf-ng--clear-to-main-window (&optional frame)
  "Safely reduce FRAME to a single non-side window without side-window errors."
  (let* ((fr (or frame (selected-frame)))
         (main (or (window-main-window fr) (selected-window))))
    (when (and (window-live-p main)
               (window-parameter (selected-window) 'window-side))
      (select-window main))
    ;; Delete any side windows first so `delete-other-windows' never fails.
    (dolist (win (window-list fr 'no-minibuf))
      (when (and (window-live-p win)
                 (window-parameter win 'window-side)
                 (> (length (window-list fr 'no-minibuf)) 1))
        (delete-window win)))
    (delete-other-windows)))

(defun wlf-ng--apply (wm)
  "Rebuild window tree for WM in its frame, honoring hidden slots."
  (let* ((pruned (wlf-ng--prune-hidden (wlf-ng-wm-recipe wm)
                                       (wlf-ng-wm-hidden-slots wm))))
    (unless pruned
      (error "wlf-ng: cannot apply layout with all slots hidden"))
    (setf (wlf-ng-wm-frame wm) (wlf-ng--live-frame wm)
          (wlf-ng-wm-saved-maximize-state wm) nil
          (wlf-ng-wm-maximized-slot wm) nil)
    (wlf-ng--clear-to-main-window (wlf-ng-wm-frame wm))
    (wlf-ng--build-node wm pruned (selected-window))
    (when-let* ((main-win (wlf-ng-get-window wm 'main)))
      (select-window main-win))
    wm))

;;; Public Layout API

;;;###autoload
(defun wlf-ng-layout (recipe &optional slot-specs)
  "Build and activate a declarative window layout from RECIPE and SLOT-SPECS.
Returns a `wlf-ng-wm' instance registered for the current tab or frame."
  (wlf-ng-detach-current (selected-frame))
  (let* ((slots (wlf-ng--normalize-slots slot-specs))
         (hidden nil)
         (id (wlf-ng--make-wm-id))
         (wm (wlf-ng-wm--create
              :id id
              :recipe recipe
              :slots slots
              :hidden-slots nil
              :last-buffers (make-hash-table :test 'eq)
              :last-views (make-hash-table :test 'eq)
              :saved-maximize-state nil
              :maximized-slot nil
              :frame (selected-frame))))
    (maphash (lambda (name spec)
               (when (plist-get spec :default-hide)
                 (push name hidden)))
             slots)
    (setf (wlf-ng-wm-hidden-slots wm) hidden)
    (wlf-ng--register-wm wm)
    (wlf-ng--apply wm)
    wm))

(defun wlf-ng-get-window (wm slot)
  "Return the live window tagged with SLOT in WM's frame, or nil."
  (let ((fr (wlf-ng--live-frame wm)))
    (cl-find-if (lambda (win)
                  (eq (window-parameter win 'wlf-ng-slot) slot))
                (window-list fr 'no-minibuf))))

(defun wlf-ng-slot-live-p (wm slot)
  "Return non-nil if SLOT currently has a live window in WM."
  (window-live-p (wlf-ng-get-window wm slot)))

(defun wlf-ng-get-buffer (wm slot)
  "Return the buffer displayed in SLOT of WM, or its last recorded buffer."
  (if-let* ((win (wlf-ng-get-window wm slot)))
      (window-buffer win)
    (and wm (gethash slot (wlf-ng-wm-last-buffers wm)))))

(defun wlf-ng-set-buffer (wm slot buffer-or-name &optional select)
  "Display BUFFER-OR-NAME in SLOT of WM.
If SELECT is non-nil, also select that window.  Shows SLOT first if hidden."
  (let ((buf (if (bufferp buffer-or-name)
                 buffer-or-name
               (get-buffer-create buffer-or-name))))
    (unless (wlf-ng-slot-live-p wm slot)
      (wlf-ng-show wm slot))
    (when-let* ((win (wlf-ng-get-window wm slot)))
      (let ((was-dedicated (window-dedicated-p win)))
        (when was-dedicated
          (set-window-dedicated-p win nil))
        (set-window-buffer win buf)
        (when was-dedicated
          (set-window-dedicated-p win was-dedicated)))
      (puthash slot buf (wlf-ng-wm-last-buffers wm))
      (when select
        (select-window win))
      win)))

(defun wlf-ng--assert-slot (wm slot)
  "Signal a `user-error' if SLOT is not defined in WM."
  (unless (wlf-ng-slot-defined-p wm slot)
    (user-error "wlf-ng: slot `%s' is not defined in the current layout" slot)))

(defun wlf-ng-select (wm slot)
  "Select the window for SLOT in WM, showing it first if hidden."
  (wlf-ng--assert-slot wm slot)
  (unless (wlf-ng-slot-live-p wm slot)
    (wlf-ng-show wm slot))
  (when-let* ((win (wlf-ng-get-window wm slot)))
    (select-window win)))

(defun wlf-ng-hide (wm slot)
  "Hide SLOT in WM while preserving its last buffer.
Refuses to hide the last remaining window so layout state stays consistent."
  (wlf-ng--assert-slot wm slot)
  (let ((wins (window-list (wlf-ng--live-frame wm) 'no-minibuf))
        (win (wlf-ng-get-window wm slot)))
    (when (and win (> (length wins) 1))
      (wlf-ng--snapshot-live-buffers wm)
      (unless (memq slot (wlf-ng-wm-hidden-slots wm))
        (push slot (wlf-ng-wm-hidden-slots wm)))
      (delete-window win)))
  wm)

(defun wlf-ng-show (wm slot)
  "Show a hidden SLOT in WM and restore its buffer."
  (wlf-ng--assert-slot wm slot)
  (wlf-ng--snapshot-live-buffers wm)
  (setf (wlf-ng-wm-hidden-slots wm)
        (delq slot (wlf-ng-wm-hidden-slots wm)))
  (wlf-ng--apply wm))

(defun wlf-ng-toggle (wm slot)
  "Toggle visibility of SLOT in WM."
  (wlf-ng--assert-slot wm slot)
  (if (wlf-ng-slot-live-p wm slot)
      (wlf-ng-hide wm slot)
    (wlf-ng-show wm slot)))

(defun wlf-ng-toggle-maximize (wm &optional slot)
  "Toggle maximizing SLOT (or current window's slot) in WM.
Uses `window-state-get' / `window-state-put' for lossless restore."
  (let ((target (or slot (window-parameter (selected-window) 'wlf-ng-slot)))
        (fr (wlf-ng--live-frame wm)))
    (if (wlf-ng-wm-saved-maximize-state wm)
        (let ((state (wlf-ng-wm-saved-maximize-state wm)))
          (setf (wlf-ng-wm-saved-maximize-state wm) nil
                (wlf-ng-wm-maximized-slot wm) nil)
          (condition-case nil
              (window-state-put state (frame-root-window fr) 'safe)
            (error (wlf-ng--apply wm)))
          ;; `window-state-put' silently drops windows whose buffer was killed
          ;; while maximized; self-heal via `wlf-ng--apply' if any visible slot
          ;; is missing.
          (let* ((hidden (wlf-ng-wm-hidden-slots wm))
                 (expected (cl-remove-if (lambda (s) (memq s hidden))
                                         (wlf-ng-slot-names wm))))
            (unless (cl-every (lambda (s) (wlf-ng-slot-live-p wm s)) expected)
              (wlf-ng--apply wm))))
      (wlf-ng--snapshot-live-buffers wm)
      (setf (wlf-ng-wm-saved-maximize-state wm)
            (window-state-get (frame-root-window fr) t)
            (wlf-ng-wm-maximized-slot wm) target)
      (when-let* ((win (and target (wlf-ng-get-window wm target))))
        (select-window win))
      (wlf-ng--clear-to-main-window fr)
      (when target
        (set-window-parameter (selected-window) 'wlf-ng-slot target))
      (set-window-parameter (selected-window) 'wlf-ng-wm-id (wlf-ng-wm-id wm))))
  wm)

(defun wlf-ng-detach-current (&optional frame)
  "Detach current tab/FRAME from its `wlf-ng-wm' without affecting other tabs."
  (let* ((fr (or frame (selected-frame)))
         (wm (wlf-ng-current-wm fr)))
    (dolist (win (window-list fr 'no-minibuf))
      (set-window-parameter win 'wlf-ng-slot nil)
      (set-window-parameter win 'wlf-ng-wm-id nil))
    (when wm
      (remhash (wlf-ng-wm-id wm) wlf-ng--wm-registry))
    wm))

(defun wlf-ng--collect-ids-from-state (obj acc)
  "Recursively collect `wlf-ng-wm-id' values from window-state OBJ into ACC."
  (cond
   ((consp obj)
    (when (eq (car obj) 'wlf-ng-wm-id)
      (puthash (cdr obj) t acc))
    (wlf-ng--collect-ids-from-state (car obj) acc)
    (wlf-ng--collect-ids-from-state (cdr obj) acc))))

(defun wlf-ng-gc-dead-wms ()
  "Remove WM entries no longer referenced by any live window or `tab-bar' tab."
  (let ((alive (make-hash-table :test 'equal))
        dead-ids)
    (dolist (fr (frame-list))
      (dolist (win (window-list fr 'no-minibuf))
        (when-let* ((id (window-parameter win 'wlf-ng-wm-id)))
          (puthash id t alive)))
      (when (and (bound-and-true-p tab-bar-mode)
                 (boundp 'tab-bar-tabs-function)
                 (functionp tab-bar-tabs-function))
        (dolist (tab (funcall tab-bar-tabs-function fr))
          (wlf-ng--collect-ids-from-state (alist-get 'ws tab) alive))))
    (maphash (lambda (id _wm)
               (unless (gethash id alive)
                 (push id dead-ids)))
             wlf-ng--wm-registry)
    (dolist (id dead-ids)
      (remhash id wlf-ng--wm-registry))
    dead-ids))

(defun wlf-ng-active-wm-count ()
  "Return the number of currently active `wlf-ng-wm' instances."
  (wlf-ng-gc-dead-wms)
  (hash-table-count wlf-ng--wm-registry))

(defun wlf-ng-reset-window-sizes (wm)
  "Reset WM's window tree to the recipe's configured ratios."
  (wlf-ng--snapshot-live-buffers wm)
  (setf (wlf-ng-wm-saved-maximize-state wm) nil
        (wlf-ng-wm-maximized-slot wm) nil)
  (wlf-ng--apply wm))

;;; `display-buffer-alist' Slot Routing

(defun wlf-ng--matcher-p (matcher buf)
  "Return non-nil if BUF matches MATCHER.
MATCHER may be a regexp string, a list of major-mode symbols, or a plist
with `:regexp' and/or `:modes'."
  (let* ((buf-obj (if (bufferp buf) buf (get-buffer buf)))
         (name (if (bufferp buf) (buffer-name buf) buf)))
    (cond
     ((stringp matcher)
      (and (stringp name) (string-match-p matcher name)))
     ((and (listp matcher) (keywordp (car matcher)))
      (let ((re (plist-get matcher :regexp))
            (modes (plist-get matcher :modes)))
        (or (and re (stringp name) (string-match-p re name))
            (and modes (buffer-live-p buf-obj)
                 (with-current-buffer buf-obj
                   (apply #'derived-mode-p modes))))))
     ((listp matcher)
      (and (buffer-live-p buf-obj)
           (with-current-buffer buf-obj
             (apply #'derived-mode-p matcher))))
     ((functionp matcher)
      (funcall matcher buf))
     (t nil))))

;;;###autoload
(defun wlf-ng-make-display-rule (matcher slot &optional noselect)
  "Build a `display-buffer-alist' entry routing MATCHER to SLOT.
MATCHER may be a regexp string, a list of major-mode symbols, or a plist
`(:regexp RE :modes MODES)'.  When NOSELECT is non-nil, displaying the
buffer avoids stealing focus from the current window.
Uses a predicate condition so Emacs falls through cleanly on tabs where
no active layout defines SLOT."
  (append
   (list (lambda (buf _action)
           (and (wlf-ng--matcher-p matcher buf)
                (when-let* ((wm (wlf-ng-current-wm)))
                  (wlf-ng-slot-defined-p wm slot))))
         '(wlf-ng-display-buffer-in-slot)
         (cons 'wlf-ng-slot slot))
   (when noselect
     '((wlf-ng-noselect . t)))))

;;;###autoload
(defun wlf-ng-display-buffer-in-slot (buffer alist)
  "Display BUFFER in the named slot specified by `(wlf-ng-slot . SLOT)' in ALIST.
Intended for use as a `display-buffer-alist' action function.
Returns nil if no active layout exists or SLOT is not defined in it."
  (when-let* ((slot (alist-get 'wlf-ng-slot alist))
              (wm (wlf-ng-current-wm))
              ((wlf-ng-slot-defined-p wm slot)))
    (let ((orig-win (selected-window))
          (noselect (alist-get 'wlf-ng-noselect alist)))
      (unless (wlf-ng-slot-live-p wm slot)
        (wlf-ng-show wm slot))
      (when-let* ((win (wlf-ng-get-window wm slot)))
        (let ((was-dedicated (window-dedicated-p win)))
          (when was-dedicated (set-window-dedicated-p win nil))
          (window--display-buffer buffer win 'reuse alist)
          (when was-dedicated (set-window-dedicated-p win was-dedicated)))
        (puthash slot buffer (wlf-ng-wm-last-buffers wm))
        (when (and noselect (window-live-p orig-win))
          (select-window orig-win))
        win))))

;;; Slot Purpose-Lock & User Layout Save/Load (`emacs-purpose' inspired)

;;;###autoload
(defun wlf-ng-toggle-slot-lock (&optional slot)
  "Toggle purpose-lock (soft dedication) on SLOT (or current window's slot)."
  (interactive)
  (let* ((wm (or (wlf-ng-current-wm) (user-error "wlf-ng: no active layout")))
         (target (or slot (window-parameter (selected-window) 'wlf-ng-slot)))
         (win (and target (wlf-ng-get-window wm target))))
    (unless (window-live-p win)
      (user-error "wlf-ng: slot `%s' is not visible" target))
    (let ((locked (not (window-parameter win 'wlf-ng-locked))))
      (set-window-parameter win 'wlf-ng-locked locked)
      (set-window-dedicated-p win (if locked 'soft nil))
      (message "wlf-ng: slot `%s' %s" target (if locked "locked" "unlocked"))
      locked)))

;;;###autoload
(defun wlf-ng-save-layout (name &optional persist)
  "Save the current frame's window layout under NAME.
When PERSIST is non-nil, also write saved layouts to `wlf-ng-layout-file'."
  (interactive "sSave layout as: ")
  (let ((state (window-state-get (frame-root-window (selected-frame)) t)))
    (puthash name state wlf-ng--saved-layouts)
    (when persist
      (let ((alist nil))
        (maphash (lambda (k v) (push (cons k v) alist)) wlf-ng--saved-layouts)
        (make-directory (file-name-directory wlf-ng-layout-file) t)
        (with-temp-file wlf-ng-layout-file
          (prin1 alist (current-buffer)))))
    (message "wlf-ng: saved layout `%s'" name)
    name))

(defun wlf-ng--node-contains-slot-p (node slot)
  "Return non-nil if recipe subtree NODE contains leaf SLOT."
  (cond
   ((null node) nil)
   ((symbolp node) (eq node slot))
   ((and (consp node) (keywordp (car node))) (eq (plist-get node :name) slot))
   ((and (consp node) (memq (car node) '(| -)))
    (let* ((has-props (and (consp (cadr node)) (keywordp (caadr node))))
           (children (if has-props (cddr node) (cdr node))))
      (or (wlf-ng--node-contains-slot-p (nth 0 children) slot)
          (wlf-ng--node-contains-slot-p (nth 1 children) slot))))
   (t nil)))

(defun wlf-ng--clone-wm-for-frame (orig-wm frame)
  "Create an independent clone of ORIG-WM with a fresh session-unique ID on FRAME."
  (let* ((new-id (wlf-ng--make-wm-id))
         (clone (wlf-ng-wm--create
                 :id new-id
                 :recipe (copy-tree (wlf-ng-wm-recipe orig-wm))
                 :slots (copy-hash-table (wlf-ng-wm-slots orig-wm))
                 :hidden-slots (copy-sequence (wlf-ng-wm-hidden-slots orig-wm))
                 :last-buffers (copy-hash-table (wlf-ng-wm-last-buffers orig-wm))
                 :last-views (when (wlf-ng-wm-last-views orig-wm)
                               (copy-hash-table (wlf-ng-wm-last-views orig-wm)))
                 :saved-maximize-state nil
                 :maximized-slot nil
                 :frame frame)))
    (wlf-ng--register-wm clone)
    clone))

;;;###autoload
(defun wlf-ng-load-layout (name)
  "Restore previously saved layout NAME into the current frame.
Re-stamps restored windows with a fresh `wlf-ng-wm-id' so loading into
another tab never aliases or mutates the original tab's WM."
  (interactive
   (progn
     (wlf-ng--ensure-saved-layouts-loaded)
     (list (completing-read "Load layout: "
                            (hash-table-keys wlf-ng--saved-layouts) nil t))))
  (wlf-ng--ensure-saved-layouts-loaded)
  (let ((state (gethash name wlf-ng--saved-layouts))
        (fr (selected-frame)))
    (unless state
      (user-error "wlf-ng: unknown saved layout `%s'" name))
    (wlf-ng-detach-current fr)
    (wlf-ng--clear-to-main-window fr)
    (window-state-put state (frame-root-window fr) 'safe)
    (let* ((restored-wm (wlf-ng-current-wm fr))
           (new-wm (and restored-wm (wlf-ng--clone-wm-for-frame restored-wm fr))))
      (dolist (win (window-list fr 'no-minibuf))
        (when (window-parameter win 'wlf-ng-wm-id)
          (set-window-parameter win 'wlf-ng-wm-id
                                (and new-wm (wlf-ng-wm-id new-wm))))))
    (message "wlf-ng: loaded layout `%s'" name)
    t))

;;; Dedicated `tab-bar' App Workspaces

;;;###autoload
(cl-defun wlf-ng-define-app (name &key tab-name recipe slots on-open on-quit)
  "Register a dedicated `tab-bar' App workspace named NAME.
TAB-NAME defaults to capitalized NAME.  RECIPE and SLOTS define the
initial `wlf-ng-layout'.  ON-OPEN receives the created `wlf-ng-wm';
ON-QUIT is called with no arguments when closing the App."
  (declare (indent 1))
  (puthash name
           (wlf-ng-app--create
            :name name
            :tab-name (or tab-name (capitalize (symbol-name name)))
            :recipe recipe
            :slots slots
            :on-open on-open
            :on-quit on-quit)
           wlf-ng--apps))

(defun wlf-ng--ensure-app-tab (app-name tab-name)
  "Switch to or create `tab-bar' tab TAB-NAME for APP-NAME."
  (when (and (fboundp 'tab-bar-new-tab)
             (fboundp 'tab-bar-switch-to-tab))
    (unless (bound-and-true-p tab-bar-mode)
      (ignore-errors (tab-bar-mode 1)))
    (let* ((tabs (and (boundp 'tab-bar-tabs-function)
                      (functionp tab-bar-tabs-function)
                      (funcall tab-bar-tabs-function)))
           (cur (wlf-ng--current-tab-name))
           (exists (cl-some (lambda (tab) (equal (alist-get 'name tab) tab-name))
                            tabs)))
      (unless (equal cur tab-name)
        (puthash app-name cur wlf-ng--app-prev-tab)
        (if exists
            (tab-bar-switch-to-tab tab-name)
          (tab-bar-new-tab)
          (when (fboundp 'tab-bar-rename-tab)
            (tab-bar-rename-tab tab-name)))))))

;;;###autoload
(defun wlf-ng-open-app (name)
  "Open registered App NAME inside its dedicated `tab-bar' workspace."
  (interactive
   (list (intern (completing-read "Open App: "
                                  (hash-table-keys wlf-ng--apps) nil t))))
  (let ((app (gethash name wlf-ng--apps)))
    (unless app
      (user-error "wlf-ng: unknown app `%s'" name))
    (wlf-ng--ensure-app-tab name (wlf-ng-app-tab-name app))
    (let ((wm (or (wlf-ng-current-wm)
                  (wlf-ng-layout (wlf-ng-app-recipe app)
                                 (wlf-ng-app-slots app)))))
      (when-let* ((fn (wlf-ng-app-on-open app)))
        (funcall fn wm))
      wm)))

;;;###autoload
(defun wlf-ng-close-app (name)
  "Close dedicated `tab-bar' workspace for App NAME and restore previous tab."
  (interactive
   (list (intern (completing-read "Close App: "
                                  (hash-table-keys wlf-ng--apps) nil t))))
  (let ((app (gethash name wlf-ng--apps)))
    (unless app
      (user-error "wlf-ng: unknown app `%s'" name))
    (when-let* ((fn (wlf-ng-app-on-quit app)))
      (funcall fn))
    (let ((tab-name (wlf-ng-app-tab-name app))
          (prev (gethash name wlf-ng--app-prev-tab)))
      (when (equal (wlf-ng--current-tab-name) tab-name)
        (wlf-ng-detach-current)
        (when (fboundp 'tab-bar-close-tab)
          (let ((tabs (and (boundp 'tab-bar-tabs-function)
                           (functionp tab-bar-tabs-function)
                           (funcall tab-bar-tabs-function))))
            (when (> (length tabs) 1)
              (tab-bar-close-tab)
              (when (and prev
                         (fboundp 'tab-bar-switch-to-tab)
                         (cl-some (lambda (tab) (equal (alist-get 'name tab) prev))
                                  (funcall tab-bar-tabs-function)))
                (tab-bar-switch-to-tab prev)))))))))

(provide 'wlf-ng)
;;; wlf-ng.el ends here
