;;; wlf-ng-test.el --- ERT test suite for wlf-ng -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests declarative layout trees, named window slots, hide/show/toggle,
;; maximize/restore, display-buffer routing, and tab-bar App workspaces.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'wlf-ng)

(ert-deftest wlf-ng-test-parse-and-build-layout ()
  "Building a nested `|' and `-' recipe should create all named slots."
  (let* ((recipe '(| (:left-size-ratio 0.25)
                     tree
                     (- (:upper-size-ratio 0.7)
                        main
                        sub)))
         (wm (wlf-ng-layout recipe
                            '((:name tree :buffer "*wlf-tree*")
                              (:name main :buffer "*wlf-main*")
                              (:name sub  :buffer "*wlf-sub*")))))
    (unwind-protect
        (progn
          (should (wlf-ng-wm-p wm))
          (should (window-live-p (wlf-ng-get-window wm 'tree)))
          (should (window-live-p (wlf-ng-get-window wm 'main)))
          (should (window-live-p (wlf-ng-get-window wm 'sub)))
          (should (eq (window-parameter (wlf-ng-get-window wm 'tree) 'wlf-ng-slot) 'tree))
          (should (eq (window-parameter (wlf-ng-get-window wm 'main) 'wlf-ng-slot) 'main))
          (should (eq (window-parameter (wlf-ng-get-window wm 'sub) 'wlf-ng-slot) 'sub))
          (should (equal (buffer-name (wlf-ng-get-buffer wm 'tree)) "*wlf-tree*"))
          (should (equal (buffer-name (wlf-ng-get-buffer wm 'main)) "*wlf-main*"))
          (should (equal (buffer-name (wlf-ng-get-buffer wm 'sub)) "*wlf-sub*")))
      (dolist (b '("*wlf-tree*" "*wlf-main*" "*wlf-sub*"))
        (when (get-buffer b) (kill-buffer b)))
      (delete-other-windows))))

(ert-deftest wlf-ng-test-hide-show-toggle-slot ()
  "Hiding a slot should delete its window; showing/toggling should restore it."
  (let* ((recipe '(| (:left-size-ratio 0.3) left main))
         (wm (wlf-ng-layout recipe
                            '((:name left :buffer "*wlf-left*")
                              (:name main :buffer "*wlf-main*")))))
    (unwind-protect
        (progn
          (should (wlf-ng-slot-live-p wm 'left))
          (should (wlf-ng-slot-live-p wm 'main))
          (wlf-ng-hide wm 'left)
          (should-not (wlf-ng-slot-live-p wm 'left))
          (should (wlf-ng-slot-live-p wm 'main))
          (wlf-ng-toggle wm 'left)
          (should (wlf-ng-slot-live-p wm 'left))
          (should (equal (buffer-name (wlf-ng-get-buffer wm 'left)) "*wlf-left*")))
      (dolist (b '("*wlf-left*" "*wlf-main*"))
        (when (get-buffer b) (kill-buffer b)))
      (delete-other-windows))))

(ert-deftest wlf-ng-test-toggle-maximize-and-restore ()
  "Maximizing a slot should leave 1 window and second toggle should restore all slots."
  (let* ((recipe '(| (:left-size-ratio 0.3) left main))
         (wm (wlf-ng-layout recipe
                            '((:name left :buffer "*wlf-l2*")
                              (:name main :buffer "*wlf-m2*")))))
    (unwind-protect
        (progn
          (should (= (length (window-list)) 2))
          (wlf-ng-toggle-maximize wm 'main)
          (should (= (length (window-list)) 1))
          (should (eq (window-parameter (selected-window) 'wlf-ng-slot) 'main))
          (wlf-ng-toggle-maximize wm 'main)
          (should (= (length (window-list)) 2))
          (should (wlf-ng-slot-live-p wm 'left))
          (should (wlf-ng-slot-live-p wm 'main)))
      (dolist (b '("*wlf-l2*" "*wlf-m2*"))
        (when (get-buffer b) (kill-buffer b)))
      (delete-other-windows))))

(ert-deftest wlf-ng-test-display-buffer-in-slot ()
  "`wlf-ng-display-buffer-in-slot' should route a buffer into the target named slot."
  (let* ((recipe '(| (:left-size-ratio 0.3) left main))
         (wm (wlf-ng-layout recipe
                            '((:name left :buffer "*wlf-l3*")
                              (:name main :buffer "*wlf-m3*"))))
         (target-buf (get-buffer-create "*wlf-routed*")))
    (unwind-protect
        (let ((win (wlf-ng-display-buffer-in-slot target-buf '((wlf-ng-slot . left)))))
          (should (window-live-p win))
          (should (eq win (wlf-ng-get-window wm 'left)))
          (should (eq (window-buffer win) target-buf)))
      (dolist (b '("*wlf-l3*" "*wlf-m3*" "*wlf-routed*"))
        (when (get-buffer b) (kill-buffer b)))
      (delete-other-windows))))

(ert-deftest wlf-ng-test-dedicated-app-workspace-lifecycle ()
  "Opening and closing a defined App should create/switch and close its tab-bar tab."
  (let* ((tabs (list (cons 'current-tab '((name . "Coding")))))
         (created nil)
         (closed nil)
         (switched-to nil)
         (opened-hook-ran nil)
         (closed-hook-ran nil)
         (tab-bar-mode t)
         (tab-bar-tabs-function (lambda () tabs))
         (wlf-ng--apps (make-hash-table :test 'eq))
         (wlf-ng--app-prev-tab (make-hash-table :test 'eq)))
    (wlf-ng-define-app 'test-app
      :tab-name "TestApp"
      :recipe '(| (:left-size-ratio 0.4) list detail)
      :slots '((:name list :buffer "*test-app-list*")
               (:name detail :buffer "*test-app-detail*"))
      :on-open (lambda (_wm) (setq opened-hook-ran t))
      :on-quit (lambda () (setq closed-hook-ran t)))
    (cl-letf (((symbol-function 'tab-bar-new-tab)
               (lambda (&rest _)
                 (setq created t)
                 (setq tabs (list (cons 'tab '((name . "Coding")))
                                  (cons 'current-tab '((name . "Coding")))))))
              ((symbol-function 'tab-bar-rename-tab)
               (lambda (name)
                 (setq tabs (list (cons 'tab '((name . "Coding")))
                                  (cons 'current-tab `((name . ,name)))))))
              ((symbol-function 'tab-bar-switch-to-tab)
               (lambda (name)
                 (setq switched-to name)
                 (setq tabs (mapcar (lambda (tab)
                                      (if (equal (alist-get 'name tab) name)
                                          (cons 'current-tab (cdr tab))
                                        (cons 'tab (cdr tab))))
                                    tabs))))
              ((symbol-function 'tab-bar-close-tab)
               (lambda (&rest _)
                 (setq closed t)
                 (setq tabs (list (cons 'current-tab '((name . "Coding"))))))))
      (unwind-protect
          (let ((wm (wlf-ng-open-app 'test-app)))
            (should created)
            (should opened-hook-ran)
            (should (wlf-ng-wm-p wm))
            (should (wlf-ng-slot-live-p wm 'list))
            (should (wlf-ng-slot-live-p wm 'detail))
            (wlf-ng-close-app 'test-app)
            (should closed)
            (should closed-hook-ran)
            (should (equal switched-to "Coding")))
        (dolist (b '("*test-app-list*" "*test-app-detail*"))
          (when (get-buffer b) (kill-buffer b)))
        (delete-other-windows)))))

(provide 'wlf-ng-test)
;;; wlf-ng-test.el ends here
