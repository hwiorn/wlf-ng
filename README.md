# wlf-ng

Modern, lightweight, zero-dependency declarative window-layout engine for Emacs 29+/31+, inspired by [`kiwanami/emacs-window-layout`](https://github.com/kiwanami/emacs-window-layout).

## Why `wlf-ng`?

`window-layout.el` was written for Emacs 23/24 before `tab-bar-mode`, `window-parameter`, `window-state-get/put`, and modern `display-buffer-alist` existed. `wlf-ng` keeps the declarative split-tree DSL and named window slots, while delegating persistence, routing, and workspace isolation directly to built-in Emacs primitives:

- **Named Slots via `window-parameter`**: survives buffer switches without brittle window-object caches.
- **Declarative Split Tree DSL**: `|` (horizontal) and `-` (vertical) with ratio, fixed size, and max-size constraints.
- **Lossless Maximize/Restore**: backed by `window-state-get` / `window-state-put`.
- **`display-buffer-alist` Integration**: route any buffer into a named slot via `wlf-ng-display-buffer-in-slot`.
- **Dedicated `tab-bar` App Workspaces**: `wlf-ng-define-app`, `wlf-ng-open-app`, `wlf-ng-close-app` isolate full-screen apps (GNUS, EMMS, Pass, Coding IDE) from each other.

## Usage

```elisp
(use-package wlf-ng
  :ensure (:host github :repo "hwiorn/wlf-ng"))

;; 1. Build a declarative coding layout
(defvar my/coding-wm
  (wlf-ng-layout
   '(| (:left-size-ratio 0.22)
       tree
       (- (:upper-size-ratio 0.72)
          main
          sub))
   '((:name tree :buffer "*dired*")
     (:name main :buffer "*scratch*")
     (:name sub  :buffer "*eshell*"))))

;; 2. Toggle or maximize slots
(wlf-ng-toggle my/coding-wm 'tree)
(wlf-ng-toggle-maximize my/coding-wm 'main)

;; 3. Route buffers via display-buffer-alist
(add-to-list 'display-buffer-alist
             '("\\*compilation\\*"
               (wlf-ng-display-buffer-in-slot)
               (wlf-ng-slot . sub)))

;; 4. Define a dedicated App workspace
(wlf-ng-define-app 'pass
  :tab-name "Pass"
  :recipe '(| (:left-size-ratio 0.45) main detail)
  :slots '((:name main :buffer "*Password-Store*"))
  :on-open (lambda (_wm) (require 'pass) (pass)))
```

## Development

```bash
make check
```
