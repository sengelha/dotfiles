;; -*- lexical-binding: t; -*-

(setq inhibit-startup-message t)
(scroll-bar-mode -1)                   ; Disable visible scrollbar
(tool-bar-mode -1)                     ; Disable the toolbar
(tooltip-mode -1)                      ; Disable tooltips
(set-fringe-mode 10)                   ; Give some breathing room
(column-number-mode 1)                 ; Show column number in the mode line
(line-number-mode 1)                   ; Show line number in the mode line

;; Line numbers for code and prose, but not for treemacs, magit, terminals, org...
(dolist (hook '(prog-mode-hook text-mode-hook))
  (add-hook hook #'display-line-numbers-mode))
(add-hook 'org-mode-hook (lambda () (display-line-numbers-mode -1)))

;; Built-in conveniences
(recentf-mode 1)                       ; Remember recently opened files (used by consult-buffer)
(save-place-mode 1)                    ; Reopen files at the last cursor position
(global-auto-revert-mode 1)            ; Reload buffers when files change on disk
(delete-selection-mode 1)              ; Typing replaces the active region
(editorconfig-mode 1)                  ; Respect .editorconfig files
(when (fboundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode 1))     ; Smooth trackpad/mouse scrolling
(electric-pair-mode 1)                 ; Auto-insert matching brackets and quotes
(repeat-mode 1)                        ; Repeat commands with a single key (e.g. C-x o o)
(winner-mode 1)                        ; Undo/redo window layouts with C-c <left>/<right>
(setq use-short-answers t)             ; y/n instead of yes/no

;; Configure whitespace display
(global-whitespace-mode 1)
(setq-default whitespace-style
              '(face spaces empty tabs newline trailing space-mark tab-mark newline-mark))

;; Show menu bar on Mac (it doesn't take any space)
(cond
 ((eq system-type 'darwin)
  (menu-bar-mode 1))
 (t
  (menu-bar-mode 0)))

;; treemacs: folder tree
(use-package treemacs
  :custom
  (treemacs-expand-after-init t)
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  :hook
  ((emacs-startup . treemacs)
   (server-after-make-frame . treemacs)))

;; dired: directory editor
(use-package dired
  :ensure nil
  :custom
  (dired-dwim-target t)                           ; Copy/move to the other visible Dired window
  (dired-kill-when-opening-new-dired-buffer t)    ; Don't pile up Dired buffers
  (dired-listing-switches "-alh")                 ; Human-readable sizes
  :config
  ;; macOS ships BSD ls; GNU ls (coreutils' gls) can group directories first.
  (when-let* (((eq system-type 'darwin))
              (gls (executable-find "gls")))
    (setq insert-directory-program gls
          dired-listing-switches "-alh --group-directories-first")))

;; nerd-icons-dired: file icons in Dired
(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

;; which-key: interactive help when using C-c, etc. (built in since Emacs 30)
(use-package which-key
  :ensure nil
  :custom
  (which-key-idle-delay 0.3)
  :config
  (which-key-mode 1))

(provide 'my-ui)
;;; my-ui.el ends here
