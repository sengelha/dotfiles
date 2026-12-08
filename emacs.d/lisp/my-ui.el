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

;; vertico: minibuffer completion
(use-package vertico
  :config
  (setq vertico-cycle t)
  (setq vertico-resize nil)
  (vertico-mode 1))

;; consult: search and navigate via completing-read
(use-package consult
  :bind (("C-x b" . consult-buffer)    ; Buffers, recent files and bookmarks
         ("M-y"   . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-s l" . consult-line)
         ("M-s r" . consult-ripgrep)))

;; corfu: in-buffer completion
(use-package corfu
  :init
  (global-corfu-mode)
  (corfu-history-mode))

;; emacs: additional completion-related settings
(use-package emacs
  :custom
  (tab-always-indent 'complete)
  (text-mode-ispell-word-completion nil)
  (read-extended-command-predicate #'command-completion-default-include-p))

;; orderless: use `orderless' completion style.
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))
                                   (eglot (styles orderless))
                                   (eglot-capf (styles orderless))))
  (completion-category-defaults nil) ;; Disable defaults, use our settings
  (completion-pcm-leading-wildcard t)) ;; Emacs 31: partial-completion behaves like substring

;; marginalia: Provide helpful annotations next to completion candidates
(use-package marginalia
  :config
  (marginalia-mode 1))

;; cape
(use-package cape
  :bind ("C-c p" . cape-prefix-map) ;; Alternative key: M-<tab>, M-p, M-+
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block))

;; embark: mini-buffer actions rooted in keymaps
(use-package embark
  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  ;; only need to install it, embark loads it after consult if found
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; which-key: interactive help when using C-c, etc. (built in since Emacs 30)
(use-package which-key
  :ensure nil
  :custom
  (which-key-idle-delay 0.3)
  :config
  (which-key-mode 1))

;; savehist: Persist history over Emacs restarts
(use-package savehist
  :init
  (savehist-mode))

;; helpful: Better help
(use-package helpful
  :bind
  ([remap describe-function] . helpful-function)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key] . helpful-key))

;; keyfreq: Track which commands I use; show with M-x keyfreq-show
(use-package keyfreq
  :config
  (keyfreq-mode 1)
  (keyfreq-autosave-mode 1))

(provide 'my-ui)
;;; my-ui.el ends here
