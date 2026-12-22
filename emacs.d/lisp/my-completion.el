;; -*- lexical-binding: t; -*-

;; vertico: minibuffer completion
(use-package vertico
  :config
  (setq vertico-cycle t)
  (setq vertico-resize nil)
  (vertico-mode 1))

;; consult: search and navigate via completing-read
(use-package consult
  :bind (("C-x b"   . consult-buffer)         ; Buffers, recent files and bookmarks
         ("C-x C-r" . consult-recent-file)
         ("C-x p b" . consult-project-buffer)
         ("M-y"     . consult-yank-pop)
         ("M-g g"   . consult-goto-line)
         ("M-g i"   . consult-imenu)
         ("M-g o"   . consult-outline)
         ("M-s l"   . consult-line)
         ("M-s g"   . consult-grep)
         ("M-s f"   . consult-fd)
         ("M-s r"   . consult-ripgrep))
  :init
  ;; Show xref results (M-., M-?) through consult, with previews
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref))

;; corfu: in-buffer completion
(use-package corfu
  :custom
  (corfu-auto t)                ; Pop up completions without pressing TAB
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  :init
  (global-corfu-mode)
  (corfu-history-mode)
  (corfu-popupinfo-mode))       ; Show documentation next to the candidate

;; No auto-popup while writing prose: completion there is on demand only
;; (TAB, via `tab-always-indent', or C-M-i).
(dolist (hook '(markdown-mode-hook gfm-mode-hook))
  (add-hook hook (lambda () (setq-local corfu-auto nil))))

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

;; nerd-icons-completion: icons for files, buffers, etc. in the minibuffer
(use-package nerd-icons-completion
  :after marginalia
  :config
  (nerd-icons-completion-mode 1)
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup))

;; nerd-icons-corfu: icons for the kind of each in-buffer completion candidate
(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;; cape: extra completion-at-point sources. Functions added with a depth are
;; tried in order of increasing depth; `cape-dabbrev' goes last so that its
;; word-soup candidates never drown out better sources (Eglot, file names...).
(use-package cape
  :bind ("C-c p" . cape-prefix-map) ;; Alternative key: M-<tab>, M-p, M-+
  :init
  (add-hook 'completion-at-point-functions #'cape-file 50)
  (add-hook 'completion-at-point-functions #'cape-elisp-block 60)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 90))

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

;; savehist: Persist history over Emacs restarts
(use-package savehist
  :init
  (savehist-mode))

(provide 'my-completion)
;;; my-completion.el ends here
