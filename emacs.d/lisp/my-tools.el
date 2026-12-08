;; -*- lexical-binding: t; -*-

;; magit: Git interface
(use-package magit
  :bind ("C-x g" . magit-status))

;; eat: terminal emulator written in pure elisp (no native module to compile)
(use-package eat
  :unless (eq system-type 'windows-nt)
  :hook (eshell-load . eat-eshell-mode)) ; Run full-screen programs inside eshell

;; envrc: per-buffer environment from direnv's .envrc files.
;; Only enabled when direnv is installed. The envrc docs recommend
;; turning it on late in startup, so this file is loaded last.
(use-package envrc
  :if (executable-find "direnv")
  :hook (after-init . envrc-global-mode))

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

(provide 'my-tools)
;;; my-tools.el ends here
