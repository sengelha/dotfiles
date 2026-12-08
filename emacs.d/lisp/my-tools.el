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

(provide 'my-tools)
;;; my-tools.el ends here
