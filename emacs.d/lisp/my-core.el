;; -*- lexical-binding: t; -*-

(require 'cl-lib)

;; Don't touch the emacs init file
(setq custom-file "~/.emacs.d/custom.el")

;; Initialize package sources
(require 'package)
(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                        ("org" . "https://orgmode.org/elpa/")
                        ("elpa" . "https://elpa.gnu.org/packages/")))
(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))

;; Initialize use-package on non-Linux platforms
(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)

;; Add additional directories to path if necessary
(if (file-directory-p "/opt/homebrew/bin")
    (add-to-list 'exec-path "/opt/homebrew/bin" t))

(provide 'my-core)
;;; my-core.el ends here
