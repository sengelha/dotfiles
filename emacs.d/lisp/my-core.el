;; -*- lexical-binding: t; -*-

(require 'cl-lib)

;; Keep Customize output out of init.el, but still load it
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file 'noerror 'nomessage)

;; Package sources. package.el and use-package are built in (Emacs 29+) and
;; packages are activated automatically before init.el runs, so no explicit
;; `package-initialize' or bootstrap is needed. use-package refreshes the
;; archive contents on demand when it has to install something.
(require 'package)
(setq package-archives '(("gnu"    . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa"  . "https://melpa.org/packages/")))

(require 'use-package)
(setq use-package-always-ensure t)

;; Add additional directories to path if necessary
(if (file-directory-p "/opt/homebrew/bin")
    (add-to-list 'exec-path "/opt/homebrew/bin" t))

(provide 'my-core)
;;; my-core.el ends here
