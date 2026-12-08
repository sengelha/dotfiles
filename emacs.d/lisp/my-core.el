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
;; Prefer released packages from GNU/NonGNU ELPA over MELPA snapshots of the
;; same package (equal priorities would let the newest version win).
(setq package-archive-priorities '(("gnu" . 3) ("nongnu" . 2) ("melpa" . 1)))

(require 'use-package)
(setq use-package-always-ensure t)

;; Larger reads from subprocesses (the 4KB default slows down language servers)
(setq read-process-output-max (* 1024 1024))

;; exec-path-from-shell: on macOS, GUI Emacs doesn't inherit the shell's PATH.
;; Copy PATH (and MANPATH) from a login shell so Homebrew, ~/.local/bin, etc.
;; are visible both to Emacs and to the programs it launches.
(use-package exec-path-from-shell
  :if (and (eq system-type 'darwin)
           (or (display-graphic-p) (daemonp)))
  :config
  (exec-path-from-shell-initialize))

(provide 'my-core)
;;; my-core.el ends here
