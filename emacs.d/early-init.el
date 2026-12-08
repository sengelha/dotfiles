;;; early-init.el --- Loaded before the package system and first frame -*- lexical-binding: t -*-

;; Skip garbage collection during startup, then settle on a threshold that's
;; still higher than the 800KB default (language servers allocate a lot).
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 64 1024 1024))))

;; Configure frames before the first one is drawn, so the tool bar and
;; scroll bars never flash on screen and the size is right from the start.
(setq default-frame-alist
      (append '((width . 180)
                (height . 80)
                (tool-bar-lines . 0)
                (vertical-scroll-bars . nil)
                (horizontal-scroll-bars . nil))
              default-frame-alist))

;;; early-init.el ends here
