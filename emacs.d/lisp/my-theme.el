;; -*- lexical-binding: t; -*-

(defun my-font-candidate (&rest fonts)
  "Return existing font which first match."
  (cl-find-if (lambda (f) (find-font (font-spec :name f))) fonts))

(defun my-frame-setup (frame)
  "Set fonts when FRAME is created.
FRAME is selected while checking fonts, so the lookup uses its display (this
matters for daemon frames). Skips any face whose candidate fonts aren't
installed, instead of failing."
  (with-selected-frame frame
    (let* ((fixed-font (my-font-candidate "BlexMono Nerd Font" "Inconsolata Nerd Font" "Inconsolata" "Fira Code" "Consolas" "Menlo" "DejaVu Sans Mono"))
           (variable-font (my-font-candidate "SF Pro" "Segoe UI" "Ubuntu Sans" "Lucida Grande" "Helvetica Neue" "Helvetica" "Arial"))
           (default-height 140))
      (when fixed-font
        (set-face-attribute 'default nil
                            :family fixed-font
                            :height default-height)
        ;; Relative heights (1.0) so these faces follow the default face and
        ;; scale with `text-scale-adjust'.
        (set-face-attribute 'fixed-pitch nil
                            :family fixed-font
                            :height 1.0))
      (when variable-font
        (set-face-attribute 'variable-pitch nil
                            :family variable-font
                            :height 1.0)))))

(add-hook 'after-make-frame-functions #'my-frame-setup)
(unless (daemonp)
  (my-frame-setup (selected-frame)))

;; doom-themes: Use Doom color themes
(use-package doom-themes
  :custom
  (doom-themes-enable-bold t)
  (doom-themes-enable-italic t)
  (doom-themes-treemacs-theme "doom-colors")
  :config
  (load-theme 'doom-material t)
  (doom-themes-visual-bell-config)
  (doom-themes-treemacs-config)
  (doom-themes-org-config))

;; nerd-icons: icons used by doom-modeline and doom-themes' treemacs theme.
;; Uses the glyphs from the Nerd Font set above; if icons render as boxes,
;; run M-x nerd-icons-install-fonts once.
(use-package nerd-icons)

;; doom-modeline: Install doom modeline
(use-package doom-modeline
  :init (doom-modeline-mode 1))

;; rainbow-delimiters: colorful matching () delimiters
(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(provide 'my-theme)
;;; my-theme.el ends here
