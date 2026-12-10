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

(defun my-fit-frame-to-display (frame)
  "Shrink graphical FRAME so it fits on its display.
`default-frame-alist' asks for a large frame (see early-init.el), which
overflows small screens such as a laptop panel. Only ever shrinks, and
uses at most 75% of the display width and 80% of its height."
  (when (display-graphic-p frame)
    (let* ((max-cols (floor (* 0.75 (display-pixel-width frame))
                            (frame-char-width frame)))
           (max-rows (floor (* 0.80 (display-pixel-height frame))
                            (frame-char-height frame)))
           (cols (min (frame-width frame) max-cols))
           (rows (min (frame-height frame) max-rows)))
      (unless (and (= cols (frame-width frame)) (= rows (frame-height frame)))
        (set-frame-size frame cols rows)))))

(defun my-frame-setup-all (frame)
  "Set fonts, then fit FRAME to its display."
  (my-frame-setup frame)
  (my-fit-frame-to-display frame))

(add-hook 'after-make-frame-functions #'my-frame-setup-all)
(unless (daemonp)
  (my-frame-setup-all (selected-frame)))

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
