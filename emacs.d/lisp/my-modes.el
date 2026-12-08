;; -*- lexical-binding: t; -*-

;; Tree-sitter: use the built-in *-ts-mode variants for these languages.
;; These replace the json-mode, yaml-mode, cmake-mode and rust-mode packages,
;; which are no longer needed.
;; Emacs asks before downloading a missing grammar the first time a file of
;; that type is visited (`treesit-auto-install-grammar' defaults to `ask').
(use-package treesit
  :ensure nil
  :custom
  (treesit-enabled-modes '(python-ts-mode
                           rust-ts-mode
                           csharp-ts-mode
                           yaml-ts-mode
                           json-ts-mode
                           cmake-ts-mode)))

;; LaTeX
(use-package tex
  :ensure auctex
  :config
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq-default TeX-master nil) ; Query for master file
  (add-to-list 'safe-local-variable-values '(TeX-command-extra-options . "-shell-escape"))
  (setq reftex-plug-into-AUCTeX t)
  :hook (LaTeX-mode . (lambda ()
                        (setq indent-tabs-mode nil)
                        (setq tab-width 2)
                        (setopt display-fill-column-indicator-column 80)
                        (display-fill-column-indicator-mode)
                        (turn-on-auto-fill)
                        (turn-on-reftex))))

;; PlantUML
(use-package plantuml-mode
  :custom
  (plantuml-default-exec-mode 'executable)
  (plantuml-executable-path (executable-find "plantuml")))

;; Markdown
(use-package markdown-mode
  :config
  (setq markdown-fontify-code-blocks-natively t)
  :custom-face
  (markdown-code-face ((t (:foreground "#A3BE8C" :weight extra-bold :inherit markdown-header-face))))
  :hook (markdown-mode . (lambda ()
                           (setq indent-tabs-mode nil)
                           (setq tab-width 4)
                           (setopt display-fill-column-indicator-column 130)
                           (display-fill-column-indicator-mode))))

;; Terraform
(use-package terraform-mode)

;; C# (csharp-mode and csharp-ts-mode are built in since Emacs 29)
(defun my-csharp-setup ()
  "Settings for C# buffers."
  (setq indent-tabs-mode t)
  (setq tab-width 4)
  (electric-pair-local-mode 1))

(use-package csharp-mode
  :ensure nil
  :hook ((csharp-mode csharp-ts-mode) . my-csharp-setup))

;; C# .csproj support
(use-package csproj-mode
  :mode (("\\.props\\'" . csproj-mode)))

;; Eglot: built-in LSP client. It reports through Flymake and completes through
;; corfu/orderless like everything else. Servers are only started when one is
;; installed, so visiting a file never errors out over a missing executable.
(defvar my-eglot-servers
  '((csharp-ts-mode . ("csharp-ls" "OmniSharp" "omnisharp"))
    (python-ts-mode . ("pylsp" "pyright-langserver" "basedpyright-langserver"
                       "jedi-language-server" "ruff"))
    (rust-ts-mode   . ("rust-analyzer")))
  "Alist of major modes and the language server executables Eglot can use.")

(defun my-eglot-ensure ()
  "Start Eglot in this buffer if a language server for it is installed."
  (when (cl-some #'executable-find (alist-get major-mode my-eglot-servers))
    (eglot-ensure)))

(use-package eglot
  :ensure nil
  :hook ((csharp-ts-mode python-ts-mode rust-ts-mode) . my-eglot-ensure))

;; Flymake: built-in on-the-fly diagnostics (also used by Eglot)
(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode))

(defun my-directory-candidate (&rest directories)
  "Return existing directory which first match."
  (seq-find #'file-directory-p directories))

(defun my-org-dir (subdir)
  "Return SUBDIR of the org-mode notes repository, or nil if it doesn't exist."
  (my-directory-candidate
   (expand-file-name subdir "~/proj/github/sengelha/org-mode")
   (concat "D:\\proj\\github\\sengelha\\org-mode\\" subdir)))

(defun my-org-refresh-agenda-files (&rest _)
  "Set `org-agenda-files' to every .org file under the agenda directory.
Runs before each agenda command so newly added files are picked up."
  (when-let* ((dir (my-org-dir "agenda")))
    (setq org-agenda-files (directory-files-recursively dir "\\.org\\'"))))

;; org: org mode
(use-package org
  :custom
  (org-agenda-custom-commands
   '(("d" "Daily agenda"
      ((agenda "" ((org-agenda-span 'day)))))))
  ;; Run PlantUML blocks without prompting; ask before running any other language
  (org-confirm-babel-evaluate (lambda (lang _body) (not (string= lang "plantuml"))))
  (org-image-max-width 'window)
  (org-plantuml-exec-mode 'plantuml)
  (org-plantuml-executable-path (executable-find "plantuml"))
  (org-startup-with-inline-images t)
  :init
  (advice-add 'org-agenda :before #'my-org-refresh-agenda-files)
  :config
  (my-org-refresh-agenda-files)
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((plantuml . t)))
  :bind (("C-c o l" . org-store-link)
         ("C-c o a" . org-agenda)
         ("C-c o c" . org-capture))
  :hook
  (org-mode . (lambda ()
                (display-fill-column-indicator-mode 1)))
  (org-babel-after-execute . org-link-preview-refresh))

;; org-journal: Journaling (only when the journal directory exists)
(use-package org-journal
  :if (my-org-dir "journal")
  :bind
  ("C-c o j" . org-journal-new-entry)
  :custom
  (org-journal-date-prefix "#+title: ")
  (org-journal-file-format "%Y-%m-%d.org")
  (org-journal-dir (my-org-dir "journal"))
  (org-journal-date-format "%A, %d %B %Y"))

;; org-roam: Personal knowledge base (only when the roam directory exists)
(use-package org-roam
  :if (my-org-dir "roam")
  :custom
  (org-roam-completion-everywhere t)
  (org-roam-directory (my-org-dir "roam"))
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         :map org-mode-map
         ("C-M-i" . completion-at-point))
  :config
  (org-roam-db-autosync-mode))

;; clang-format: Allow formatting files with clang-format
(use-package clang-format)

(provide 'my-modes)
;;; my-modes.el ends here
