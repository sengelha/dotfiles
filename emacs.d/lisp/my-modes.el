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
                           cmake-ts-mode
                           c-ts-mode
                           c++-ts-mode
                           c-or-c++-ts-mode
                           bash-ts-mode
                           toml-ts-mode
                           dockerfile-ts-mode
                           go-ts-mode)))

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
                        (setq-local display-fill-column-indicator-column 80)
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
                           (setq-local display-fill-column-indicator-column 130)
                           (display-fill-column-indicator-mode))))

;; Terraform
(use-package terraform-mode)

;; C# (csharp-mode and csharp-ts-mode are built in since Emacs 29)
(defun my-csharp-setup ()
  "Settings for C# buffers."
  (setq indent-tabs-mode t)
  (setq tab-width 4))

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
    (rust-ts-mode   . ("rust-analyzer"))
    ((c-ts-mode c++-ts-mode) . ("clangd"))
    (bash-ts-mode   . ("bash-language-server"))
    (go-ts-mode     . ("gopls")))
  "Alist of major modes and the language server executables Eglot can use.")

(defun my-eglot-ensure ()
  "Start Eglot in this buffer if a language server for it is installed."
  (when (cl-some #'executable-find
                 (cdr (cl-assoc major-mode my-eglot-servers
                                :test (lambda (mode key)
                                        (memq mode (ensure-list key))))))
    (eglot-ensure)))

(use-package eglot
  :ensure nil
  :custom
  ;; Don't keep a log of every JSON-RPC message; it costs time and memory.
  (eglot-events-buffer-config '(:size 0))
  :hook ((csharp-ts-mode python-ts-mode rust-ts-mode c-ts-mode c++-ts-mode
          bash-ts-mode go-ts-mode)
         . my-eglot-ensure))

;; Apheleia: format on save, asynchronously and without moving point. It is only
;; turned on where the formatter Apheleia uses for the mode is installed. C and
;; C++ also need a .clang-format file, so clang-format's default style is never
;; imposed on someone else's project.
(defvar my-format-on-save-formatters
  '((python-ts-mode . "black")
    (rust-ts-mode   . "rustfmt")
    (go-ts-mode     . "gofmt")
    (bash-ts-mode   . "shfmt")
    (c-ts-mode      . "clang-format")
    (c++-ts-mode    . "clang-format"))
  "Alist of major modes and the formatter executable Apheleia runs for them.")

(defun my-apheleia-maybe ()
  "Enable `apheleia-mode' in this buffer if its formatter is available."
  (let ((formatter (alist-get major-mode my-format-on-save-formatters)))
    (when (and formatter
               (executable-find formatter)
               (or (not (equal formatter "clang-format"))
                   (locate-dominating-file default-directory ".clang-format")))
      (apheleia-mode 1))))

(use-package apheleia
  :commands apheleia-mode
  :hook ((python-ts-mode rust-ts-mode go-ts-mode bash-ts-mode
          c-ts-mode c++-ts-mode)
         . my-apheleia-maybe))

;; Jinx: fast just-in-time spell checking (needs the enchant library; on macOS
;; `brew install enchant pkgconf'). Skipped entirely if enchant isn't installed.
(use-package jinx
  :if (or (executable-find "enchant-2") (executable-find "enchant"))
  :custom
  ;; GUI Emacs on macOS reports the "C" locale, which Jinx would otherwise
  ;; use as its dictionary name (there is no such dictionary).
  (jinx-languages "en_US")
  :hook ((text-mode prog-mode conf-mode) . jinx-mode)
  :bind (("M-$"   . jinx-correct)
         ("C-M-$" . jinx-languages)))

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

(defun my-org-agenda-skip-unless-closed-last-7-days ()
  "Skip the current entry unless its CLOSED stamp is within the last 7 days.
The window is the 7 days ending today, starting at midnight 6 days ago.
Entries with no CLOSED stamp are skipped."
  (let* ((end (save-excursion (org-end-of-subtree t)))
         (closed (org-entry-get nil "CLOSED"))
         (start (let ((d (decode-time (time-subtract (current-time)
                                                     (days-to-time 6)))))
                  (setf (decoded-time-hour d) 0
                        (decoded-time-minute d) 0
                        (decoded-time-second d) 0)
                  (encode-time d))))
    (if (and closed
             (not (time-less-p (org-time-string-to-time closed) start)))
        nil
      end)))

(defvar my-org-roam-idea-title nil
  "Title of the idea currently being captured by `my-org-roam-idea-file'.")

(defun my-org-roam-idea-file ()
  "Prompt for an idea title and return the path of a new org-roam note for it."
  (require 'org-roam)
  (let ((title (read-string "Idea: ")))
    (setq my-org-roam-idea-title title)
    (expand-file-name
     (format "%s-%s.org"
             (format-time-string "%Y%m%d%H%M%S")
             (org-roam-node-slug (org-roam-node-create :title title)))
     org-roam-directory)))

;; Weekly summary notes: one roam note per ISO week, linked to a hub note
(defconst my-org-roam-weekly-hub-title "Weekly Summaries"
  "Title of the roam hub note that every weekly summary links to.")

(defun my-org-roam-weekly-summary ()
  "Visit this week's summary note, creating it (linked to the hub) if needed."
  (interactive)
  (require 'org-roam)
  (let* ((title (format-time-string "%G-W%V Weekly Summary"))
         (node (org-roam-node-from-title-or-alias title)))
    (if node
        (org-roam-node-visit node)
      (let ((hub (or (org-roam-node-from-title-or-alias my-org-roam-weekly-hub-title)
                     (progn (org-roam-db-sync)
                            (org-roam-node-from-title-or-alias my-org-roam-weekly-hub-title))
                     (user-error "No \"%s\" hub note found" my-org-roam-weekly-hub-title)))
            (monday (time-subtract nil (days-to-time
                                        (1- (string-to-number (format-time-string "%u")))))))
        (find-file (expand-file-name
                    (format "%s-%s.org"
                            (format-time-string "%Y%m%d%H%M%S")
                            (org-roam-node-slug (org-roam-node-create :title title)))
                    org-roam-directory))
        (insert (format ":PROPERTIES:\n:ID:       %s\n:END:\n#+title: %s\n#+filetags: :work:weekly:\n#+date: %s\n\nHub: [[id:%s][%s]]\n\n* Accomplished\n\n* Notes touched\n\n* Decisions and learnings\n\n* Carry-over\n"
                        (org-id-new) title
                        (format-time-string "[%Y-%m-%d %a]" monday)
                        (org-roam-node-id hub) (org-roam-node-title hub)))
        (save-buffer)
        (goto-char (point-min))
        (search-forward "* Accomplished\n" nil t)))))

;; org: org mode
(use-package org
  :custom
  ;; Stamp CLOSED: when a task is marked DONE so the weekly review can list it
  (org-log-done 'time)
  (org-agenda-custom-commands
   '(;; Weekly agenda (overrides the built-in "a"), plus NEXT items with no deadline
     ("a" "Weekly agenda (forward) + NEXT/WAITING"
      ((agenda "" ((org-agenda-span 7)
                   (org-agenda-start-on-weekday nil)))
       (todo "NEXT" ((org-agenda-overriding-header "NEXT (no deadline)")
                     (org-agenda-skip-function
                      '(org-agenda-skip-entry-if 'deadline))))
       (todo "WAITING")))
     ("d" "Daily agenda"
      ((agenda "" ((org-agenda-span 'day)))
       (todo "NEXT" ((org-agenda-overriding-header "NEXT (no deadline)")
                     (org-agenda-skip-function
                      '(org-agenda-skip-entry-if 'deadline))))
       (todo "WAITING")))
     ;; Weekly review: what closed in the last 7 days, then what is NEXT/WAITING
     ("w" "Weekly review"
      ((agenda "" ((org-agenda-span 7)
                   (org-agenda-start-day "-6d")
                   (org-agenda-start-on-weekday nil)
                   (org-agenda-start-with-log-mode t)
                   (org-agenda-log-mode-items '(closed))))
       (todo "DONE|CANCELLED"
             ((org-agenda-overriding-header "Completed in the last 7 days")
              (org-agenda-skip-function
               #'my-org-agenda-skip-unless-closed-last-7-days)))
       (todo "NEXT")
       (todo "WAITING")))))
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
  ;; C-c o c i: capture an idea as a new org-roam note
  (when (my-org-dir "roam")
    (require 'org-capture)
    (setf (alist-get "i" org-capture-templates nil nil #'equal)
          '("Idea" plain (file my-org-roam-idea-file)
            ":PROPERTIES:\n:ID:       %(org-id-new)\n:END:\n#+title: %(identity my-org-roam-idea-title)\n#+filetags: :work:idea:\n#+date: %U\n\n%?"
            :empty-lines 0 :unnarrowed t)))
  ;; C-c o c t: capture a task into the Inbox of agenda/todo.org
  (when (my-org-dir "agenda")
    (require 'org-capture)
    (setf (alist-get "t" org-capture-templates nil nil #'equal)
          `("Task" entry (file+headline ,(expand-file-name "todo.org" (my-org-dir "agenda")) "Inbox")
            "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n"
            :empty-lines 0)))
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((plantuml . t)))
  :bind (("C-c o l" . org-store-link)
         ("C-c o a" . org-agenda)
         ("C-c o c" . org-capture)
         ("C-c o w" . my-org-roam-weekly-summary))
  :hook
  (org-mode . (lambda ()
                (display-fill-column-indicator-mode 1)))
  (org-babel-after-execute . org-link-preview-refresh))

;; org-tidy: hide property drawers (CREATED etc.) to reduce visual noise
(use-package org-tidy
  :hook (org-mode . org-tidy-mode)
  :custom
  (org-tidy-properties-style 'invisible)
  :config
  ;; Capture templates insert property drawers, which org-tidy protects
  ;; ("Property drawer is protected in org-tidy mode"), so turn it off in
  ;; capture buffers.
  (add-hook 'org-capture-mode-hook
            (lambda () (when (bound-and-true-p org-tidy-mode)
                         (org-tidy-mode -1)))))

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
