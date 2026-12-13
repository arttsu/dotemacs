(require 'cl-lib)

(defun my-emacs/macos-p ()
  (eq system-type 'darwin))

(defun my-emacs/linux-p ()
  (eq system-type 'gnu/linux))

(defun my-emacs/windows-p ()
  (eq system-type 'windows-nt))

(defun my-emacs/slug (text &optional maxlen separator)
  (let ((separator (or separator "_")))
    (unless (member separator '("_" "-"))
      (error "SEPARATOR must be \"_\" or \"-\""))
    (unless (or (null maxlen) (and (integerp maxlen) (> maxlen 0)))
      (error "MAXLEN must be a positive integer"))
    (let* ((parts (split-string (downcase (string-trim text))
                                "[^[:alnum:]]+" t))
           (s (if parts (mapconcat #'identity parts separator) "untitled")))
      (if (and maxlen (> (length s) maxlen))
          (string-trim-right (substring s 0 maxlen)
                             (concat (regexp-quote separator) "+"))
        s))))

(use-package emacs
  :custom
  (create-lockfiles nil)
  (make-backup-files nil)

  (inhibit-startup-message t)
  (initial-major-mode 'text-mode)
  (initial-scratch-message "✅ All systems go! 🚀🪐✨")

  (indent-tabs-mode nil)
  (tab-width 4)
  (require-final-newline t)

  (split-width-threshold 160)
  (split-height-threshold nil)

  (read-process-output-max (* 1024 1024))
  (process-adaptive-read-buffering nil)
  (gc-cons-threshold (* 100 1024 1024))
  (gc-cons-percentage 0.2)

  (epg-pinentry-mode 'loopback)
  (epa-file-encrypt-to (list my-email))

  (custom-file my-custom-file)
  (visible-bell t)
  (global-auto-revert-non-file-buffers t)
  (save-interprogram-paste-before-kill t)
  (disabled-command-function nil)

  :init
  ;; TODO: Extract both macOS specific setting and repeat maps.
  ;; Make right option behave like AltGr, so that EurKEY layout works properly.
  (when (my-emacs/macos-p)
    (setq mac-right-option-modifier 'none))

  (defvar-keymap my-emacs/find-next-file-repeat-map
    :repeat t
    "]" #'my-emacs/find-next-file
    "[" #'my-emacs/find-previous-file)

  (defvar-keymap tab-bar-history-repeat-map
    :repeat t
    "<left>" #'tab-bar-history-back
    "<right>" #'tab-bar-history-forward)

  :config
  (scroll-bar-mode -1)
  (tool-bar-mode -1)
  (menu-bar-mode -1)
  (tooltip-mode -1)

  (tab-bar-mode +1)
  (tab-bar-history-mode +1)

  (global-subword-mode +1)

  (delete-selection-mode +1)

  (repeat-mode +1)

  (global-auto-revert-mode +1)

  (fset 'yes-or-no-p 'y-or-n-p)

  (when (my-emacs/windows-p)
    (set-language-environment "UTF-8"))

  (when (and my-ui-default-font my-ui-default-font-height)
    (set-face-attribute 'default nil :font my-ui-default-font :height my-ui-default-font-height)
    (set-frame-font my-ui-default-font nil t))

  (when my-ui-default-emoji-font
    (set-fontset-font t 'unicode my-ui-default-emoji-font nil 'append))
  :hook
  (prog-mode . display-line-numbers-mode)
  (emacs-lisp-mode . flymake-mode)

  :bind (:map global-map
              ("M-z" . zap-up-to-char)
              ("M-Z" . zap-to-char)

              ("C-M-; d" . duplicate-dwim)

              ("C-c d h" . erase-buffer)

              ("M-g w" . forward-to-word)
              ("M-g W" . backward-to-word)

              ;; TODO: Bind custom commands separately.
              ("<f8>" . my-emacs/pop-mark)

              ("M-g ]" . my-emacs/find-next-file)
              ("M-g [" . my-emacs/find-previous-file)

              ("C-M-<return>" . tab-bar-switch-to-tab)

              ("<f5>" . (lambda () (interactive) (setq prefix-arg 0)))))

(defun my-emacs/find-next-file-cycle (&optional backward)
  (unless buffer-file-name
    (user-error "Current buffer is not visiting a file"))
  (let* ((file (expand-file-name buffer-file-name))
         (directory-listing-full (directory-files (file-name-directory file) t))
         (directory-listing-clean (cl-remove-if #'file-directory-p directory-listing-full))
         (pos (cl-position file directory-listing-clean :test #'equal)))
    (unless pos
      (user-error "Current file is not in the directory listing"))
    (let* ((next-file-pos (mod (+ pos (if backward -1 1)) (length directory-listing-clean)))
           (next-file (nth next-file-pos directory-listing-clean)))
      (find-file next-file))))

(defun my-emacs/find-next-file ()
  (interactive)
  (my-emacs/find-next-file-cycle))

(defun my-emacs/find-previous-file ()
  (interactive)
  (my-emacs/find-next-file-cycle t))

(defun my-emacs/pop-mark ()
  (interactive)
  (set-mark-command '(4)))

(when (my-emacs/macos-p)
  (use-package exec-path-from-shell
    :ensure
    :config
    (exec-path-from-shell-initialize)
    ;; TODO: Don't hardcode variables to copy. Define a list in local.el and copy them in a loop.
    (exec-path-from-shell-copy-env "JAVA_HOME")))

(use-package modus-themes
  :ensure
  :custom
  (modus-themes-italic-constructs t)
  (modus-themes-org-blocks 'gray-background)
  (modus-themes-headings '((0 . (ultrabold 1.9))
                           (1 . (ultrabold 1.7))
                           (2 . (extrabold 1.5))
                           (3 . (extrabold 1.3))
                           (4 . (extrabold 1.1))
                           (t . (extrabold))))
  (modus-themes-variable-pitch-ui t))

(defun my-modus-themes/set-default-theme ()
  (and my-ui-default-modus-theme (modus-themes-load-theme my-ui-default-modus-theme)))

(add-hook 'elpaca-after-init-hook #'my-modus-themes/set-default-theme)

(defun my-modus-themes/toggle ()
  (interactive)
  (let ((theme (if (eq (modus-themes-get-current-theme) my-ui-default-modus-theme)
                   my-ui-other-modus-theme ;; TODO: Can be nil?
                 my-ui-default-modus-theme)))
    (modus-themes-load-theme theme)))

(define-key global-map (kbd "<f9> t") #'my-modus-themes/toggle)

(use-package super-save
  :ensure
  :custom
  (super-save-all-buffers t)
  (super-save-auto-save-when-idle t)
  (super-save-delete-trailing-whitespace nil)
  (super-save-silent t)
  (super-save-exclude '(".gpg" ".sbt" "project/"))
  (auto-save-default nil)
  :config
  (add-to-list 'super-save-triggers 'ace-window) ; Must be before enabling 'super-save-mode'!
  (super-save-mode +1))

(use-package transient
  :ensure)

(use-package magit
  :ensure
  :bind (:map global-map
              ("C-c g" . magit-file-dispatch)))

(use-package savehist
  :config
  (savehist-mode))

(use-package project
  :config
  (add-to-list 'project-switch-commands '(project-dired "Dired" "<return>") t))

(use-package dired
  :custom
  (dired-dwim-target t)
  (insert-directory-program (cond ((my-emacs/windows-p) insert-directory-program)
                                  ((my-emacs/macos-p) (or (executable-find "gls") "ls"))
                                  (t "ls")))
  (dired-listing-switches (cond ((my-emacs/windows-p) dired-listing-switches)
                                (t "-alh --group-directories-first")))
  :bind (:map global-map
              ("<f7>" . dired-jump))
  :bind (:map dired-mode-map
              ("<tab>" . dired-find-file-other-window)))

(use-package hydra
  :ensure)

(with-eval-after-load 'hydra
  (defhydra my-emacs/jump-to (:exit t)
    "Jump to"
    ("h" (find-file "~/") "home" :column "File System")
    ("d" (find-file "~/Documents") "Documents")
    ("D" (find-file "~/Downloads") "Downloads")
    ("l" (find-file "~/lib") "Lib")
    ("v" (find-file "~/media") "Media")
    ("V" (find-file "~/my-media") "My media")
    ("s" (find-file "~/stash") "Stash")
    ("o" (find-file "~/org") "Org" :column "Org")
    ("n" (find-file "~/org/notes") "Notes")
    ("p" (find-file "~/org/agenda/projects") "Projects")
    ("a" (find-file "~/org/agenda/areas") "Areas")
    ("i" (find-file "~/org/agenda/inbox.org") "Inbox")
    ("x" scratch-buffer "Scratch" :column "Emacs")
    ("c" (find-file "~/.emacs.d/config.org") "Config")
    ("m" (switch-to-buffer "*Messages*") "Messages"))

  (define-key global-map (kbd "C-c j") #'my-emacs/jump-to/body))

(use-package easysession
  :ensure (:host github :repo "jamescherti/easysession.el")
  :custom
  (easysession-mode-line-misc-info t)
  (easysession-save-interval 60)
  (easysession-buffer-list-function #'my-easysession/visible-buffer-list)
  (easysession-switch-to-exclude-current t)
  :init
  (add-hook 'emacs-startup-hook #'easysession-load-including-geometry 102)
  (add-hook 'emacs-startup-hook #'easysession-save-mode 103)
  :hook
  (easysession-new-session . my-easysession/do-reset)
  :config
  (require 'my-easysession)
  :bind (:map global-map
              ("<f12> <f12>" . easysession-switch-to)
              ("<f12> s" . easysession-save)
              ("<f12> k" . easysession-delete)
              ("<f12> r" . easysession-rename)
              ("<f12> x" . my-easysession/reset)
              ("<f12> m" . my-easysession/switch-to-main)))

(defun my-easysession/visible-buffer-list ()
  (let ((visible-buffers '()))
    (dolist (buffer (buffer-list))
      (when (and (buffer-live-p buffer)
                 (or ;; Exception: The scratch buffer
                  (string= (buffer-name buffer) "*scratch*")
                  ;; Windows
                  (get-buffer-window buffer 'visible)
                  ;; Tab-bar windows
                  (and (bound-and-true-p tab-bar-mode)
                       (fboundp 'tab-bar-get-buffer-tab)
                       (tab-bar-get-buffer-tab buffer t nil))))
        (push buffer visible-buffers)))
    visible-buffers))

(defun my-easysession/exists-p (name)
  (file-exists-p (expand-file-name (format "easysession/%s" name) user-emacs-directory)))

(defun my-easysession/do-reset ()
  (when (and (boundp 'tab-bar-mode) tab-bar-mode)
    (tab-bar-close-other-tabs)
    (tab-bar-rename-tab ""))
  (delete-other-windows)
  (scratch-buffer))

(defun my-easysession/reset ()
  (interactive)
  (when (yes-or-no-p "Reset the current session?")
    (my-easysession/do-reset)))

(defun my-easysession/switch-to-main ()
  (interactive)
  (easysession-switch-to "main"))

(use-package ace-window
  :ensure
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?k ?l))
  (aw-scope 'frame)
  :bind
  ("M-o" . ace-window))

(use-package pulsar
  :ensure
  :demand
  :custom
  (pulsar-delay 0.055)
  (pulsar-iterations 10)
  (pulsar-face 'pulsar-green)
  (pulsar-region-face 'pulsar-yellow)
  (pulsar-highlight-face 'pulsar-magenta)
  :config
  (pulsar-global-mode +1)
  :bind (:map global-map
              ("C-x l" . pulsar-pulse-line)
              ("C-x L" . pulsar-highlight-temporarily)))

(use-package transpose-frame
  :ensure)

(use-package vertico
  :ensure
  :demand
  :custom
  (vertico-cycle t)
  :config
  (vertico-mode +1)
  (vertico-multiform-mode +1)
  (add-to-list 'vertico-multiform-categories '(jinx grid (vertico-grid-annotate . 20)))
  (add-to-list 'vertico-multiform-categories '(consult-ripgrep buffer indexed))
  :bind (:map vertico-map
              ("C-;" . vertico-quick-insert)))

(use-package orderless
  :ensure
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package corfu
  :ensure
  :demand
  :custom
  (corfu-cycle t)
  (corfu-auto t)
  (corfu-auto-prefix 2)
  (corfu-auto-delay 0.3)
  (corfu-quit-at-boundary 'separator)
  (corfu-quit-no-match t)
  :config
  (global-corfu-mode +1)
  (corfu-history-mode +1)
  :bind (:map corfu-map
              ("C-SPC" . corfu-insert-separator)
              ("C-;" . corfu-quick-select)))

(use-package consult
  :ensure
  :config
  ;; Don't live-preview buffers to avoid triggering package loading (especially Org).
  (consult-customize consult-buffer :preview-key "M-.")
  :bind (:map global-map
              ("C-x b" . consult-buffer)
              ("C-x 4 b" . consult-buffer-other-window)
              ("C-x t b" . consult-buffer-other-tab)
              ("C-x 5 b" . consult-buffer-other-frame)
              ("C-x p b" . consult-project-buffer)
              ("M-g M-g" . consult-goto-line)
              ("M-g i" . consult-imenu)
              ("M-g I" . consult-imenu-multi)
              ("M-g o" . consult-org-heading)
              ("M-g !" . consult-flymake)
              ("M-s l" . consult-line)
              ("M-s k" . consult-keep-lines)
              ("M-s f" . consult-focus-lines)
              ("M-s r" . consult-ripgrep))
  :bind (:map isearch-mode-map
              ("M-l" . consult-line)))

(use-package avy
  :ensure
  :custom
  (avy-single-candidate-jump t)
  :bind (:map global-map
              ("C-;" . avy-goto-char-timer)
              ("M-;" . avy-pop-mark)
              ("M-g g" . avy-goto-line)
              ("M-g G" . avy-goto-end-of-line)
              ("M-g h" . avy-org-goto-heading-timer)
              ("M-g s" . avy-goto-word-1)
              ("C-M-; c" . avy-copy-line)
              ("C-M-; C" . avy-copy-region)
              ("C-M-; m" . avy-move-line)
              ("C-M-; M" . avy-move-region)
              ("C-M-; k" . avy-kill-whole-line)
              ("C-M-; K" . avy-kill-region)
              ("C-M-; s" . avy-kill-ring-save-whole-line)
              ("C-M-; S" . avy-kill-ring-save-region))
  :bind (:map isearch-mode-map
              ("C-;" . avy-isearch)))

(use-package link-hint
  :ensure
  :bind (:map global-map
              ("C-c f" . link-hint-open-link)
              ("C-c y" . link-hint-copy-link)))

(use-package smartparens
  :ensure
  :custom
  (sp-highlight-pair-overlay nil)
  :config
  (require 'smartparens-config)
  :hook
  (prog-mode . smartparens-mode)
  :bind (:map smartparens-mode-map
              ("C-<right>" . sp-forward-slurp-sexp)
              ("C-<left>" . sp-backward-slurp-sexp)
              ("M-<right>" . sp-forward-barf-sexp)
              ("M-<left>" . sp-backward-barf-sexp)
              ("M-a" . sp-beginning-of-sexp)
              ("M-e" . sp-end-of-sexp)
              ("C-M-u" . sp-up-sexp)
              ("C-M-S-u" . sp-backward-up-sexp)
              ("C-M-d" . sp-down-sexp)
              ("C-M-S-d" . sp-backward-down-sexp)
              ("C-c p u" . sp-unwrap-sexp)
              ("C-c p (" . sp-wrap-round)
              ("C-c p [" . sp-wrap-square)
              ("C-c p {" . sp-wrap-curly)
              ("C-c p r" . sp-rewrap-sexp)))

(use-package rainbow-delimiters
  :ensure
  :hook
  (prog-mode . rainbow-delimiters-mode))

(use-package crux
  :ensure
  :commands (crux-open-with)
  :init
  (with-eval-after-load 'dired
    (define-key dired-mode-map (kbd "o") #'crux-open-with))
  :bind (:map global-map
              ("C-o" . crux-smart-open-line)
              ("C-S-o" . crux-smart-open-line-above)
              ("C-^" . crux-top-join-line)

              ("C-M-; D" . crux-duplicate-and-comment-current-line-or-region)

              ("C-x 4 !" . crux-delete-file-and-buffer)))

(use-package whole-line-or-region
  :ensure
  :demand
  :config
  (whole-line-or-region-global-mode +1)
  :bind (:map global-map
              ("M-/" . whole-line-or-region-comment-dwim)))

(use-package multiple-cursors
  :ensure
  :bind (:map global-map
              ("C-c k l" . mc/edit-lines)
              ("C-+" . mc/mark-next-like-this)
              ("C-c k m" . mc/mark-all-dwim)
              ("C-S-<mouse-1>" . mc/add-cursor-on-click)
              ("C-<return>" . set-rectangular-region-anchor)))

(use-package expand-region
  :ensure
  :bind (:map global-map
              ("C-=" . er/expand-region)))

(use-package iy-go-to-char
  :ensure (:host github :repo "arttsu/iy-go-to-char")
  :bind (:map global-map
              ("M-g f" . iy-go-to-char)
              ("M-g F" . iy-go-to-char-backward)
              ("M-g t" . iy-go-up-to-char)
              ("M-g T" . iy-go-up-to-char-backward)
              ("M-g ;" . iy-go-to-or-up-to-continue)
              ("M-g ," . iy-go-to-or-up-to-continue-backward)))

(use-package rg
  :ensure
  :bind (:map global-map
              ("M-s R" . rg-menu)

              ("C-x p g" . rg-dwim-project-dir)
              ("C-x p G" . rg-project)))

(when my-jinx/languages
  (use-package jinx
    :ensure
    :custom
    (jinx-languages my-jinx/languages)
    :hook
    (emacs-startup . global-jinx-mode)
    :bind (:map global-map
                ("M-$" . jinx-correct)
                ("C-M-$" . jinx-languages))))

(when (executable-find "ledger")
  (use-package ledger-mode
    :ensure
    :custom
    (ledger-default-date-format "%Y-%m-%d")
    (ledger-post-amount-alignment-column 80)
    :config
    (ledger-reports-add "assets" "%(binary) -f %(ledger-file) bal ^Assets --real")
    (ledger-reports-add "budget" "%(binary) -f %(ledger-file) bal ^Envelopes:Budget ^Envelopes:Funds")
    (ledger-reports-add "commitments" "%(binary) -f %(ledger-file) bal ^Envelopes:Committed --pivot category --sort display_total --invert")
    (ledger-reports-add "consumables" "%(binary) -f %(ledger-file) bal ^Expenses:Consumables --pivot category --sort display_total --invert")
    (ledger-reports-add "last-month-expenses" "%(binary) -f %(ledger-file) --invert --period 'last month' --sort display_total bal ^Expenses")))

(use-package org
  :ensure
  :custom
  (org-startup-indented t)
  (org-startup-with-link-previews t)
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  (org-use-sub-superscripts '{})
  (org-fold-catch-invisible-edits 'show-and-error)
  (org-special-ctrl-a/e t)
  (org-use-speed-commands t)
  (org-confirm-babel-evaluate nil)
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  (org-log-done 'time)
  (org-priority-lowest 69)
  (org-priority-default 68)
  (org-refile-use-outline-path t)
  (org-outline-path-complete-in-steps nil)
  (org-refile-targets '((org-agenda-files :tag . "refile")))
  (org-tags-exclude-from-inheritance '("refile" "agenda" "project" "area" "sort" "commit"))
  (org-attach-id-dir (expand-file-name "attachments" my-org/dir))
  (org-attach-auto-tag nil)
  (org-attach-use-inheritance t)
  (org-agenda-hide-tags-regexp (rx (or "project" "area" "ATTACH")))

  :init
  (require 'org-capture)
  :config
  (require 'org-id)
  (require 'org-attach)
  (require 'org-mouse)
  (add-hook 'org-after-todo-state-change-hook #'my-org/remove-prio-when-done -10)
  (add-hook 'org-after-todo-state-change-hook #'my-org/revert-wont-do -10)
  (add-hook 'org-after-refile-insert-hook #'my-org/format-buffer)
  (add-hook 'org-mode-hook #'visual-line-mode)
  (add-hook 'org-babel-after-execute-hook #'org-link-preview-refresh)
  (org-babel-do-load-languages 'org-babel-load-languages
                               '((shell . t)
                                 (gnuplot . t)))
  (add-to-list 'display-buffer-alist
               `(,(rx (or "*Org Agenda*" "*Agenda Commands*"))
                 display-buffer-in-side-window
                 (side . right)
                 (slot . 0)
                 (window-parameters . ((no-delete-other-windows . t)))
                 (window-width . 100)
                 (dedicated . t)))
  :bind (:map global-map
              ("C-c c" . org-capture)
              ("C-c a" . org-agenda)
              ("C-c l" . org-store-link)
              ("C-c o c p" . my-org/create-project)
              ("C-c o c a" . my-org/create-area)
              ("C-c o c n" . my-org/create-notes))
  :bind (:map org-mode-map
              ("C-c C-S-w" . my-org/refile-note)
              ("C-c M-W" . my-org/refile-copy-note)
              ("C-c o s" . my-org/sort-entries)
              ("C-c o f" . my-org/format-buffer)
              ("C-c o C-i" . org-id-get-create)
              ("C-c o t" . my-org/touch-heading)
              ("C-c o x" . my-org/complete-as-wont-do)
              ("C-c o z" . my-org/archive-project))
  :bind (:map org-capture-mode-map
              ("C-c C-S-w" . my-org/refile-capture-note)))

(defconst my-org/default-timestamp "[1900-01-01 Mon 00:00]")

(defun my-org/require-at-heading ()
  (unless (org-at-heading-p) (user-error "The cursor must be at a heading")))

(defun my-org/has-tag-p (&rest tags)
  (let ((entry-tags (org-get-tags)))
    (seq-some (lambda (tag) (member tag entry-tags)) tags)))

(defun my-org/direct-parent-has-tag-p (&rest tags)
  (save-excursion
    (let ((parent-pos (org-up-heading-safe)))
      (when parent-pos
        (apply 'my-org/has-tag-p tags)))))

(defun my-org/goto-first-heading ()
  (goto-char (point-min))
  (unless (org-at-heading-p) (org-forward-heading-same-level 1)))

(defun my-org/get-first-heading ()
  (save-excursion
    (save-restriction
      (widen)
      (my-org/goto-first-heading)
      (when (org-at-heading-p)
        (org-get-heading t t t t)))))

(defun my-org/remove-prio-when-done ()
  (ignore-errors
    (when (string= org-state "DONE")
      (org-entry-put (point) "PRIORITY" nil))))

(defun my-org/extract-created-timestamp ()
  (save-excursion
    (save-restriction
      (org-narrow-to-subtree) ; TODO: Narrow to element.
      (goto-char (point-min))
      (if (re-search-forward (rx "CREATED_AT: " (group "[" (1+ (not "]")) "]")) nil t) ; TODO: Get prop instead.
          (match-string-no-properties 1)
        my-org/default-timestamp))))

(defun my-org/extract-closed-timestamp ()
  (save-excursion
    (save-restriction
      (org-narrow-to-subtree) ; TODO: Narrow to element.
      (goto-char (point-min))
      ;; TODO: DRY timestamp capture group.
      (if (re-search-forward (rx "CLOSED: " (group "[" (1+ (not "]")) "]")) nil t)
          (match-string-no-properties 1)
        my-org/default-timestamp))))

(defun my-org/now-timestamp ()
  (format-time-string "[%Y-%m-%d %a %H:%M]"))

(defun my-org/strip-timestamp-from-filename (filename)
  (s-replace-regexp (rx string-start (= 8 digit) "T" (= 6 digit) "-") "" filename))

;; TODO: Bind
(defun my-org/rg-org-dir (arg)
  (interactive "P")
  (let ((query (read-string "Query: ")))
    (if arg
        (rg-run query "everything" my-org/dir nil nil '("--no-ignore"))
      (rg query "*.org" my-org/dir))))

;; TODO: Bind
(defun my-org/store-file-link ()
  (interactive)
  (let ((org-id-link-to-org-use-id nil))
    (call-interactively #'org-store-link)))

(defun my-org/play-attached-mp3 ()
  (interactive)
  (let ((element (org-element-context)))
    (if (org-element-type-p element 'link)
        (let ((type (org-element-property :type element))
              (path (org-element-property :path element)))
          (cond ((not (string= type "attachment")) (user-error "Not an attachment"))
                ((not (string= (file-name-extension path) "mp3")) (user-error "Not an mp3"))
                (t (let ((full-path (org-attach-expand path)))
                     (make-process :name "play-attached-mp3"
                                   :buffer nil
                                   :command (list "mpv" "--terminal=no" full-path)
                                   :noquery t
                                   :connection-type 'pipe)))))
      (user-error "The cursor must be at a link"))))

(defun my-org/copy-src-block ()
  (interactive)
  (let ((element (org-element-context)))
    (if (org-element-type-p element 'src-block)
        (let ((info (org-babel-get-src-block-info)))
          (kill-new (nth 1 info))
          (message "Source block copied"))
      (user-error "The cursor must be at a source block"))))

(defun my-org/do-refile-note (refile-f)
  (let ((original-targets org-refile-targets))
    (unwind-protect
        (let* ((org-file-regex (rx ".org" string-end))
               (targets (directory-files-recursively (expand-file-name "notes" my-org/dir) org-file-regex)))
          (setq org-refile-targets `((,targets :tag "refile")))
          (apply refile-f ()))
      (setq org-refile-targets original-targets))))

(defun my-org/refile-note ()
  (interactive)
  (my-org/do-refile-note 'org-refile))

(defun my-org/refile-capture-note ()
  (interactive)
  (my-org/do-refile-note 'org-refile)
  (org-capture-finalize))

(defun my-org/refile-copy-note ()
  (interactive)
  (my-org/do-refile-note 'org-refile-copy))

(defun my-org/sort-entries ()
  (interactive)
  (my-org/require-at-heading)
  (let ((log (my-org/has-tag-p "log")))
    (let ((compare-func (if log 'org-string> 'org-string<)))
      (org-sort-entries nil ?f 'my-org/extract-created-timestamp compare-func)
      (org-sort-entries nil ?f 'my-org/extract-closed-timestamp compare-func))
    ;; By priority.
    (unless log (org-sort-entries nil ?p))
    ;; By to-do state.
    (unless log (org-sort-entries nil ?o))))

(defun my-org/format-buffer ()
  (interactive)
  (org-map-entries (lambda () (ignore-errors (my-org/sort-entries))) "sort" 'file)
  (org-cycle-set-startup-visibility))

(defun my-org/create-project ()
  (interactive)
  (let ((title (read-string "Title: ")))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (let ((dir (expand-file-name "agenda/projects" my-org/dir)))
      (require 'org-node)
      (let* ((prio-char (read-char "Priority [A-E] (or RET for default '#D'): "))
             (clean-prio-char (cond ((memq prio-char '(?\r ?\n)) ?D)
                                    ((and (>= prio-char ?a) (<= prio-char ?e)) (upcase prio-char))
                                    ((and (>= prio-char ?A) (<= prio-char ?E)) prio-char)
                                    (t ?D)))
             (prio-cookie (format "[#%c]" clean-prio-char))
             (filename (org-node-title-to-basename title))
             (path (expand-file-name filename dir))
             (id (org-id-new))
             (template (with-temp-buffer
                         (insert-file-contents (my-org/template "project"))
                         (buffer-string)))
             (timestamp (my-org/now-timestamp))
             (content (format template prio-cookie title id timestamp)))
        (with-temp-buffer
          (insert content)
          (write-file path))
        (let ((choice (read-char-choice
                       "Open project in [c]urrent window, [o]ther window, new [t]ab, new [s]ession, [d]on't open: "
                       '(?c ?o ?t ?s ?d))))
          (cond ((eq choice ?c) (find-file path))
                ((eq choice ?o) (find-file-other-window path))
                ((eq choice ?t) (find-file-other-tab path))
                ((eq choice ?s) (let ((name (my-org/strip-timestamp-from-filename (file-name-sans-extension (file-name-nondirectory path)))))
                                  (easysession-switch-to-and-restore-geometry name)
                                  (find-file path)))
                ((eq choice ?d) nil)))
        (message "Project created: %s" path)))))

(defun my-org/archive-project ()
  (interactive)
  (when (yes-or-no-p "Archive this project?")
    (my-org/goto-first-heading)
    (unless (and (org-at-heading-p) (my-org/has-tag-p "project"))
      (user-error "Not in a project buffer"))
    (let* ((file-path (buffer-file-name))
           (projects-dir (file-name-directory file-path))
           (archive-dir (expand-file-name "archive" projects-dir))
           (file-name (file-name-nondirectory file-path))
           (archive-path (expand-file-name file-name archive-dir)))
      (unless (file-directory-p archive-dir) (make-directory archive-dir))
      (org-entry-put (point) "ARCHIVED" (my-org/now-timestamp))
      (org-entry-put (point) "ROAM_EXCLUDE" "t")
      (save-buffer)
      (rename-file file-path archive-path)
      (set-visited-file-name archive-path)
      (set-buffer-modified-p nil)
      (message "Project archived to %s" archive-path)
      (let ((session-name (my-org/strip-timestamp-from-filename (file-name-sans-extension file-name))))
        (cond ((string= (easysession-get-session-name) session-name) (when (yes-or-no-p "Delete the session and switch to 'main'?")
                                                                       (easysession-switch-to-and-restore-geometry "main")
                                                                       (easysession-delete session-name)))
              ((my-easysession/exists-p session-name) (when (yes-or-no-p (format "Delete session '%s'?" session-name))
                                                        (easysession-delete session-name))))))))

(defun my-org/create-area ()
  (interactive)
  (let ((title (read-string "Title: ")))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (let ((dir (expand-file-name "agenda/areas" my-org/dir)))
      (require 'org-node)
      (let* ((org-node-file-timestamp-format "")
             (filename (org-node-title-to-basename title))
             (path (expand-file-name filename dir))
             (id (org-id-new))
             (template (with-temp-buffer
                         (insert-file-contents (my-org/template "area"))
                         (buffer-string)))
             (timestamp (my-org/now-timestamp))
             (content (format template title id timestamp)))
        (with-temp-buffer
          (insert content)
          (write-file path))
        (let ((choice (read-char-choice
                       "Open area in [c]urrent window, [o]ther window, new [t]ab, [d]on't open: "
                       '(?c ?o ?t ?d))))
          (cond ((eq choice ?c) (find-file path))
                ((eq choice ?o) (find-file-other-window path))
                ((eq choice ?t) (find-file-other-tab path))
                ((eq choice ?d) nil)))
        (message "Area created: %s" path)))))

(defun my-org/create-notes ()
  (interactive)
  (let ((title (read-string "Title: ")))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (require 'org-node)
    (let* ((dir (expand-file-name "notes" my-org/dir))
           (org-node-file-timestamp-format "")
           (filename (org-node-title-to-basename title))
           (path (expand-file-name filename dir))
           (id (org-id-new))
           (timestamp (my-org/now-timestamp))
           (template (with-temp-buffer
                       (insert-file-contents (my-org/template "notes"))
                       (buffer-string)))
           (content (format template title id timestamp)))
      (with-temp-buffer
        (insert content)
        (write-file path))
      (let ((choice (read-char-choice
                     "Open notes in [c]urrent window, [o]ther window, new [t]ab, [d]on't open: "
                     '(?c ?o ?t ?d))))
        (cond ((eq choice ?c) (find-file path))
              ((eq choice ?o) (find-file-other-window path))
              ((eq choice ?t) (find-file-other-tab path))
              ((eq choice ?d) nil)))
      (message "Notes created: %s" path))))

(defun my-org/complete-as-wont-do ()
  (interactive)
  (my-org/require-at-heading)
  (when (not (string= (org-get-todo-state) "DONE"))
    (let ((heading (org-get-heading t t t t)))
      (org-todo 'done)
      (org-edit-headline (format "+%s+" heading)))))

(defun my-org/revert-wont-do ()
  (ignore-errors
    (when (not (string= org-state "DONE"))
      (let ((heading (org-get-heading t t t t)))
        (when-let ((heading-clean (when (string-match (rx string-start "+" (group (1+ anychar)) "+" string-end) heading)
                                    (match-string 1 heading))))
          (org-edit-headline heading-clean))))))

(defun my-org/touch-heading ()
  (interactive)
  (org-set-property "CREATED_AT" (format-time-string "[%Y-%m-%d %a %H:%M]")))

(defun my-org/template (name)
  (expand-file-name (concat "templates/" name ".txt") user-emacs-directory))

(defun my-org/inbox-target ()
  (let ((file (expand-file-name "agenda/inbox.org" my-org/dir)))
    `(file+headline ,file "Items")))

(setq org-capture-templates
      `(("i" "Inbox")
        ("it" "to-do" entry ,(my-org/inbox-target) (file ,(my-org/template "todo")))
        ("iT" "to-do w/ link" entry ,(my-org/inbox-target) (file ,(my-org/template "todo-link")))
        ("in" "note" entry ,(my-org/inbox-target) (file ,(my-org/template "note")))
        ("iN" "note w/ link" entry ,(my-org/inbox-target) (file ,(my-org/template "note-link")))
        ("il" "log" entry ,(my-org/inbox-target) (file ,(my-org/template "log")))
        ("iL" "log (including year)" entry ,(my-org/inbox-target) (file ,(my-org/template "log-2")))))

(with-eval-after-load 'hydra
  (defhydra my-org/capture-to-inbox (:exit t)
    "Capture to inbox"
    ("t" (lambda (&optional p) (interactive "P") (org-capture p "it")) "to-do")
    ("T" (lambda (&optional p) (interactive "P") (org-capture p "iT")) "to-do w/ link")
    ("n" (lambda (&optional p) (interactive "P") (org-capture p "in")) "note")
    ("N" (lambda (&optional p) (interactive "P") (org-capture p "iN")) "note w/ link")
    ("l" (lambda (&optional p) (interactive "P") (org-capture p "il")) "log")
    ("L" (lambda (&optional p) (interactive "P") (org-capture p "iL")) "log (including year)"))

  (define-key global-map (kbd "<f6>") #'my-org/capture-to-inbox/body))

(setq org-agenda-files
      (list (expand-file-name "agenda" my-org/dir)
            (expand-file-name "agenda/projects" my-org/dir)
            (expand-file-name "agenda/areas" my-org/dir)))

(defun my-org/agenda-category ()
  (if (derived-mode-p 'org-mode)
      (if (my-org/has-tag-p "project")
          ""
        (if-let ((top-level-heading (my-org/get-first-heading)))
            (if (> (length top-level-heading) 19)
                (concat (substring top-level-heading 0 18) "…")
              top-level-heading)
          (buffer-file-name)))
    ""))


(setq org-agenda-prefix-format '((agenda . " %i %-20(my-org/agenda-category) %?-12t% s")
                                 (todo . " %i %-20(my-org/agenda-category) ")
                                 (tags . " %i %-20(my-org/agenda-category) ")
                                 (search . " %i %-20(my-org/agenda-category) ")))

(defun my-org/day-agenda-task-prio-too-low-p ()
  (let ((priority (org-get-priority (thing-at-point 'line t))))
    (or (= priority 0)
        (and (<= priority 2000) (not (my-org/direct-parent-has-tag-p "agenda"))))))

(defun my-org/day-agenda-skip-task ()
  (let ((subtree-end (save-excursion (org-end-of-subtree t))))
    (when (or (or (org-get-scheduled-time (point)) (org-get-deadline-time (point)))
              (my-org/day-agenda-task-prio-too-low-p)
              (my-org/direct-parent-has-tag-p "commit"))
      subtree-end)))

(defun my-org/day-agenda-skip-project ()
  (let ((subtree-end (save-excursion (org-end-of-subtree t)))
        (priority (org-get-priority (thing-at-point 'line t))))
    (when (= priority 0)
      subtree-end)))

(defun my-org/day-agenda-skip-commitment ()
  (let ((subtree-end (save-excursion (org-end-of-subtree t))))
    (when (or (not (my-org/direct-parent-has-tag-p "commit"))
              (my-org/day-agenda-task-prio-too-low-p))
      subtree-end)))

(setq org-agenda-custom-commands
      '(("d" "Day" ((agenda "" ((org-agenda-span 1)
                                (org-agenda-skip-scheduled-if-done t)
                                (org-agenda-skip-deadline-if-done t)
                                (org-agenda-skip-timestamp-if-done t)))
                    (todo "TODO" ((org-agenda-overriding-header "Tasks")
                                  (org-agenda-skip-function 'my-org/day-agenda-skip-task)))
                    (tags "project" ((org-agenda-overriding-header "Projects")
                                     (org-agenda-sorting-strategy '(priority-down))
                                     (org-agenda-skip-function 'my-org/day-agenda-skip-project)))
                    (todo "TODO" ((org-agenda-overriding-header "Commitments")
                                  (org-agenda-skip-function 'my-org/day-agenda-skip-commitment)))))))

(use-package org-modern
  :ensure
  :after org
  :custom
  (org-auto-align-tags nil)
  (org-tags-column 0)
  (org-agenda-tags-column 0)
  (org-modern-star 'replace)
  (org-modern-table nil)
  (org-modern-horizontal-rule nil)
  (org-modern-priority-faces '((?A :background "Firebrick3" :foreground "White")
                               (?B :background "Goldenrod" :foreground "White")
                               (?C :background "SeaGreen" :foreground "White")
                               (?D :background "MediumOrchid" :foreground "White")
                               (?E :background "Seashell3" :foreground "Black")))
  (org-modern-tag-faces '(("refile" :inherit default :height 0.75 :slant normal)
                          ("agenda" :inherit default :height 0.75 :slant normal)
                          ("project" :inherit default :height 0.75 :slant normal)
                          ("area" :inherit default :height 0.75 :slant normal)
                          ("sort" :inherit default :height 0.75 :slant normal)
                          ("log" :inherit default :height 0.75 :slant normal)
                          ("commit" :inherit default :height 0.75 :slant normal)))
  :custom-face
  (org-modern-tag ((t (:background "unspecified" :slant italic :height 0.85 :box (:line-width -1 :color "#5f5f87")))))
  :config
  (global-org-modern-mode +1))

(use-package org-node
  :ensure
  :custom
  (org-mem-do-sync-with-org-id t)
  (org-mem-watch-dirs (list my-org/dir "~/stash"))
  (org-node-file-timestamp-format "%Y%m%dT%H%M%S-")
  (org-node-filter-fn (lambda (node)
                        (and (string-match-p (rx line-start "~/" (or "org" "stash") "/") (org-mem-file node))
                             (org-node-filter-no-roam-exclude-p node))))
  :config
  (org-mem-updater-mode)
  (org-node-cache-mode)
  (org-node-backlink-mode)
  :bind (:map global-map
              ("M-s M-f" . org-node-find)
              ("M-s M-i" . org-node-insert-link)
              ("M-s M-t" . org-node-add-tags-here)))

(use-package anki-editor
  :ensure
  :hook (my-anki/mode . my-anki/init)
  :bind (:map my-anki/mode-map
              ("C-M-<return>" . anki-editor-insert-note)
              ("C-c p p" . anki-editor-push-note-at-point)
              ("C-c p P" . anki-editor-push-notes)
              ("C-c p n" . anki-editor-push-new-notes)
              ("C-c p r" . anki-editor-retry-failure-notes)
              ("C-c M-z" . anki-editor-cloze-dwim)
              ("C-c v g" . my-anki/tts)
              ("C-c v p" . my-org/play-attached-mp3)))

(define-derived-mode my-anki/mode org-mode "Anki")

(add-to-list 'auto-mode-alist '("\\.anki\\'" . my-anki/mode))

(defun my-anki/init ()
  ;; Anki Editor requires Org mode.
  (let ((major-mode 'org-mode))
    (anki-editor-mode +1)))

(defconst my-anki/voices '(("German" . ("de-DE-KatjaNeural"
                                        "de-DE-AmalaNeural"
                                        "de-DE-ConradNeural"
                                        "de-DE-KillianNeural"))
                           ("Spanish" . ("es-ES-ElviraNeural"
                                         "es-ES-XimenaNeural"
                                         "es-ES-AlvaroNeural"
                                         "es-MX-DaliaNeural"
                                         "es-MX-JorgeNeural"
                                         "es-US-PalomaNeural"
                                         "es-PE-CamilaNeural"
                                         "es-CU-BelkysNeural"
                                         "es-CU-ManuelNeural"))
                           ("Romanian" . ("ro-RO-AlinaNeural"
                                          "ro-RO-EmilNeural"))))

(defun my-anki/random-voice (language)
  (if-let ((voices (cdr (assoc language my-anki/voices))))
      (nth (random (length voices)) voices)
    (user-error "Unknown language: %s" language)))

(defun my-anki/voice (language)
  (if-let ((voice (org-entry-get-with-inheritance "TTS_VOICE")))
      voice
    (my-anki/random-voice language)))

(defun my-anki/tts (start end &optional prefix)
  (interactive "r\nP")
  (let ((title (last (org-get-outline-path)))
        (text (buffer-substring-no-properties start end))
        (language (org-entry-get nil "TTS_LANG" t)))
    (unless language (user-error "TTS_LANG property is missing"))
    (let* ((dir (org-attach-dir-get-create))
           (slug (my-emacs/slug (format "%s-%s" (format-time-string "%Y%m%d%H%M%S") title) 64 "-"))
           (filename (format "%s.mp3" slug))
           (path (expand-file-name filename dir))
           (voice (my-anki/voice language))
           (clean-text (replace-regexp-in-string "\"" "\\\\\"" text)))
      (message "Generating audio for note '%s' using voice '%s'" title voice)
      (call-process "edge-tts" nil nil nil"--write-media" path "--voice" voice "--text" clean-text)
      (let ((attachment-link (format "[[attachment:%s]]" path)))
        (if prefix
            (progn
              (insert (format "\n\n%s" attachment-link))
              (my-org/play-attached-mp3))
          (kill-new attachment-link)
          (message "Added the attachment link to the kill-ring"))))))

(use-package htmlize
  :ensure t)

(use-package auctex
  :ensure
  :config
  (add-hook 'LaTeX-mode-hook #'visual-line-mode))

(use-package pdf-tools
  :ensure
  :custom
  (TeX-view-program-selection '((output-pdf "PDF Tools"))))

(use-package markdown-mode
  :ensure)

(when my-vterm/flag
  (use-package vterm
    :ensure
    :custom
    (vterm-max-scrollback 50000)
    (vterm-clear-scrollback-when-clearing t)
    :config
    (add-hook 'vterm-mode-hook #'my-vterm/unbind-conflicting-keys)
    :bind (:map global-map
                ("C-x v" . vterm)
                ("C-x 4 v" . vterm-other-window)
                ("C-x p v" . my-vterm/project))))

(defun my-vterm/unbind-conflicting-keys ()
  (local-unset-key (kbd "<f1>"))
  (local-unset-key (kbd "<f2>"))
  (local-unset-key (kbd "<f3>"))
  (local-unset-key (kbd "<f4>"))
  (local-unset-key (kbd "<f5>"))
  (local-unset-key (kbd "<f6>"))
  (local-unset-key (kbd "<f7>"))
  (local-unset-key (kbd "<f8>"))
  (local-unset-key (kbd "<f9>"))
  (local-unset-key (kbd "<f10>"))
  (local-unset-key (kbd "<f11>"))
  (local-unset-key (kbd "<f12>"))
  (local-unset-key (kbd "M-s")))

(defun my-vterm/switch-to-new-buffer (name dir)
  (let ((default-directory dir))
    (vterm name)
    (switch-to-buffer name)))

(defun my-vterm/project (&optional prefix)
  (interactive "P")
  (if-let ((current-project (project-current)))
      (let ((root (project-root current-project))
            (target-buffer-name (format "*%s: vterm*" (project-name current-project))))
        (if (get-buffer target-buffer-name)
            (if prefix
                (let ((new-buffer-name (generate-new-buffer-name target-buffer-name)))
                  (my-vterm/switch-to-new-buffer new-buffer-name root))
              (switch-to-buffer target-buffer-name))
          (my-vterm/switch-to-new-buffer target-buffer-name root)))
    (message "Not in a project"))) ; TODO: Better to ask to select a project, similar to other project commands.

(with-eval-after-load 'project
  (add-to-list 'project-switch-commands '(my-vterm/project "Vterm" "V") t))

;;; Life Calendar
;; https://github.com/vshender/emacs-life-calendar

(use-package life-calendar
  :ensure (:host github :repo "vshender/emacs-life-calendar")
  :bind (:map global-map
              ("<f9> l" . life-calendar)))

;;; LSP Mode
;; https://github.com/emacs-lsp/lsp-mode

(use-package lsp-mode
  :ensure
  ;; TODO: Might need to set 'lsp-clojure-custom-server-command'.
  :custom
  (lsp-keymap-prefix "<f5>")
  (lsp-completion-provider :none)
  (lsp-pylsp-plugins-black-enabled t)
  :hook
  (clojure-mode . lsp)
  (python-mode . lsp)
  (python-ts-mode . lsp)
  :config
  (require 'my-lsp)
  (add-hook 'lsp-mode-hook #'my-lsp-setup-corfu)
  :commands lsp
  :bind (:map lsp-mode-map
              ("M-." . lsp-find-definition)
              ([M-down-mouse-1] . mouse-set-point)
              ([M-mouse-1] . lsp-find-definition)
              ([M-mouse-3] . xref-go-back)))

;;; Clojure Mode
;; https://github.com/clojure-emacs/clojure-mode

(use-package clojure-mode
  :ensure)

;;; CIDER
;; https://github.com/clojure-emacs/cider

(use-package cider
  :ensure
  :hook (clojure-mode . cider-mode)
  :custom
  (cider-save-file-on-load t))

;;; envrc
;; https://github.com/purcell/envrc

(use-package envrc
  :ensure
  :hook (elpaca-after-init . envrc-global-mode))

;;; Python Pet
;; https://github.com/wyuenho/emacs-pet

(use-package pet
  :ensure
  :after envrc
  :config
  (add-hook 'python-base-mode-hook 'pet-mode -10))

;;; LSP Pyright
;; https://emacs-lsp.github.io/lsp-pyright/

(use-package lsp-pyright
  :ensure t
  :custom (lsp-pyright-langserver-command "basedpyright") ;; or basedpyright
  :hook (python-mode . (lambda ()
                          (require 'lsp-pyright)
                          (lsp))))  ; or lsp-deferred

;;; Just Mode
;; https://github.com/leon-barrett/just-mode.el

(use-package just-mode
  :ensure)

;;; Agent Shell
;; https://github.com/xenodium/agent-shell

(use-package agent-shell
  :ensure
  :config
  (setq agent-shell-openai-authentication
        (agent-shell-openai-make-authentication :login t)))

;;; Minuet AI
;; https://github.com/milanglacier/minuet-ai.el

(use-package minuet
  :ensure
  :custom
  (minuet-provider 'openai-fim-compatible)
  (minuet-n-completions 1)
  (minuet-context-window 2000)
  :config
  (plist-put minuet-openai-fim-compatible-options :end-point "https://api.deepseek.com/beta/completions")
  (plist-put minuet-openai-fim-compatible-options :name "DeepSeek FIM")
  (plist-put minuet-openai-fim-compatible-options :api-key "DEEPSEEK_API_KEY")
  (plist-put minuet-openai-fim-compatible-options :model "deepseek-chat")
  (minuet-set-optional-options minuet-openai-fim-compatible-options :max_tokens 128)
  (minuet-set-optional-options minuet-openai-fim-compatible-options :temperature 0.0)
  :bind (:map prog-mode-map
              ("M-C" . minuet-show-suggestion))
  :bind (:map minuet-active-mode-map
              ("M-P" . minuet-previous-suggestion)
              ("M-N" . minuet-next-suggestion)
              ("M-A" . minuet-accept-suggestion)
              ("M-E" . minuet-accept-suggestion-line)
              ("M-X" . minuet-dismiss-suggestion)))

;;; Yasnippet
;; https://github.com/joaotavora/yasnippet

(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode +1))

;;; Gptel
;; https://github.com/karthink/gptel

(defface my-gptel-prompt-prefix
  '((t :foreground "#39ff14"
       :background "#102010"
       :weight bold
       :box (:line-width 1 :color "#39ff14")))
  "Face for gptel user prefixes."
  :group 'faces)

(defface my-gptel-response-prefix
  '((t :inherit my-gptel-prompt-prefix
       :foreground "#c792ea"
       :background "#211529"
       :box (:line-width 1 :color "#c792ea")))
  "Face for gptel assistant prefixes."
  :group 'faces)

;;; Chat mode

(define-derived-mode my-gptel-mode markdown-mode "MyGPT"
  "Org-based mode for gptel conversations.")

(defun my-gptel-mode-setup ()
  "Enable gptel and style conversation prefixes."
  (require 'gptel)
  (gptel-mode 1)
  (visual-line-mode 1)
  (setq-local word-wrap t)
  (font-lock-add-keywords
   nil
   '(("\\(^user>\\)\\(?:[ \t]\\|$\\)"
      (1 'my-gptel-prompt-prefix prepend))
     ("\\(^assistant>\\)\\(?:[ \t]\\|$\\)"
      (1 'my-gptel-response-prefix prepend)))
   'append)
  (font-lock-flush))

(defun my-gptel-truncate-lines ()
  "Enable line truncation in gptel chat buffers."
  (when gptel-mode
    (setq-local truncate-lines t)))

;;; Sending and response cleanup

(defun my-gptel-show-current-prompt-at-top ()
  "Show the most recent `user>` prompt at the top of the selected window.
Does not move point."
  (let ((case-fold-search nil)
        (window (selected-window))
        prompt-position)
    (save-excursion
      (goto-char (point-max))
      (when (re-search-backward my-gptel--user-prefix-regexp nil t)
        (setq prompt-position (match-beginning 0))))
    (when prompt-position
      ;; The non-nil FORCE argument makes this take effect immediately.
      (set-window-start window prompt-position t))))

(defun my-gptel-send-at-end ()
  "Send from the buffer end, showing the current prompt at window top."
  (interactive)
  (deactivate-mark)
  (goto-char (point-max))
  (my-gptel-show-current-prompt-at-top)
  (gptel-send))

(defun my-gptel-separate-web-search-notices (beg end)
  "Ensure one blank line follows web-search notices between BEG and END."
  (when (and beg end)
    (save-excursion
      (let ((limit (copy-marker end t)))
        (goto-char beg)
        (while (re-search-forward
                "\\[Web search completed\\][ \t]*"
                limit t)
          ;; Point is immediately after the notice (and horizontal space).
          (cond
           ;; Already followed by a blank line.
           ((looking-at "\n\n"))

           ;; One newline: add one more to make a blank line.
           ((looking-at "\n")
            (forward-char 1)
            (insert "\n"))

           ;; Response text starts immediately after the notice.
           (t
            (insert "\n\n"))))
        (set-marker limit nil)))))

;;; Prompt navigation

(defconst my-gptel--user-prefix-regexp
  "^user>\\(?:[ \t]\\|$\\)")

(defconst my-gptel--assistant-prefix-regexp
  "^assistant>\\(?:[ \t]\\|$\\)")

(defun my-gptel--goto-user-prompt (position)
  "Go to user prompt at POSITION.
For an empty prompt, place point at end of its line."
  (goto-char position)
  (if (looking-at "^user>[ \t]*$")
      (end-of-line)
    (goto-char (match-beginning 0))))

(defun my-gptel-next-user-prompt ()
  "Move point to the next `user>` prompt."
  (interactive)
  ;; Do not rediscover the prompt point is already on.
  (when (looking-at my-gptel--user-prefix-regexp)
    (goto-char (match-end 0)))
  (if (re-search-forward my-gptel--user-prefix-regexp nil t)
      (my-gptel--goto-user-prompt (match-beginning 0))
    (user-error "No next user prompt")))

(defun my-gptel-previous-user-prompt ()
  "Move point to the previous `user>` prompt."
  (interactive)
  (beginning-of-line)
  ;; If already at a prompt, search for the one before it.
  (when (looking-at my-gptel--user-prefix-regexp)
    (unless (= (point) (point-min))
      (backward-char 1)))
  (if (re-search-backward my-gptel--user-prefix-regexp nil t)
      (my-gptel--goto-user-prompt (match-beginning 0))
    (user-error "No previous user prompt")))

;;; Configuration

(use-package gptel
  :ensure t

  :custom
  (gptel-model 'gpt-6.1-terra)
  (gptel-default-mode 'my-gptel-mode)

  (gptel-prompt-prefix-alist
   '((my-gptel-mode . "user> ")
     (org-mode . "user> ")
     (markdown-mode . "user> ")
     (text-mode . "user> ")))

  (gptel-response-prefix-alist
   '((my-gptel-mode . "assistant>\n\n")
     (org-mode . "assistant>\n\n")
     (markdown-mode . "assistant>\n\n")
     (text-mode . "assistant>\n\n")))

  (gptel-response-separator "\n\n")

  :init
  (add-to-list 'auto-mode-alist '("\\.gpt\\'" . my-gptel-mode))

  :hook
  ((my-gptel-mode . my-gptel-mode-setup)
   (gptel-mode . my-gptel-truncate-lines))

  :config
  (setq gptel-backend
        (gptel-make-openai-responses
         "OpenAI"
         :key #'gptel-api-key-from-auth-source
         :stream t
         :request-params '(:tools [(:type "web_search")])))

  (add-hook 'gptel-post-response-functions
            #'my-gptel-separate-web-search-notices)

  :bind
  (("C-c SPC" . gptel)
   ("C-c m" . gptel-menu)
   :map gptel-mode-map
   ("C-c C-c" . my-gptel-send-at-end)
   ("M-n" . my-gptel-next-user-prompt)
   ("M-p" . my-gptel-previous-user-prompt)))

;;; Scala Tree-Sitter Mode
;; https://github.com/KaranAhlawat/scala-ts-mode
(use-package scala-ts-mode
  :ensure t)

;;; CSV mode
;; https://github.com/emacsmirror/csv-mode/blob/master/csv-mode.el

(use-package csv-mode
  :ensure
  :config
  (add-hook 'csv-mode-hook 'csv-align-mode)
  (add-hook 'tsv-mode-hook 'csv-align-mode))

;;; Fish mode
;; https://github.com/wwwjfy/emacs-fish

(use-package fish-mode
  :ensure t)

;;; reveal-in-osx-finder
;; https://github.com/kaz-yos/reveal-in-osx-finder

(when (my-emacs/macos-p)
  (defun my-reveal-attachment-in-osx-finder ()
    (interactive)
    (let ((element (org-element-context)))
      (if (and (org-element-type-p element 'link) (string= (org-element-property :type element) "attachment"))
          (progn
            (message "Revealing attachment")
            (reveal-in-osx-finder-as (org-attach-dir) (org-element-property :path element)))
        (let ((dir (org-attach-dir)))
          (when dir
            ("Revealing attachment dir")
            (reveal-in-osx-finder-as dir nil))))))

  (use-package reveal-in-osx-finder
    :ensure))

;;; reverse-im
;; https://github.com/a13/reverse-im.el

(use-package reverse-im
  :ensure
  :demand
  :custom
  (reverse-im-input-methods '("ukrainian-computer" "russian-computer"))
  :config
  (reverse-im-mode +1))

(unless (my-emacs/windows-p)
  (use-package gnuplot
    :ensure t))

(use-package org-auto-tangle
  :ensure
  :hook (org-mode . org-auto-tangle-mode))
