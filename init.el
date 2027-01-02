;; -*- lexical-binding: t; -*-

(defun my-macos-p ()
  (eq system-type 'darwin))

(defun my-linux-p ()
  (eq system-type 'gnu/linux))

(defun my-windows-p ()
  (eq system-type 'windows-nt))

(use-package slug
  :ensure (:host nil :repo "https://git.sr.ht/~flandrew/slug")
  :defer)

(use-package unidecode
  :ensure
  :defer)

(defun my-slugify (s)
  (require 'slug)
  (require 'unidecode)
  (slug-to-ud-09az s))

(defun my-slug-prepend-ts (s &optional fmt time)
  (let ((fmt (or fmt "%Y%m%d-%H%M%S")))
    (concat (format-time-string fmt time) "-" s)))

(defun my-slug-strip-ts (s)
  (s-replace-regexp (rx string-start (= 8 digit) (? (or "-" "T")) (= 6 digit) "-") "" s))

(defun my-slug-truncate (s maxlen)
  (require 'slug)
  (thread-first s (truncate-string-to-width maxlen) slug-r-trim-dash))

(setq delete-by-moving-to-trash t)

(setq create-lockfiles nil)
(setq make-backup-files nil)

(setq global-auto-revert-non-file-buffers t)
(global-auto-revert-mode +1)

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

(when (file-readable-p custom-file)
  (load custom-file))

(setq epg-pinentry-mode 'loopback)
(setq epa-file-encrypt-to (list my-encrypt-to))

(setq read-process-output-max (* 1024 1024))
(setq process-adaptive-read-buffering nil)
(setq gc-cons-threshold (* 100 1024 1024))
(setq gc-cons-percentage 0.2)

(when (my-macos-p)
  (setq mac-right-option-modifier 'none))

(when (my-windows-p)
  (set-language-environment "UTF-8"))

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
  ;; Triggers must be added be before enabling 'super-save-mode'
  (add-to-list 'super-save-triggers 'ace-window)
  (super-save-mode +1))

(when (my-macos-p)
  (use-package exec-path-from-shell
    :ensure
    :config
    (when (bound-and-true-p my-exec-path-from-shell-local-variables)
      (setq exec-path-from-shell-variables (append exec-path-from-shell-variables my-exec-path-from-shell-local-variables)))
    (exec-path-from-shell-initialize)))

(when (and (bound-and-true-p my-font) (bound-and-true-p my-font-height))
  (set-face-attribute 'default nil :font my-font :height my-font-height)
  (set-frame-font my-font nil t))

(when (bound-and-true-p my-emoji-font)
  (set-fontset-font t 'unicode my-emoji-font nil 'append))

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

(defun my-modus-themes-load-default ()
  (when (bound-and-true-p my-modus-themes-default)
    (modus-themes-load-theme my-modus-themes-default)))

(add-hook 'elpaca-after-init-hook #'my-modus-themes-load-default)

(defun my-modus-themes-toggle ()
  (interactive)
  (when (and (bound-and-true-p my-modus-themes-default) (bound-and-true-p my-modus-themes-other))
    (let ((theme (if (eq (modus-themes-get-current-theme) my-modus-themes-default)
                     my-modus-themes-other
                   my-modus-themes-default)))
      (modus-themes-load-theme theme))))

(define-key global-map (kbd "<f9> t") #'my-modus-themes-toggle)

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

(setq visible-bell t)

(fset 'yes-or-no-p 'y-or-n-p)

(repeat-mode +1)

(setq inhibit-startup-message t)
(setq initial-major-mode 'text-mode)
(setq initial-scratch-message "✅ All systems go! 🚀🪐✨")

(scroll-bar-mode -1)
(tool-bar-mode -1)
(menu-bar-mode -1)
(tooltip-mode -1)

(defun my-set-0-prefix-arg (arg)
  (interactive "P")
  (if arg (setq prefix-arg 1) (setq prefix-arg 0)))

(define-key global-map (kbd "<f5>") #'my-set-0-prefix-arg)

(use-package reverse-im
  :ensure
  :demand
  :custom
  (reverse-im-input-methods '("russian-computer" "ukrainian-computer"))
  :config
  (reverse-im-mode +1))

(setq split-width-threshold 160)
(setq split-height-threshold nil)

(tab-bar-mode +1)
(tab-bar-history-mode +1)

(define-key global-map (kbd "C-M-<return>") #'tab-bar-switch-to-tab)

(defvar-keymap my-tab-bar-history-repeat-map
  :repeat t
  "<left>" #'tab-bar-history-back
  "<right>" #'tab-bar-history-forward)

(defun my-find-next-file-cycle (&optional backward)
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

(defun my-find-next-file ()
  (interactive)
  (my-find-next-file-cycle))

(defun my-find-previous-file ()
  (interactive)
  (my-find-next-file-cycle t))

(define-key global-map (kbd "M-g ]") #'my-find-next-file)
(define-key global-map (kbd "M-g [") #'my-find-previous-file)

(defvar-keymap my-find-next-file-repeat-map
  :repeat t
  "]" #'my-find-next-file
  "[" #'my-find-previous-file)

(defmacro my-define-jump (name key target)
  `(progn
     (defun ,name ()
       (interactive)
       (let ((result ,target))
         (if (stringp result)
             (find-file result)
           result)))
     (define-key global-map (kbd ,(format "C-c j %s" key)) #',name)))

(my-define-jump my-jump-home                "h" "~/")
(my-define-jump my-jump-to-documents        "d" "~/Documents/")
(my-define-jump my-jump-to-downloads        "D" "~/Downloads/")
(my-define-jump my-jump-to-lib              "l" "~/lib/")
(my-define-jump my-jump-to-media            "v" "~/media/")
(my-define-jump my-jump-to-my-media         "V" "~/my-media/")
(my-define-jump my-jump-to-stash            "s" "~/stash/")
(my-define-jump my-jump-to-org              "o" my-org-dir)
(my-define-jump my-jump-to-checklists       "L" (my-org-path "checklists/"))
(my-define-jump my-jump-to-notes            "n" (my-org-path "notes/"))
(my-define-jump my-jump-to-projects         "p" (my-org-path "agenda/projects/"))
(my-define-jump my-jump-to-areas            "a" (my-org-path "agenda/areas/"))
(my-define-jump my-jump-to-inbox            "i" (my-org-path "agenda/inbox.org"))
(my-define-jump my-jump-to-calendar         "c" (my-org-path "agenda/calendar.org"))
(my-define-jump my-jump-to-tasks            "t" (my-org-path "agenda/tasks.org"))
(my-define-jump my-jump-to-journal          "j" (my-org-path "journal.org"))
(my-define-jump my-jump-to-scratch          "x" (scratch-buffer))
(my-define-jump my-jump-to-emacs-directory  "e" user-emacs-directory)
(my-define-jump my-jump-to-config           "C" (expand-file-name "config.org" user-emacs-directory))
(my-define-jump my-jump-to-messages         "m" (switch-to-buffer "*Messages*"))

(use-package project
  :config
  (add-to-list 'project-switch-commands '(project-dired "Dired" "<return>") t))

(use-package dired
  :custom
  (dired-dwim-target t)
  (insert-directory-program (cond ((my-windows-p) insert-directory-program)
                                  ((my-macos-p) (or (executable-find "gls") "ls"))
                                  (t "ls")))
  (dired-listing-switches (cond ((my-windows-p) dired-listing-switches)
                                ((my-macos-p) (if (executable-find "gls") "-alh --group-directories-first" "-alh"))
                                (t "-alh --group-directories-first")))
  (dired-omit-files "\\`[.#]")
  (dired-recursive-copies 'always)
  (dired-kill-when-opening-new-dired-buffer t)
  :config
  (require 'dired-x)
  (add-hook 'dired-mode-hook #'dired-omit-mode)
  (add-hook 'dired-mode-hook #'dired-hide-details-mode))

(defun my-normalize-filename (filename &optional prepend-ts time)
  (let* ((name (file-name-sans-extension filename))
         (ext (file-name-extension filename t))
         (norm (concat (my-slugify name) ext)))
    (if prepend-ts
        (my-slug-prepend-ts norm nil time)
      norm)))

(defun my-dired-normalize-filename (arg)
  (interactive "P")
  (let ((files (dired-get-marked-files)))
    (unwind-protect
        (dolist (path files)
          (let* ((filename (file-name-nondirectory path))
                 (norm (my-normalize-filename filename arg))
                 (new-path (expand-file-name norm (file-name-directory path))))
            (unless (equal path new-path)
              (dired-rename-file path new-path nil))))
      (revert-buffer))))

(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "C-c n") #'my-dired-normalize-filename))

(use-package easysession
  :ensure (:host github :repo "jamescherti/easysession.el")
  :custom
  (easysession-mode-line-misc-info t)
  (easysession-save-interval 60)
  (easysession-buffer-list-function #'my-easysession-visible-buffer-list)
  (easysession-switch-to-exclude-current t)
  :init
  (add-hook 'emacs-startup-hook #'easysession-load-including-geometry 102)
  (add-hook 'emacs-startup-hook #'easysession-save-mode 103)
  :bind (:map global-map
              ("<f12> <f12>" . easysession-switch-to)
              ("<f12> s" . easysession-save)
              ("<f12> k" . easysession-delete)
              ("<f12> r" . easysession-rename)))

(defun my-easysession-visible-buffer-list ()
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

(defun my-easysession-switch-to-main ()
  (interactive)
  (easysession-switch-to "main"))

(define-key global-map (kbd "<f12> m") #'my-easysession-switch-to-main)

(defun my-easysession-do-reset ()
  (when (and (boundp 'tab-bar-mode) tab-bar-mode)
    (tab-bar-close-other-tabs)
    (tab-bar-rename-tab ""))
  (delete-other-windows)
  (scratch-buffer))

(defun my-easysession-reset ()
  (interactive)
  (when (yes-or-no-p "Reset the current session?")
    (my-easysession-do-reset)))

(with-eval-after-load 'easysession
  (add-hook 'easysession-new-session-hook #'my-easysession-do-reset))

(define-key global-map (kbd "<f12> x") #'my-easysession-reset)

(use-package ace-window
  :ensure
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?k ?l))
  (aw-scope 'frame)
  :bind
  ("M-o" . ace-window))

(use-package transpose-frame
  :ensure
  :defer)

(global-subword-mode +1)

(define-key global-map (kbd "M-g w") #'forward-to-word)
(define-key global-map (kbd "M-g W") #'backward-to-word)

(defun my-pop-mark ()
  (interactive)
  (set-mark-command '(4)))

(define-key global-map (kbd "<f8>") #'my-pop-mark)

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

(use-package iy-go-to-char
  :ensure (:host github :repo "arttsu/iy-go-to-char")
  :bind (:map global-map
              ("M-g f" . iy-go-to-char)
              ("M-g F" . iy-go-to-char-backward)
              ("M-g t" . iy-go-up-to-char)
              ("M-g T" . iy-go-up-to-char-backward)
              ("M-g ;" . iy-go-to-or-up-to-continue)
              ("M-g ," . iy-go-to-or-up-to-continue-backward)))

(savehist-mode +1)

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
              ("M-g O" . consult-outline)
              ("M-g !" . consult-flymake)
              ("M-s l" . consult-line)
              ("M-s k" . consult-keep-lines)
              ("M-s f" . consult-focus-lines)
              ("M-s r" . consult-ripgrep))
  :bind (:map isearch-mode-map
              ("M-l" . consult-line)))

(use-package rg
  :ensure
  :bind (:map global-map
              ("M-s R" . rg-menu)
              ("C-x p g" . rg-dwim-project-dir)
              ("C-x p G" . rg-project)))

(defun my-rg-org-dir (arg)
  (interactive "P")
  (require 'rg)
  (let ((query (read-string "Query: ")))
    (if arg
        (rg-run query "everything" my-org-dir nil nil '("--no-ignore"))
      (rg query "*.org" my-org-dir))))

(defun my-rg-stash ()
  (interactive)
  (require 'rg)
  (let ((query (read-string "Query: ")))
    (rg-run query "everything" "~/stash" nil nil '("--no-ignore"))))

(define-key global-map (kbd "M-s d o") #'my-rg-org-dir)
(define-key global-map (kbd "M-s d s") #'my-rg-stash)

(setq save-interprogram-paste-before-kill t)

(setq-default indent-tabs-mode nil)
(setq tab-width 4)

(setq require-final-newline t)

(delete-selection-mode +1)

(define-key global-map (kbd "M-z") #'zap-up-to-char)
(define-key global-map (kbd "M-Z") #'zap-to-char)

(define-key global-map (kbd "C-M-; d") #'duplicate-dwim)

(define-key global-map (kbd "C-c d h") #'erase-buffer)
(put 'erase-buffer 'disabled nil)

(use-package smartparens
  :ensure
  :custom
  (sp-highlight-pair-overlay nil)
  :config
  (require 'smartparens-config)
  :hook
  (prog-mode . smartparens-mode)
  (ledger-mode . smartparens-mode)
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

(when (bound-and-true-p my-jinx-languages)
  (use-package jinx
    :ensure
    :custom
    (jinx-languages my-jinx-languages)
    :hook
    (emacs-startup . global-jinx-mode)
    :bind (:map global-map
                ("M-$" . jinx-correct)
                ("C-M-$" . jinx-languages))))

(use-package crux
  :ensure
  :commands (crux-open-with)
  :init
  :bind (:map global-map
              ("C-o" . crux-smart-open-line)
              ("C-S-o" . crux-smart-open-line-above)
              ("C-^" . crux-top-join-line)
              ("C-M-; D" . crux-duplicate-and-comment-current-line-or-region)
              ("C-x 4 !" . crux-delete-file-and-buffer)))

(use-package org
  :ensure
  :defer
  :custom
  (org-startup-indented t)
  (org-startup-with-link-previews t)
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  (org-use-sub-superscripts '{})
  (org-fold-catch-invisible-edits 'show-and-error)
  (org-special-ctrl-a/e t)
  (org-use-speed-commands t)
  :config
  (require 'org-mouse)
  :hook
  (org-mode . visual-line-mode))

(defun my-org-path (path)
  (expand-file-name path my-org-dir))

(defun my-org-require-at-heading ()
  (unless (org-at-heading-p) (user-error "The cursor must be at a heading")))

(defun my-org-has-tag-p (&rest tags)
  (let ((entry-tags (org-get-tags)))
    (seq-some (lambda (tag) (member tag entry-tags)) tags)))

(defun my-org-direct-parent-has-tag-p (&rest tags)
  (save-excursion
    (let ((parent-pos (org-up-heading-safe)))
      (when parent-pos
        (apply 'my-org-has-tag-p tags)))))

(defun my-org-now-timestamp ()
  (format-time-string "[%Y-%m-%d %a %H:%M]"))

(defun my-org-goto-first-heading ()
  (goto-char (point-min))
  (unless (org-at-heading-p) (org-forward-heading-same-level 1)))

(defun my-org-template (name)
  (expand-file-name (concat "templates/" name ".txt") user-emacs-directory))

(setq org-confirm-babel-evaluate nil)

(add-hook 'org-babel-after-execute-hook #'org-link-preview-refresh)

(with-eval-after-load 'org
  (org-babel-do-load-languages 'org-babel-load-languages
                               '((shell . t)
                                 (gnuplot . t))))

(defun my-org-copy-src-block ()
  (interactive)
  (let ((element (org-element-context)))
    (if (org-element-type-p element 'src-block)
        (let ((info (org-babel-get-src-block-info)))
          (kill-new (nth 1 info))
          (message "Source block copied"))
      (user-error "The cursor must be at a source block"))))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c Y") #'my-org-copy-src-block)
  (define-key org-mode-map [M-down-mouse-1] #'mouse-set-point)
  (define-key org-mode-map [M-mouse-1] #'my-org-copy-src-block))

(use-package org-auto-tangle
  :ensure
  :after org
  :hook (org-mode . org-auto-tangle-mode))

(with-eval-after-load 'org
  (require 'org-attach))

(setq org-attach-id-dir (expand-file-name "attachments" my-org-dir))
(setq org-attach-auto-tag nil)
(setq org-attach-use-inheritance t)

(with-eval-after-load 'org
  (require 'org-id))

(define-key global-map (kbd "C-c o C-i") #'org-id-get-create)

(define-key global-map (kbd "C-c l") #'org-store-link)

(setq org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)

(defun my-org-store-file-link ()
  (interactive)
  (let ((org-id-link-to-org-use-id nil))
    (call-interactively #'org-store-link)))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c L") #'my-org-store-file-link))

(setq org-tags-exclude-from-inheritance '("refile" "agenda" "project" "area" "sort" "commit"))

(setq org-modern-tag-faces '(("refile" :inherit default :height 0.75 :slant normal)
                             ("agenda" :inherit default :height 0.75 :slant normal)
                             ("project" :inherit default :height 0.75 :slant normal)
                             ("area" :inherit default :height 0.75 :slant normal)
                             ("sort" :inherit default :height 0.75 :slant normal)
                             ("log" :inherit default :height 0.75 :slant normal)
                             ("commit" :inherit default :height 0.75 :slant normal)))

(setq org-log-done 'time)

(setq org-priority-lowest 69)
(setq org-priority-default 68)

(defun my-org-complete-as-will-not-do ()
  (interactive)
  (my-org-require-at-heading)
  (when (not (string= (org-get-todo-state) "DONE"))
    (let ((heading (org-get-heading t t t t)))
      (org-todo 'done)
      (org-edit-headline (format "+%s+" heading)))))

(defun my-org-revert-will-not-do ()
  (ignore-errors
    (when (not (string= org-state "DONE"))
      (let ((heading (org-get-heading t t t t)))
        (when-let ((heading-clean (when (string-match (rx string-start "+" (group (1+ anychar)) "+" string-end) heading)
                                    (match-string 1 heading))))
          (org-edit-headline heading-clean))))))


(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c o x") #'my-org-complete-as-will-not-do)
  
  (add-hook 'org-after-todo-state-change-hook #'my-org-revert-will-not-do -10))

(defun my-org-touch-heading ()
  (interactive)
  (org-set-property "CREATED_AT" (my-org-now-timestamp)))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c o t") #'my-org-touch-heading))

(defun my-org-remove-prio-when-done ()
  (ignore-errors
    (when (string= org-state "DONE")
      (org-entry-put (point) "PRIORITY" nil))))

(add-hook 'org-after-todo-state-change-hook #'my-org-remove-prio-when-done -10)

(defun my-org-inbox-target ()
  (let ((file (my-org-path "agenda/inbox.org")))
    `(file+headline ,file "Items")))

(setq org-capture-templates
      `(("t" "to-do" entry ,(my-org-inbox-target) (file ,(my-org-template "todo")))
        ("n" "note" entry ,(my-org-inbox-target) (file ,(my-org-template "note")))
        ("l" "log" entry ,(my-org-inbox-target) (file ,(my-org-template "log")))
        ("L" "log (including year)" entry ,(my-org-inbox-target) (file ,(my-org-template "log-with-year")))
        ("j" "journal" entry (file+olp+datetree ,(my-org-path "journal.org")) "* %?")
        ("b" "bookmark" entry (file+headline ,(my-org-path "notes/bookmarks.org") "Inbox") (file ,(my-org-template "bookmark")))))

(define-key global-map (kbd "<f6>") #'org-capture)

(defun my-org-create-project ()
  (interactive)
  (require 'org)
  (let ((title (read-string "Title: ")))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (let ((dir (expand-file-name "agenda/projects" my-org-dir)))
      (let* ((prio-char (read-char "Priority [A-E] (or RET for default '#D'): "))
             (clean-prio-char (cond ((memq prio-char '(?\r ?\n)) ?D)
                                    ((and (>= prio-char ?a) (<= prio-char ?e)) (upcase prio-char))
                                    ((and (>= prio-char ?A) (<= prio-char ?E)) prio-char)
                                    (t ?D)))
             (prio-cookie (format "[#%c]" clean-prio-char))
             (filename (concat (thread-first title my-slugify my-slug-prepend-ts) ".org"))
             (path (expand-file-name filename dir))
             (id (org-id-new))
             (template (with-temp-buffer
                         (insert-file-contents (my-org-template "project"))
                         (buffer-string)))
             (timestamp (my-org-now-timestamp))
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
                ((eq choice ?s) (let ((name (my-slug-strip-ts (file-name-sans-extension (file-name-nondirectory path)))))
                                  (easysession-switch-to-and-restore-geometry name)
                                  (find-file path)
				  (tab-bar-rename-tab "Notes")))
                ((eq choice ?d) nil)))
        (message "Project created: %s" path)))))

(define-key global-map (kbd "C-c o c p") #' my-org-create-project)

(defun my-org-archive-project ()
  (interactive)
  (when (yes-or-no-p "Archive this project?")
    (my-org-goto-first-heading)
    (unless (and (org-at-heading-p) (my-org-has-tag-p "project"))
      (user-error "Not in a project buffer"))
    (let* ((file-path (buffer-file-name))
           (projects-dir (file-name-directory file-path))
           (archive-dir (expand-file-name "archive" projects-dir))
           (file-name (file-name-nondirectory file-path))
           (archive-path (expand-file-name file-name archive-dir)))
      (unless (file-directory-p archive-dir) (make-directory archive-dir))
      (org-entry-put (point) "ARCHIVED" (my-org-now-timestamp))
      (save-buffer)
      (rename-file file-path archive-path)
      (set-visited-file-name archive-path)
      (set-buffer-modified-p nil)
      (message "Project archived to %s" archive-path)
      (let ((session-name (thread-first file-name file-name-sans-extension my-slug-strip-ts)))
        (cond ((string= (easysession-get-session-name) session-name) (when (yes-or-no-p "Delete the session and switch to 'main'?")
                                                                       (easysession-switch-to-and-restore-geometry "main")
                                                                       (easysession-delete session-name)))
              ((file-exists-p (easysession-get-session-file-path session-name)) (when (yes-or-no-p (format "Delete session '%s'?" session-name))
                                                                                  (easysession-delete session-name))))))))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c o z") #'my-org-archive-project))

(defun my-org-create-area ()
  (interactive)
  (require 'org)
  (let ((title (read-string "Title: ")))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (let ((dir (expand-file-name "agenda/areas" my-org-dir)))
      (let* ((filename (concat (my-slugify title) ".org"))
             (path (expand-file-name filename dir))
             (id (org-id-new))
             (template (with-temp-buffer
                         (insert-file-contents (my-org-template "area"))
                         (buffer-string)))
             (timestamp (my-org-now-timestamp))
             (content (format template title id timestamp)))
        (when (file-exists-p path)
          (user-error "File already exists: %s" path))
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

(define-key global-map (kbd "C-c o c a") #'my-org-create-area)

(defun my-org-create-notes ()
  (interactive)
  (require 'org)
  (let ((title (read-string "Title: ")))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (let* ((dir (expand-file-name "notes" my-org-dir))
           (filename (concat (my-slugify title) ".org"))
           (path (expand-file-name filename dir))
           (id (org-id-new))
           (timestamp (my-org-now-timestamp))
           (template (with-temp-buffer
                       (insert-file-contents (my-org-template "notes"))
                       (buffer-string)))
           (content (format template title id timestamp)))
      (when (file-exists-p path)
        (user-error "File already exists: %s" path))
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

(define-key global-map (kbd "C-c o c n") #'my-org-create-notes)

(setq org-refile-targets '((org-agenda-files :tag . "refile")))

(setq org-refile-use-outline-path t)
(setq org-outline-path-complete-in-steps nil)

(defun my-org-do-refile-note (refile-f)
  (let ((original-targets org-refile-targets))
    (unwind-protect
        (let* ((org-file-regex (rx ".org" string-end))
               (targets (directory-files-recursively (expand-file-name "notes" my-org-dir) org-file-regex)))
          (setq org-refile-targets `((,targets :tag . "refile")))
          (apply refile-f ()))
      (setq org-refile-targets original-targets))))

(defun my-org-refile-note ()
  (interactive)
  (my-org-do-refile-note 'org-refile))

(defun my-org-refile-capture-note ()
  (interactive)
  (my-org-do-refile-note 'org-refile)
  (org-capture-finalize))

(defun my-org-refile-copy-note ()
  (interactive)
  (my-org-do-refile-note 'org-refile-copy))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c C-S-w") #'my-org-refile-note)
  (define-key org-mode-map (kbd "C-c M-W") #'my-org-refile-copy-note))

(with-eval-after-load 'org-capture
  (define-key org-capture-mode-map (kbd "C-c C-S-w") #'my-org-refile-capture-note))

(defconst my-org-default-timestamp "[1900-01-01 Mon 00:00]")

(defun my-org-extract-created-timestamp ()
  (or (org-entry-get nil "CREATED_AT") my-org-default-timestamp))

(defun my-org-extract-closed-timestamp ()
  (or (org-entry-get nil "CLOSED") my-org-default-timestamp))

(defun my-org-sort-entries ()
  (interactive)
  (my-org-require-at-heading)
  (let ((log (my-org-has-tag-p "log")))
    (let ((compare-func (if log 'org-string> 'org-string<))) ; Sort logs in reverse chronological order.
      (org-sort-entries nil ?f 'my-org-extract-created-timestamp compare-func)
      (org-sort-entries nil ?f 'my-org-extract-closed-timestamp compare-func))
    ;; By priority.
    (unless log (org-sort-entries nil ?p))
    ;; By to-do state.
    (unless log (org-sort-entries nil ?o))))

(defun my-org-format-buffer ()
  (interactive)
  (org-map-entries (lambda () (ignore-errors (my-org-sort-entries))) "sort" 'file)
  (org-cycle-set-startup-visibility))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c o s") #'my-org-sort-entries)
  (define-key org-mode-map (kbd "C-c o f") #'my-org-format-buffer)

  (add-hook 'org-after-refile-insert-hook #'my-org-format-buffer))

(define-key global-map (kbd "C-c a") #'org-agenda)

(setq org-agenda-files
      (list (expand-file-name "agenda" my-org-dir)
            (expand-file-name "agenda/projects" my-org-dir)
            (expand-file-name "agenda/areas" my-org-dir)))

(setq org-agenda-hide-tags-regexp (rx (or "project" "area")))

(add-to-list 'display-buffer-alist
             `(,(rx (or "*Org Agenda*" "*Agenda Commands*"))
               display-buffer-in-side-window
               (side . right)
               (slot . 0)
               (window-parameters . ((no-delete-other-windows . t)))
               (window-width . 100)
               (dedicated . t)))

(defun my-org-get-first-heading ()
  (save-excursion
    (save-restriction
      (widen)
      (my-org-goto-first-heading)
      (when (org-at-heading-p)
        (org-get-heading t t t t)))))

(defun my-org-agenda-category ()
  (if (derived-mode-p 'org-mode)
      (if (my-org-has-tag-p "project")
          ""
        (if-let ((top-level-heading (my-org-get-first-heading)))
            (if (> (length top-level-heading) 19)
                (concat (substring top-level-heading 0 18) "…")
              top-level-heading)
          (buffer-file-name)))
    ""))


(setq org-agenda-prefix-format '((agenda . " %i %-20(my-org-agenda-category) %?-12t% s")
                                 (todo . " %i %-20(my-org-agenda-category) ")
                                 (tags . " %i %-20(my-org-agenda-category) ")
                                 (search . " %i %-20(my-org-agenda-category) ")))

(defun my-org-day-agenda-task-prio-too-low-p ()
  (let ((priority (org-get-priority (thing-at-point 'line t))))
    (or (= priority 0)
        (and (<= priority 2000) (not (my-org-direct-parent-has-tag-p "agenda"))))))

(defun my-org-day-agenda-skip-task ()
  (let ((subtree-end (save-excursion (org-end-of-subtree t))))
    (when (or (or (org-get-scheduled-time (point)) (org-get-deadline-time (point)))
              (my-org-day-agenda-task-prio-too-low-p)
              (my-org-direct-parent-has-tag-p "commit"))
      subtree-end)))

(defun my-org-day-agenda-skip-project ()
  (let ((subtree-end (save-excursion (org-end-of-subtree t)))
        (priority (org-get-priority (thing-at-point 'line t))))
    (when (= priority 0)
      subtree-end)))

(defun my-org-day-agenda-skip-commitment ()
  (let ((subtree-end (save-excursion (org-end-of-subtree t))))
    (when (or (not (my-org-direct-parent-has-tag-p "commit"))
              (my-org-day-agenda-task-prio-too-low-p))
      subtree-end)))

(setq org-agenda-custom-commands
      '(("d" "Day" ((agenda "" ((org-agenda-span 1)
                                (org-agenda-skip-scheduled-if-done t)
                                (org-agenda-skip-deadline-if-done t)
                                (org-agenda-skip-timestamp-if-done t)))
                    (todo "TODO" ((org-agenda-overriding-header "Tasks")
                                  (org-agenda-skip-function 'my-org-day-agenda-skip-task)))
                    (tags "project" ((org-agenda-overriding-header "Projects")
                                     (org-agenda-sorting-strategy '(priority-down))
                                     (org-agenda-skip-function 'my-org-day-agenda-skip-project)))
                    (todo "TODO" ((org-agenda-overriding-header "Commitments")
                                  (org-agenda-skip-function 'my-org-day-agenda-skip-commitment)))))))

(defun my-checklist-create-run ()
  (interactive)
  (let ((template-path (if (derived-mode-p 'dired-mode) (dired-get-filename) (buffer-file-name))))
    (if (and (string= (file-name-directory template-path) (my-org-path "checklists/"))
             (string= (file-name-extension template-path t) ".org"))
        (let* ((template-name (file-name-nondirectory template-path))
               (run-name (my-slug-prepend-ts template-name "%Y%m%d"))
               (run-path (expand-file-name run-name (my-org-path "checklists/runs"))))
          (copy-file template-path run-path)
          (find-file-other-window run-path)
          (replace-regexp "YYYY-MM-DD" (format-time-string "%Y-%m-%d"))
          (goto-char (point-min))
          (flush-lines "^# -"))
      (user-error "Not a checklist template"))))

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
  :custom-face
  (org-modern-tag ((t (:background "unspecified" :slant italic :height 0.85 :box (:line-width -1 :color "#5f5f87")))))
  :config
  (global-org-modern-mode +1))

(use-package org-node
  :ensure
  :custom
  (org-mem-do-sync-with-org-id t)
  (org-mem-watch-dirs (list my-org-dir "~/stash"))
  (org-node-file-timestamp-format "%Y%m%dT%H%M%S-")
  (org-node-filter-fn (lambda (node)
                        (let ((file (org-mem-file node)))
                          (and
                           (or (string-prefix-p "~/org/" file) (string-prefix-p "~/stash/" file))
                           (not (string-prefix-p "~/org/agenda/projects/archive/" file))
                           (org-node-filter-no-roam-exclude-p node)))))
  :config
  (org-mem-updater-mode)
  (org-node-cache-mode)
  (org-node-backlink-mode)
  :bind (:map global-map
              ("M-s M-f" . org-node-find)
              ("M-s M-i" . org-node-insert-link)
              ("M-s M-t" . org-node-add-tags-here)))

(use-package toc-org
  :ensure
  :after org
  :hook
  (org-mode . toc-org-mode)
  (markdown-mode . toc-org-mode))

(add-hook 'prog-mode-hook #'display-line-numbers-mode)

(use-package transient
  :ensure
  :after magit)

(use-package magit
  :ensure
  :bind (:map global-map
              ("C-c g" . magit-file-dispatch)))

(use-package rainbow-delimiters
  :ensure
  :hook
  (prog-mode . rainbow-delimiters-mode))

(use-package lsp-mode
  :ensure
  :custom
  (lsp-keymap-prefix "C-c ;")
  (lsp-completion-provider :none)
  :commands lsp
  :bind (:map lsp-mode-map
              ("M-." . lsp-find-definition)
              ([M-down-mouse-1] . mouse-set-point)
              ([M-mouse-1] . lsp-find-definition)
              ([M-mouse-3] . xref-go-back)))

(defun my-lsp-configure-corfu ()
  (setq-local completion-styles '(orderless)
              completion-category-defaults nil))

(with-eval-after-load 'lsp-mode
  (add-hook 'lsp-mode-hook #'my-lsp-configure-corfu))

(add-hook 'emacs-lisp-mode-hook #'flymake-mode)

(use-package clojure-mode
  :ensure
  :mode "\\.clj\\'"
  :interpreter "clojure")

(with-eval-after-load 'clojure-mode
  (add-hook 'clojure-mode-hook #'lsp))

(use-package cider
  :ensure
  :hook (clojure-mode . cider-mode)
  :custom
  (cider-save-file-on-load t))

(use-package scala-ts-mode
  :ensure
  :mode "\\.scala\\'"
  :interpreter "scala")

(use-package pet
  :ensure
  :defer
  :after envrc
  :config
  (add-hook 'python-base-mode-hook 'pet-mode -10))

(use-package lsp-pyright
  :ensure t
  :defer
  :custom (lsp-pyright-langserver-command "basedpyright")
  :hook
  (python-mode . (lambda ()
                   (require 'lsp-pyright)
                   (lsp)))
  (python-ts-mode . (lambda ()
                      (require 'lsp-pyright)
                      (lsp))))

(use-package fish-mode
  :ensure
  :mode "\\.fish\\'")

(use-package envrc
  :ensure
  :hook (elpaca-after-init . envrc-global-mode))

(use-package just-mode
  :ensure
  :mode "/[Jj]ustfile\\'")

(when (bound-and-true-p my-enable-vterm)
  (use-package vterm
    :ensure
    :custom
    (vterm-max-scrollback 50000)
    (vterm-clear-scrollback-when-clearing t)
    :bind (:map global-map
                ("C-x v" . vterm)
                ("C-x 4 v" . vterm-other-window))))

(defun my-vterm-unbind-conflicting-keys ()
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

(add-hook 'vterm-mode-hook #'my-vterm-unbind-conflicting-keys)

(defun my-vterm-switch-to-new-buffer (name dir)
  (let ((default-directory dir))
    (vterm name)
    (switch-to-buffer name)))

(defun my-vterm-project (&optional prefix)
  (interactive "P")
  (if-let ((current-project (project-current)))
      (let ((root (project-root current-project))
            (target-buffer-name (format "*%s: vterm*" (project-name current-project))))
        (if (get-buffer target-buffer-name)
            (if prefix
                (let ((new-buffer-name (generate-new-buffer-name target-buffer-name)))
                  (my-vterm-switch-to-new-buffer new-buffer-name root))
              (switch-to-buffer target-buffer-name))
          (my-vterm-switch-to-new-buffer target-buffer-name root)))
    (message "Not in a project"))) ; TODO: Better to ask to select a project, similar to other project commands.

(when (bound-and-true-p my-enable-vterm)
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(my-vterm-project "Vterm" "V") t))

  (define-key global-map (kbd "C-x p v") #'my-vterm-project))

(use-package markdown-mode
  :ensure
  :mode "\\.\\(md\\|markdown\\)\\'")

(use-package csv-mode
  :ensure
  :mode "\\.\\(csv\\|tsv\\)\\'"
  :config
  (add-hook 'csv-mode-hook 'csv-align-mode)
  (add-hook 'tsv-mode-hook 'csv-align-mode))

(when (executable-find "gnuplot")
  (use-package gnuplot
    :ensure
    :mode "\\.gp\\'"))

(use-package pdf-tools
  :ensure
  :after auctex)

(use-package auctex
  :ensure
  :mode ("\\.tex\\'" . LaTeX-mode)
  :custom
  (TeX-view-program-selection '((output-pdf "PDF Tools")))
  :config
  (add-hook 'LaTeX-mode-hook #'visual-line-mode))

(if (executable-find "mpv")
    (use-package emms
      :ensure
      :custom
      (emms-player-list '(emms-player-mpv))
      (emms-player-mpv-update-metadata t)
      (emms-streams-file (expand-file-name "streams.emms" user-emacs-directory))
      :config
      (emms-all)
      :bind
      (("C-c r r" . emms-streams)
       ("C-c r p" . emms-pause)
       ("C-c r k" . emms-stop)))
  (warn "EMMS disabled: mpv executable not found"))

(when (executable-find "ledger")
  (use-package ledger-mode
    :ensure
    :defer
    :custom
    (ledger-default-date-format "%Y-%m-%d")
    (ledger-post-amount-alignment-column 80)
    :config
    (ledger-reports-add "assets" "%(binary) -f %(ledger-file) bal ^Assets --real")
    (ledger-reports-add "budget" "%(binary) -f %(ledger-file) bal ^Envelopes:Budget ^Envelopes:Funds")
    (ledger-reports-add "commitments" "%(binary) -f %(ledger-file) bal ^Envelopes:Committed --pivot category --sort display_total --invert")
    (ledger-reports-add "consumables" "%(binary) -f %(ledger-file) bal ^Expenses:Consumables --pivot category --sort display_total --invert")
    (ledger-reports-add "last-month-expenses" "%(binary) -f %(ledger-file) --invert --period 'last month' --sort display_total bal ^Expenses")))

(defconst my-gptel-prompt-prefix "user> ")
(defconst my-gptel-response-prefix "assistant> ")

(use-package gptel
  :ensure
  :custom
  (gptel-model 'gpt-6.1-terra)
  (gptel-default-mode 'my-gptel-mode)
  (gptel-prompt-prefix-alist
   `((my-gptel-mode . ,my-gptel-prompt-prefix)
     (org-mode . ,my-gptel-prompt-prefix)
     (markdown-mode . ,my-gptel-prompt-prefix)
     (text-mode . ,my-gptel-prompt-prefix)))
  (gptel-response-prefix-alist
   `((my-gptel-mode . ,my-gptel-response-prefix)
     (org-mode . ,my-gptel-response-prefix)
     (markdown-mode . ,my-gptel-response-prefix)
     (text-mode . ,my-gptel-response-prefix)))
  (gptel-response-separator "\n\n")
  :config
  (setq gptel-backend
        (gptel-make-openai-responses "OpenAI"
          :key #'gptel-api-key-from-auth-source
          :stream t
          :request-params '(:tools [(:type "web_search")])))
  :bind
  (("C-c SPC" . gptel)
   ("C-c m" . gptel-menu))
  :bind
  (:map gptel-mode-map
        ("C-c x" . gptel-abort)))

(define-derived-mode my-gptel-mode markdown-mode "MyGPT")

(defun my-gptel-init ()
  (require 'gptel)
  (gptel-mode 1)
  (visual-line-mode 1))

(add-to-list 'auto-mode-alist '("\\.gpt\\'" . my-gptel-mode))

(add-hook 'my-gptel-mode-hook #'my-gptel-init)

(defun my-gptel-send-at-end ()
  (interactive)
  (deactivate-mark)
  (goto-char (point-max))
  (gptel-send))

(with-eval-after-load 'gptel
  (define-key gptel-mode-map (kbd "C-c C-c") #'my-gptel-send-at-end))

(defun my-gptel-erase-buffer ()
  (interactive)
  (erase-buffer)
  (insert my-gptel-prompt-prefix))

(with-eval-after-load 'gptel
  (define-key gptel-mode-map (kbd "C-c d h") #'my-gptel-erase-buffer))

(use-package htmlize
  :ensure
  :after anki-editor)

(use-package anki-editor
  :ensure
  :bind (:map anki-editor-mode-map
              ("C-M-<return>" . anki-editor-insert-note)
              ("C-c p p" . anki-editor-push-note-at-point)
              ("C-c p P" . anki-editor-push-notes)
              ("C-c p n" . anki-editor-push-new-notes)
              ("C-c p r" . anki-editor-retry-failure-notes)
              ("C-c M-z" . anki-editor-cloze-dwim)))

(define-derived-mode my-anki-mode org-mode "Anki")

(add-to-list 'auto-mode-alist '("\\.anki\\'" . my-anki-mode))

(defun my-anki-init ()
  ;; Anki Editor requires Org mode.
  (let ((major-mode 'org-mode))
    (anki-editor-mode +1)))

(add-hook 'my-anki-mode-hook #'my-anki-init)

(defconst my-tts-voices '(("German" . ("de-DE-KatjaNeural"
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

(defun my-tts-random-voice (language)
  (if-let ((voices (cdr (assoc language my-tts-voices))))
      (nth (random (length voices)) voices)
    (user-error "Unknown language: %s" language)))

(defun my-tts-voice (language)
  (if-let ((voice (org-entry-get-with-inheritance "TTS_VOICE")))
      voice
    (my-tts-random-voice language)))

(defun my-tts-gen (start end &optional prefix)
  (interactive "r\nP")
  (let ((title (last (org-get-outline-path)))
        (text (buffer-substring-no-properties start end))
        (language (org-entry-get nil "TTS_LANG" t)))
    (unless language (user-error "TTS_LANG property is missing"))
    (let* ((dir (org-attach-dir-get-create))
           (filename (concat (thread-first title my-slugify my-slug-prepend-ts (my-slug-truncate 64)) ".mp3"))
           (path (expand-file-name filename dir))
           (voice (my-tts-voice language)))
      (message "Generating audio for note '%s' using voice '%s'" title voice)
      (let ((status (call-process "edge-tts" nil nil nil"--write-media" path "--voice" voice "--text" text)))
        (if (equal status 0)
            (let ((attachment-link (format "[[attachment:%s]]" path)))
              (if prefix
                  (progn
                    (insert (format "\n\n%s" attachment-link))
                    (my-tts-play-attached-mp3))
                (kill-new attachment-link)
                (message "Added the attachment link to the kill-ring")))
          (when (file-exists-p path)
            (delete-file path))
          (error "edge-tts failed: %s" status))))))


(define-key my-anki-mode-map (kbd "C-c v g") #'my-tts-gen)

(defun my-tts-play-attached-mp3 ()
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

(define-key my-anki-mode-map (kbd "C-c v p") #'my-tts-play-attached-mp3)
