(require 'cl-lib)

(defun my-emacs/macos-p ()
  (eq system-type 'darwin))

(defun my-emacs/linux-p ()
  (eq system-type 'gnu/linux))

(defun my-emacs/windows-p ()
  (eq system-type 'windows-nt))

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

(defun my-emacs/toggle-modus-theme ()
  (interactive)
  (let ((theme (if (eq (modus-themes-get-current-theme) my-ui-default-modus-theme)
                   my-ui-other-modus-theme ;; TODO: Can be nil?
                 my-ui-default-modus-theme)))
    (modus-themes-load-theme theme)))

(define-key global-map (kbd "<f9> t") #'my-emacs/toggle-modus-theme)

(defun my-emacs/set-default-theme-and-font ()
  (and my-ui-default-modus-theme (modus-themes-load-theme my-ui-default-modus-theme))

  (when (and my-ui-default-font my-ui-default-font-height)
    (set-face-attribute 'default nil :font my-ui-default-font :height my-ui-default-font-height)
    (set-frame-font my-ui-default-font nil t))

  (when my-ui-default-emoji-font
    (set-fontset-font t 'unicode my-ui-default-emoji-font nil 'append)))

(add-hook 'elpaca-after-init-hook #'my-emacs/set-default-theme-and-font)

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

(use-package project
  :config
  (add-to-list 'project-switch-commands '(project-dired "Dired" "<return>") t))

(use-package savehist
  :config
  (savehist-mode))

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

;; TODO: Bind
(defun my-org/rg-org-dir (arg)
  (interactive "P")
  (let ((query (read-string "Query: ")))
    (if arg
        (rg-run query "everything" my-org-dir nil nil '("--no-ignore"))
      (rg query "*.org" my-org-dir))))

;; TODO: Bind
(defun my-org/store-file-link ()
  (interactive)
  (let ((org-id-link-to-org-use-id nil))
    (call-interactively #'org-store-link)))

(use-package rg
  :ensure
  :bind (:map global-map
              ("M-s R" . rg-menu)

              ("C-x p g" . rg-dwim-project-dir)
              ("C-x p G" . rg-project)))

;;; Smartparens
;; https://github.com/Fuco1/smartparens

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

;;; Whole Line or Region
;; https://github.com/purcell/whole-line-or-region

(use-package whole-line-or-region
  :ensure
  :demand
  :config
  (whole-line-or-region-global-mode +1)
  :bind (:map global-map
              ("M-/" . whole-line-or-region-comment-dwim)))

;;; Multiple Cursors
;; https://github.com/magnars/multiple-cursors.el

(use-package multiple-cursors
  :ensure
  :bind (:map global-map
              ("C-c k l" . mc/edit-lines)
              ("C-+" . mc/mark-next-like-this)
              ("C-c k m" . mc/mark-all-dwim)
              ("C-S-<mouse-1>" . mc/add-cursor-on-click)
              ("C-<return>" . set-rectangular-region-anchor)))

;;; Expand Region
;; https://github.com/magnars/expand-region.el

(use-package expand-region
  :ensure
  :bind (:map global-map
              ("C-=" . er/expand-region)))

;;; Go to Char
;; https://github.com/arttsu/iy-go-to-char (forked from https://github.com/doitian/iy-go-to-char)

(use-package iy-go-to-char
  :ensure (:host github :repo "arttsu/iy-go-to-char")
  :bind (:map global-map
              ("M-g f" . iy-go-to-char)
              ("M-g F" . iy-go-to-char-backward)
              ("M-g t" . iy-go-up-to-char)
              ("M-g T" . iy-go-up-to-char-backward)
              ("M-g ;" . iy-go-to-or-up-to-continue)
              ("M-g ," . iy-go-to-or-up-to-continue-backward)))

;;; Rainbow Delimiters
;; https://github.com/Fanael/rainbow-delimiters

(use-package rainbow-delimiters
  :ensure
  :hook
  (prog-mode . rainbow-delimiters-mode))

;;; Ace Window
;; https://github.com/abo-abo/ace-window

(use-package ace-window
  :ensure
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?k ?l))
  (aw-scope 'frame)
  :bind
  ("M-o" . ace-window))

;;; Pulsar
;; https://protesilaos.com/emacs/pulsar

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

;;; Transpose Frame
;; https://github.com/emacsorphanage/transpose-frame

(use-package transpose-frame
  :ensure)

;;; Vertico
;; https://github.com/minad/vertico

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

;;; Orderless
;; https://github.com/oantolin/orderless

(use-package orderless
  :ensure
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion)))))

;;; Corfu
;; https://github.com/minad/corfu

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

;;; Consult
;; https://github.com/minad/consult

(use-package consult
  :ensure
  :config
  ;; Don't live-preview buffers to avoid triggering package loading
  ;; (especially Org).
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
              ("M-g o" . consult-outline)
              ("M-g !" . consult-flymake)
              ("M-s l" . consult-line)
              ("M-s k" . consult-keep-lines)
              ("M-s f" . consult-focus-lines)
              ("M-s r" . consult-ripgrep)))

;;; rg.el


;;; Avy
;; https://github.com/abo-abo/avy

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

;;; Link Hint
;; https://github.com/noctuid/link-hint.el

(use-package link-hint
  :ensure
  :bind (:map global-map
              ("C-c f" . link-hint-open-link)
              ("C-c y" . link-hint-copy-link)))

;;; Jinx
;; https://github.com/minad/jinx

(when my-jinx-languages
  (use-package jinx
    :ensure
    :custom
    (jinx-languages my-jinx-languages)
    :hook
    (emacs-startup . global-jinx-mode)
    :bind (:map global-map
                ("M-$" . jinx-correct)
                ("C-M-$" . jinx-languages))))

;;; Ledger
;; https://github.com/ledger/ledger-mode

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
    (ledger-reports-add "bal-this-month" "%(binary) -f %(ledger-file) --invert --period 'this month' -S amount bal ^Income ^Expenses")
    (ledger-reports-add "bal-last-month" "%(binary) -f %(ledger-file) --invert --period 'last month' -S amount bal ^Income ^Expenses")
    (ledger-reports-add "bal-this-week" "%(binary) -f %(ledger-file) --invert --period 'this week' -S amount bal ^Income ^Expenses")
    (ledger-reports-add "bal-last-week" "%(binary) -f %(ledger-file) --invert --period 'last week' -S amount --limit 'account !~ /:(MM|BM|YY)$/' bal ^Income ^Expenses")
    (ledger-reports-add "fixed-last-month" "%(binary) -f %(ledger-file) --invert --period 'last month' bal ^Expenses and \"expr\" \"has_tag('monthly')\" --depth=2")
    (ledger-reports-add "fixed-last-year" "%(binary) -f %(ledger-file) --invert --period 'last year' bal ^Expenses and \"expr\" \"has_tag('fixed') and not has_tag('monthly')\" --depth=2")
    (ledger-reports-add "time-today" "%(binary) -f %(ledger-file) bal --time-colon")
    (ledger-reports-add "last-month-expenses" "%(binary) -f %(ledger-file) --invert --period 'last month' --sort display_total bal ^Expenses")
    (ledger-reports-add "last-month-surprises" "%(binary) -f %(ledger-file) reg -p 'last month' -S amount Unbudgeted")))

;;; Org

(defun my-org-play-mp3-attachment ()
  (interactive)
  (let ((element (org-element-context)))
    (if (org-element-type-p element 'link)
        (let ((type (org-element-property :type element))
              (path (org-element-property :path element)))
          (cond ((not (string= type "attachment")) (user-error "Not an attachment"))
                ((not (string= (file-name-extension path) "mp3")) (user-error "Not an mp3"))
                (t (let ((full-path (org-attach-expand path)))
                     (make-process :name "org-play-mp3-attachment"
                                   :buffer nil
                                   :command (list "mpv" "--terminal=no" full-path)
                                   :noquery t
                                   :connection-type 'pipe)))))
      (user-error "No link"))))

(defun my-org-copy-src-block ()
  (interactive)
  (let ((element (org-element-context)))
    (if (org-element-type-p element 'src-block)
        (let ((info (org-babel-get-src-block-info)))
          (kill-new (nth 1 info))
          (message "Source block copied"))
      (user-error "No src block"))))

;;;; MPV

(defvar my-mpv-control-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q")   #'my-mpv-quit)
    (define-key map (kbd "n")   #'my-mpv-next)
    (define-key map (kbd "p")   #'my-mpv-prev)
    (define-key map (kbd "SPC") #'my-mpv-pause)
    map))

(define-minor-mode my-mpv-control-mode
  "Simple controls for an mpv terminal buffer."
  :lighter " MPV"
  :keymap my-mpv-control-mode-map

  (setq-local
   header-line-format
   " MPV   q quit   SPC pause   n next   p previous"))

(defun my-mpv-send (key)
  (let ((proc (get-buffer-process (current-buffer))))
    (unless (and proc (process-live-p proc))
      (user-error "mpv is not running"))
    (process-send-string proc key)))

(defun my-mpv-pause ()
  (interactive)
  (my-mpv-send " "))

(defun my-mpv-next ()
  (interactive)
  ;; mpv's normal next-playlist-entry key
  (my-mpv-send ">"))

(defun my-mpv-prev ()
  (interactive)
  ;; mpv's normal previous-playlist-entry key
  (my-mpv-send "<"))

(defun my-mpv-quit ()
  (interactive)
  (let ((proc (get-buffer-process (current-buffer))))
    ;; Ask mpv to quit cleanly.
    (when (and proc (process-live-p proc))
      (process-send-string proc "q"))

    ;; Immediately get this window out of the way.
    (quit-window)))

(require 'term)

(defun my-mpv-executable ()
  (or (executable-find "mpv")
      (and (file-executable-p "/opt/homebrew/bin/mpv")
           "/opt/homebrew/bin/mpv")
      (and (file-executable-p "/usr/local/bin/mpv")
           "/usr/local/bin/mpv")
      (user-error "Could not find mpv")))

(defun my-org-mpv-shuffle (path)
  "Play all media in PATH shuffled in a dedicated Emacs buffer."
  (interactive "DDirectory: ")

  (let* ((dir (expand-file-name path))

         (files
          (directory-files
           dir t
           "\\.\\(mp3\\|flac\\|m4a\\|ogg\\|opus\\|wav\\|mp4\\|mkv\\|webm\\)$"))

         (name
          (format "mpv: %s"
                  (file-name-nondirectory
                   (directory-file-name dir))))

         (buffer
          (apply
           #'make-term
           name
           (my-mpv-executable)
           nil
           (append
            '("--shuffle"
              "--no-video"
              "--term-osd=force"

              ;; Our custom live status line:
              "--term-status-msg=♫ [${playlist-pos-1}/${playlist-count}] ${filename}   ${playback-time} / ${duration}  (${percent-pos}%)")
            files))))

    (unless files
      (user-error "No media files found in %s" dir))

    (with-current-buffer buffer
      (term-mode)
      (term-char-mode)
      (my-mpv-control-mode 1)

      ;; Clean up the Emacs buffer when mpv exits.
      (let ((proc (get-buffer-process buffer)))
        (process-put proc 'my-mpv-buffer buffer)

        (set-process-sentinel
         proc
         (lambda (process _event)
           (unless (process-live-p process)
             (let ((buf (process-get process 'my-mpv-buffer)))
               (when (buffer-live-p buf)
                 (kill-buffer buf))))))))

    ;; Show controller in another window.
    (display-buffer buffer)

    buffer))

;;;; Org Config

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
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  (org-log-done 'time)
  (org-priority-lowest 69)
  (org-priority-default 68)
  (org-refile-use-outline-path t)
  (org-outline-path-complete-in-steps nil)
  (org-confirm-babel-evaluate nil)
  (org-refile-targets '((org-agenda-files :tag . "refile")))
  (org-tags-exclude-from-inheritance '("refile" "agenda" "project" "area" "sort" "checklist" "attachments" "long" "commit"))
  (org-attach-id-dir (expand-file-name "attachments" my-org-dir))
  (org-attach-auto-tag nil)
  (org-attach-use-inheritance t)
  (org-agenda-prefix-format '((agenda . " %i %-20(my-org-agenda-category) %?-12t% s")
                              (todo . " %i %-20(my-org-agenda-category) ")
                              (tags . " %i %-20(my-org-agenda-category) ")
                              (search . " %i %-20(my-org-agenda-category) ")))
  (org-agenda-hide-tags-regexp (rx (or "project" "area" "ATTACH" "long")))
  (org-habit-graph-column 60)
  (org-habit-show-done-always-green t)

  :init
  (require 'org-capture)
  :config
  (require 'org-id)
  (require 'org-attach)
  (require 'org-habit)
  (require 'org-mouse)
  (require 'my-org)
  (my-org-setup-gtd-and-knowledge-management)
  (setq org-capture-templates (my-org-capture-templates))
  (setq org-agenda-files (my-org-agenda-files))
  (setq org-agenda-custom-commands (my-org-day-agenda-commands my-org-day-agenda-include-shared-by-default))
  (add-hook 'org-after-todo-state-change-hook #'my-org-remove-priority-when-done -10)
  (add-hook 'org-after-todo-state-change-hook #'my-org-revert-wont-do -10)
  (add-hook 'org-after-todo-state-change-hook #'my-org-checklist-auto-advance +10)
  (add-hook 'org-after-refile-insert-hook #'my-org-format-buffer)
  (add-hook 'org-mode-hook #'my-org-font-lock-add-keywords)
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
  (org-link-set-parameters
   "mpv-shuffle"
   :follow #'my-org-mpv-shuffle)
  :bind (:map global-map
              ("C-c c" . org-capture)
              ("C-c a" . org-agenda)
              ("C-c l" . org-store-link)
              ("C-c i" . my-org-capture-inbox/body)
              ("<f6>" . my-org-capture-inbox/body)
              ("C-c J" . my-org-capture-journal-entry)
              ("C-c o c p" . my-org-create-project)
              ("C-c o c a" . my-org-create-area)
              ("C-c o c n" . my-org-create-notes))
  :bind (:map org-mode-map
              ("C-c C-S-w" . my-org-refile-note)
              ("C-c M-W" . my-org-refile-copy-note)
              ("C-c o f" . my-org-format-buffer)
              ("C-c o s" . my-org-sort-entries)
              ("C-c o r" . my-org-checklist-reset)
              ("C-c o C-i" . org-id-get-create)
              ("C-c o t" . my-org-touch-heading)
              ("C-c o x" . my-org-complete-as-wont-do)
              ("C-c L" . my-org-paste-as-link)
              ("C-c o z" . my-org-archive-project)
              ("C-c o X" . my-org-exclude-node))
  :bind (:map org-capture-mode-map
              ("C-c C-S-w" . my-org-refile-capture-note)))

;;;; Org Modern
;; https://github.com/minad/org-modern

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
  (org-modern-tag-faces '(("ATTACH" :background "CornflowerBlue" :foreground "White" :slant normal)
                          ("IMPORTANT" :background "Firebrick2" :foreground "White" :slant normal :box (:line-width -1 :color "Firebrick2"))
                          ("refile" :inherit default :height 0.75 :slant normal)
                          ("agenda" :inherit default :height 0.75 :slant normal)
                          ("project" :inherit default :height 0.75 :slant normal)
                          ("area" :inherit default :height 0.75 :slant normal)
                          ("sort" :inherit default :height 0.75 :slant normal)
                          ("log" :inherit default :height 0.75 :slant normal)
                          ("checklist" :inherit default :height 0.75 :slant normal)
                          ("attachments" :inherit default :height 0.75 :slant normal)
                          ("long" :inherit default :height 0.75 :slant normal)
                          ("commit" :inherit default :height 0.75 :slant normal)
                          ("AIChat" :background "MediumPurple1" :foreground "White")
                          ("favorite" :background "VioletRed1" :foreground "White")
                          ("salsa" :background "LimeGreen" :foreground "Black")
                          ("birthday" :background "yellow" :foreground "Black")))
  :custom-face
  (org-modern-tag ((t (:background "unspecified" :slant italic :height 0.85 :box (:line-width -1 :color "#5f5f87")))))
  :config
  (global-org-modern-mode +1))

;;;; Org Node
;; https://github.com/meedstrom/org-node

(use-package org-node
  :ensure
  :custom
  (org-mem-do-sync-with-org-id t)
  (org-mem-watch-dirs (list my-org-dir "~/stash"))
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

;;; Anki Editor
;; https://github.com/louietan/anki-editor

(use-package anki-editor
  :ensure
  :init
  (require 'my-anki)
  :hook (my-anki-mode . my-anki-mode-init)
  :config
  (add-to-list 'anki-editor-ignored-org-tags "ATTACH")
  :bind (:map my-anki-mode-map
              ("C-M-<return>" . anki-editor-insert-note)
              ("C-c p p" . anki-editor-push-note-at-point)
              ("C-c p P" . anki-editor-push-notes)
              ("C-c p n" . anki-editor-push-new-notes)
              ("C-c p r" . anki-editor-retry-failure-notes)
              ("C-c M-z" . anki-editor-cloze-dwim)
              ("C-c v g" . anki-editor-tts-generate)
              ("C-c v G" . my-anki-tts)
              ("C-c v p" . anki-editor-tts-play)))

;;; AUCTeX
;; https://www.gnu.org/software/auctex/

(use-package auctex
  :ensure
  :config
  (add-hook 'LaTeX-mode-hook #'visual-line-mode))

;;; PDF Tools
;; https://github.com/vedang/pdf-tools

(use-package pdf-tools
  :ensure
  :custom
  (TeX-view-program-selection '((output-pdf "PDF Tools"))))

;;; Markdown Mode
;; https://github.com/jrblevin/markdown-mode

(use-package markdown-mode
  :ensure)

;;; Htmlize
;; https://github.com/emacsorphanage/htmlize

;; Needed it for exporting Anki notes containing source code.

(use-package htmlize
  :ensure t)

;;; Vterm
;; https://github.com/akermu/emacs-libvterm

(when my-use-vterm
  (use-package vterm
    :ensure t
    :custom
    (vterm-max-scrollback 50000)
    (vterm-clear-scrollback-when-clearing t)
    :config
    (require 'my-vterm)
    (add-hook 'vterm-mode-hook #'my-vterm-unbind-keys)
    :bind (:map global-map
                ("C-x v" . vterm)
                ("C-x 4 v" . vterm-other-window)
                ("C-x p v" . my-vterm-project))))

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
