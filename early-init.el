;; -*- lexical-binding: t; -*-

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

(setq package-enable-at-startup nil)

(load (expand-file-name "elpaca-bootstrap.el" user-emacs-directory) nil 'nomessage)

(elpaca elpaca-use-package
  (elpaca-use-package-mode))

;;; Variables

;;;; Org Variables

(defvar my-org/dir nil)

;;;; UI Variables

(defvar my-ui-default-modus-theme 'modus-operandi)
(defvar my-ui-other-modus-theme 'modus-vivendi)
(defvar my-ui-default-font nil)
(defvar my-ui-default-font-height nil)
(defvar my-ui-default-emoji-font nil)

;;;; Functionality Variables

;; TODO: Should these use 'my-emacs' prefix?

(defvar my-jinx/languages nil)

(defvar my-vterm/flag nil)

(defvar my-custom-file (expand-file-name "custom.el" user-emacs-directory))

;;; Secrets

(defvar my-email nil)

;;;; Load Local Overrides

(let ((file (expand-file-name "local.el" user-emacs-directory)))
  (when (file-readable-p file)
    (load file nil 'nomessage)))

;;; Load Custom File

(when (file-readable-p my-custom-file)
  (load-file my-custom-file))

;;; Set up org dir

(when my-org/dir
  (unless (file-directory-p my-org/dir)
    (copy-directory (expand-file-name "templates/org" user-emacs-directory) my-org/dir)))
