;; -*- lexical-binding: t; -*-

(setq package-enable-at-startup nil)

(load (expand-file-name "elpaca-bootstrap.el" user-emacs-directory) nil 'nomessage)

(elpaca elpaca-use-package
  (elpaca-use-package-mode))

(let ((file (expand-file-name "local.el" user-emacs-directory)))
  (when (file-readable-p file)
    (load file nil 'nomessage)))
