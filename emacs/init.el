;;; init --- Entry point for my configuration -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;; cc-mode's level 3 colors names past the region being refreshed, where
;; plain-code-fontify has already run
(setq font-lock-maximum-decoration '((c-mode . 2) (c++-mode . 2) (glsl-mode . 2) (t . t))
      inhibit-startup-message t)
(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(global-font-lock-mode 1)

(use-package emacs :ensure nil :config (setq ring-bell-function #'ignore))

(setq custom-file "~/.config/emacs/custom-file.el")

(load custom-file 'noerror)

(setq packages "~/.config/emacs/packages.el")
(load-file packages)

(setq config "~/.config/emacs/config.el")
(load-file config)

;;; init.el ends here

