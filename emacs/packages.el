;;; packages --- All plugins used in my config -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package general
  :config
  (general-create-definer good-leader-key
    :prefix "C-c")
  (general-define-key
   "C-<return>" '(lambda () (interactive)
                   (end-of-line)
                   (newline-and-indent))

   "C-S-<return>" '(lambda () (interactive)
                     (beginning-of-line)
                     (newline)
                     (forward-line -1)
                     (indent-according-to-mode))

   "M-p" '(lambda () (interactive)
            (transpose-lines 1)
            (forward-line -2))

   "M-n" '(lambda () (interactive)
            (forward-line 1)
            (transpose-lines 1)
            (forward-line -1))

   "C-l" '(lambda () (interactive)
            (move-beginning-of-line 1)
            (kill-line)
            (yank)
            (open-line 1)
            (forward-line 1)
            (yank))
   "C-," '(lambda () (interactive)
            (recenter-top-bottom)))

  (good-leader-key
   "f c" '((lambda () (interactive) (find-file "~/.dotfiles/emacs/init.el")) :wk "Edit emacs config")
   "e s" '(eshell :wk "Eshell")
   "t v" '(vterm-toggle :wk "Toggle vterm")
   "h f" '(describe-function :wk "Describe function")
   "h v" '(describe-variable :wk "Describe variable")
   "h r r" '((lambda () (interactive)
               (load-file "~/.config/emacs/init.el"))
             :wk "Reload emacs config")
   "c c" '(comment-line :wk "Comment lines")))

(use-package sudo-edit
  :config
  (good-leader-key
   "f u" '(sudo-edit-find-file :wk "Sudo find file")
   "f U" '(sudo-edit :wk "Sudo edit file")))

(use-package transient)
(use-package magit)
(use-package seq)
(use-package ripgrep)

(use-package cmake-mode
  :config (setq cmake-tab-width 4))

(use-package meson-mode
  :config (setq meson-indent-basic 4))

(use-package glsl-mode)

;; Do NOT load the bundled slang-lsp.el -- it wires slangd to eglot
(use-package slang-mode
  :mode (("\\.slang\\'" . slang-mode)
         ("\\.sl\\'" . slang-mode)
         ("\\.slangh\\'" . slang-mode)))

(use-package go-mode)

(use-package rust-mode)

(use-package lua-mode)

(use-package zig-mode
  :config
  (setq zig-format-on-save nil))

(use-package odin-mode
  :mode "\\.odin\\'")

(use-package nix-mode
  :mode "\\.nix\\'")

(use-package parinfer-rust-mode
  :config (setq parinfer-rust-preferred-mode 'smart)
  :hook (emacs-lisp-mode)
  :init (setq parinfer-rust-auto-download t))

(use-package which-key
  :init
  (which-key-mode 1)
  :config
  (setq which-key-side-window-location 'bottom
        which-key-sort-order #'which-key-key-order-alpha
        which-key-sort-uppercase-first nil
        which-key-add-column-padding 1
        which-key-max-display-columns nil
        which-key-min-display-lines 6
        which-key-side-window-slot -10
        which-key-side-window-max-height 0.25
        which-key-idle-delay 0.8
        which-key-max-description-length 25
        which-key-allow-imprecise-window-fit t
        which-key-separator " -> "))

(use-package ivy
  :config
  (setq ivy-use-virtual-buffers t
        enable-recursive-minibuffers t)
  (ivy-mode))


(use-package vterm
  :ensure nil
  :config
  (setq shell-file-name (executable-find "bash")
        vterm-max-scrollback 5000))

(use-package vterm-toggle
  :after vterm
  :config
  (setq vterm-toggle-fullscreen-p nil
        vterm-toggle-scope 'project))

(defun devshell-emacs-entry (variable extension)
  (if-let* ((config (getenv variable)))
      (let ((entries (ignore-errors (json-parse-string config :array-type 'list))))
        (if (hash-table-p entries)
            (gethash extension entries 'missing)
          (message "%s must be a JSON object" variable)
          'missing))
    'missing))

(defun devshell-emacs-use-mode (entry extension)
  (pcase entry
    ('missing nil)
    ((and `(,name ,prefix)
          (guard (and (stringp name) (string-match-p "\\`[[:alnum:]_+-]+-mode\\'" name)
                      (stringp prefix) (file-name-absolute-p prefix))))
     (condition-case err
         (let* ((mode (intern name))
                (site-lisp (expand-file-name "share/emacs/site-lisp" prefix))
                (libraries (append (file-expand-wildcards (expand-file-name "elpa/*" site-lisp))
                                   (list site-lisp) load-path)))
           (unless (file-directory-p site-lisp)
             (error "Missing Emacs packages in %s" prefix))
           (let ((load-path libraries)
                 (auto-mode-alist auto-mode-alist))
             (unless (fboundp mode)
               (load name nil t))
             (funcall mode))
           (setq-local load-path libraries))
       (error (message "EMACS_MODES .%s: %s" extension (error-message-string err)))))
    (_ (message "Invalid EMACS_MODES entry for .%s" extension))))

(defun devshell-emacs-maybe-use-mode ()
  "Use the dev shell's major mode for an unrecognized file.
EMACS_MODES maps extensions to [major mode, Nix Emacs package bundle]."
  (when-let* (((eq major-mode 'fundamental-mode))
              (file buffer-file-name)
              ((not (file-remote-p file)))
              (extension (file-name-extension file)))
    (devshell-emacs-use-mode (devshell-emacs-entry "EMACS_MODES" extension) extension)))

(add-hook 'find-file-hook #'devshell-emacs-maybe-use-mode)

(use-package counsel
  :config (counsel-mode))

(defun switch-themes (themes)
  "Make THEMES the only enabled themes."
  (unless (equal themes custom-enabled-themes)
    (mapc #'disable-theme custom-enabled-themes)
    ;; Loaded themes are only enabled, since reloading drops face overrides
    (dolist (theme (reverse themes))
      (if (custom-theme-p theme)
          (enable-theme theme)
        (load-theme theme t)))))

(defun preview-theme ()
  "Pick a theme, applying each candidate as it is selected.
Quitting restores the previous themes."
  (interactive)
  (let ((old (copy-sequence custom-enabled-themes))
        (themes (mapcar #'symbol-name (custom-available-themes)))
        done)
    (unwind-protect
        (progn
          (ivy-read "Theme: " themes
                    :require-match t
                    :preselect (symbol-name (car old))
                    :caller 'preview-theme
                    :update-fn
                    (lambda ()
                      (let ((theme (ivy-state-current ivy-last)))
                        (when (member theme themes)
                          (with-demoted-errors "Theme error: %S"
                            (switch-themes (list (intern theme))))))))
          (setq done t))
      (unless done (switch-themes old)))))

(use-package corfu
  :init (global-corfu-mode))

(use-package emacs
  :custom
  (tab-always-indent 'complete)
  (text-mode-ispell-word-completion nil)
  (read-extend-command-predicate #'command-completion-default-include-p))

(use-package projectile
  :config
  (projectile-mode +1)
  (setq projectile-project-search-path '("~/projects/" "~/projects/saiyans/" "~/playgrounds/"))
  (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
  ;; Prefer any other build system over nix.
  (projectile-update-project-type 'nix :precedence 'low)
  (projectile-update-project-type 'nix-flake :precedence 'low))

(use-package multiple-cursors
  :config
  (global-set-key (kbd "C-S-c C-S-c") 'mc/edit-lines)
  (global-set-key (kbd "C->") 'mc/mark-next-like-this)
  (global-set-key (kbd "C-<") 'mc/mark-previous-like-this)
  (global-set-key (kbd "C-c C-<") 'mc/mark-all-like-this)
  (global-set-key (kbd "C-\"") 'mc/skip-to-next-like-this)
  (global-set-key (kbd "C-:") 'mc/skip-to-previous-like-this))

(use-package highlight-numbers
  :hook ((prog-mode . highlight-numbers-mode)))

(use-package parchment-theme)
;;  :config (load-theme 'parchment))

(use-package kaolin-themes)
;;  :config (load-theme 'kaolin-aurora))

(use-package exec-path-from-shell
  :init
  (setq exec-path-from-shell-shell-name (executable-find "fish"))
  :config
  (exec-path-from-shell-initialize))

(use-package modus-themes)

(use-package ef-themes)

(use-package doric-themes)
  ;; :config (load-theme 'doric-valley))

(use-package tao-theme)
  ;; :config (load-theme 'tao-yin))

(use-package almost-mono-themes)
  ;; :config (load-theme 'almost-mono-white))

(use-package plain-theme)
  ;; :config (load-theme 'plain))

(use-package nofrils-acme-theme)
  ;; :config (load-theme 'nofrils-acme))

(use-package base16-theme
  :config
  (load-theme 'base16-arroz-con-dulce))
  ;; (load-theme 'base16-charcoal-light))
  ;; (load-theme 'base16-charcoal-dark))
;; (load-theme 'base16-ascendancy))

(use-package doom-themes
  :custom
  (doom-themes-enable-bold t)
  :config
  ;; (load-theme 'doom-ayu-mirage)
  ;; ayu-mirage paints ivy's selected candidate with the default bg, hiding it
  ;; (custom-theme-set-faces
    ;; 'doom-ayu-mirage
    ;;`(ivy-current-match ((t (:background ,(doom-color 'region) :extend t))))
  (doom-themes-org-config))

(use-package sql-indent
  :hook ((sql-mode . sqlind-minor-mode)))

;; envrc must be the last global mode enabled, so its buffer-local env wins
;; over every other mode's
(use-package envrc
  :hook (after-init . envrc-global-mode))

;;; packages.el ends here
