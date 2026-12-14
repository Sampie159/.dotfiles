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
   "l s" '(lsp-ivy-workspace-symbol :wk "Search workspace symbols")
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

(use-package glsl-mode)

;; Do NOT load the bundled slang-lsp.el -- it wires slangd to eglot, not lsp-mode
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

(use-package nix-ts-mode
  :mode "\\.nix\\'")

(use-package treesit-auto
  :custom
  ;; asks before compiling a grammar instead of silently pulling one at startup
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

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
                                   (list site-lisp) load-path))
                (grammars (cons (expand-file-name "lib" prefix) treesit-extra-load-path)))
           (unless (file-directory-p site-lisp)
             (error "Missing Emacs packages in %s" prefix))
           (let ((load-path libraries)
                 (treesit-extra-load-path grammars)
                 (auto-mode-alist auto-mode-alist))
             (unless (fboundp mode)
               (load name nil t))
             (funcall mode))
           (setq-local load-path libraries treesit-extra-load-path grammars))
       (error (message "EMACS_MODES .%s: %s" extension (error-message-string err)))))
    (_ (message "Invalid EMACS_MODES entry for .%s" extension))))

(defun devshell-emacs-start-lsp (entry extension)
  (pcase entry
    ('missing nil)
    ((and `(,language ,program . ,args)
          (guard (and (cl-every #'stringp (cl-list* language program args))
                      (not (string-empty-p language))
                      (not (string-empty-p program)))))
     (if-let* ((executable (executable-find program)))
         (let* ((command (cons executable args))
                (client (intern (format "devshell-%s-%s" language
                                        (secure-hash 'sha1 (prin1-to-string command))))))
           (require 'lsp-mode)
           (unless (gethash client lsp-clients)
             (lsp-register-client
              (make-lsp-client
               :new-connection (lsp-stdio-connection command)
               :activation-fn (lambda (_file _mode) (memq client lsp-enabled-clients))
               :server-id client)))
           (setq-local lsp-enabled-clients (list client)
                       lsp-language-id-configuration
                       (cons (cons major-mode language) lsp-language-id-configuration))
           (unless lsp--buffer-deferred
             (lsp-deferred)))
       (message "EMACS_LSP executable not found on PATH: %s" program)))
    (_ (message "Invalid EMACS_LSP entry for .%s" extension))))

(defun lsp-devshell-maybe-start ()
  "Set up the dev shell's editor support for an unrecognized file.
EMACS_MODES maps extensions to [major mode, Nix Emacs package bundle].
EMACS_LSP maps extensions to [language ID, executable, args...]."
  (when-let* (((eq major-mode 'fundamental-mode))
              (file buffer-file-name)
              ((not (file-remote-p file)))
              (extension (file-name-extension file)))
    (let ((mode (devshell-emacs-entry "EMACS_MODES" extension))
          (server (devshell-emacs-entry "EMACS_LSP" extension)))
      (devshell-emacs-use-mode mode extension)
      (devshell-emacs-start-lsp server extension))))

(use-package lsp-mode
  :init
  (setq lsp-keymap-prefix "C-c l")
  (add-hook 'find-file-hook #'lsp-devshell-maybe-start)
  :hook
  ;; Defer until envrc has installed the dev shell's buffer-local PATH.
  (((prog-mode text-mode conf-mode) . (lambda () (when buffer-file-name (lsp-deferred))))
   (lsp-mode . lsp-enable-which-key-integration))
  :config
  (define-key lsp-mode-map (kbd "C-c l f") #'lsp-format-buffer)
  (setq lsp-enable-on-type-formatting nil
        ;; buffers with no server on PATH stay quiet: no download prompt, no warning
        lsp-enable-suggest-server-download nil
        lsp-warn-no-matched-clients nil
        lsp-enable-snippet nil
        lsp-inlay-hint-enable nil
        lsp-diagnostics-provider :none
        ;; corfu is the in-buffer completion UI here, not company
        lsp-completion-provider :none
        ;; server-driven highlighting layered on top of font-lock
        lsp-semantic-tokens-enable t)
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection "ols")
                    :major-modes '(odin-mode)
                    :server-id 'ols
                    :multi-root t))
  (add-to-list 'lsp-language-id-configuration '(odin-mode . "odin"))
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection "glsl_analyzer")
                    :major-modes '(glsl-mode)
                    :server-id 'glsl-analyzer
                    :multi-root t))
  (add-to-list 'lsp-language-id-configuration '(glsl-mode . "glsl"))
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection "zls")
                    :major-modes '(zig-mode)
                    :server-id 'zls
                    :multi-root t))
  (add-to-list 'lsp-language-id-configuration '(zig-mode . "zig"))
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection "slangd")
                    :major-modes '(slang-mode)
                    :server-id 'slangd
                    :multi-root t))
  (add-to-list 'lsp-language-id-configuration '(slang-mode . "slang"))
  :commands (lsp lsp-deferred))

(use-package lsp-nix
  :defer t
  :custom
  (lsp-nix-nixd-formatting-command ["nixfmt"])
  (lsp-nix-nixd-nixpkgs-expr
   "import (builtins.getFlake \"/home/sampie/.dotfiles\").inputs.nixpkgs { }")
  (lsp-nix-nixd-nixos-options-expr
   "(builtins.getFlake \"/home/sampie/.dotfiles\").nixosConfigurations.nixos.options")
  (lsp-nix-nixd-home-manager-options-expr
   (concat "(builtins.getFlake \"/home/sampie/.dotfiles\").nixosConfigurations.nixos"
           ".options.home-manager.users.type.getSubOptions []")))

(use-package lsp-ivy
  :commands lsp-ivy-workspace-symbol)

(use-package counsel
  :config (counsel-mode))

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
  (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map))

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
  :config)
  ;; (load-theme 'base16-charcoal-light))
  ;; (load-theme 'base16-charcoal-dark))
;; (load-theme 'base16-ascendancy))

(use-package doom-themes
  :custom
  (doom-themes-enable-bold t)
  :config
  (load-theme 'doom-ayu-mirage)
  ;; ayu-mirage paints ivy's selected candidate with the default bg, hiding it
  (custom-theme-set-faces
   'doom-ayu-mirage
   `(ivy-current-match ((t (:background ,(doom-color 'region) :extend t)))))
  (doom-themes-org-config))

(use-package sql-indent
  :hook ((sql-mode . sqlind-minor-mode)))

;; envrc must be the last global mode enabled, so its buffer-local env wins
;; over every other mode's -- lsp-mode included, which spawns servers from PATH
(use-package envrc
  :hook (after-init . envrc-global-mode))

;;; packages.el ends here
