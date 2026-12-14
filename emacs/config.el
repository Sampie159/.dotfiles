;;; config --- -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setq c-default-style "linux"
      c-basic-offset 4
      lua-indent-level 4
      sql-indent-offset 4
      backup-directory-alist '(("." . "~/.trash")))

;; treesit ignores `font-lock-maximum-decoration'; 4 is its max and the only
;; level that fontifies function calls, variables, operators and delimiters
;; setopt, not setq -- this var's :set handler is what re-fontifies live buffers
(setopt treesit-font-lock-level 4)
(setq c-ts-mode-indent-style 'linux
      c-ts-mode-indent-offset 4
      go-ts-mode-indent-offset 4
      cmake-ts-mode-indent-offset 4)

(with-eval-after-load 'cc-mode
  (add-hook 'c++-mode-hook
            (lambda ()
              (c-set-offset 'innamespace 0)))
  ;; cc-mode binds TAB to its own `c-indent-line-or-region', which only knows
  ;; `c-tab-always-indent' and so ignores `tab-always-indent' = complete. Put the
  ;; standard command back so TAB completes here like it does in every other mode
  ;; (covers c/c++/objc/java and slang-mode, which derives from c-mode).
  (define-key c-mode-base-map (kbd "TAB") #'indent-for-tab-command))

(add-hook 'c-mode-common-hook
          (lambda ()
            (local-set-key (kbd "C-c o") 'ff-find-other-file)))

;; (set-frame-font "JetBrainsMono Nerd Font 11" nil t)
;; (set-frame-font "InconsolataGo Nerd Font 13" nil t)
(set-face-attribute 'default nil
                    :family "Monaspace Krypton Var"
                    :height 110
                    :weight 'bold)

(add-to-list 'default-frame-alist '(alpha-background . 90))

(add-to-list 'custom-theme-load-path (expand-file-name "themes" user-emacs-directory))

(setq-default indent-tabs-mode nil
              tab-width 4
              cursor-type 'hollow)

(setq display-buffer-alist
      '(("\\*compilation\\*"
         (display-buffer-reuse-window
          display-buffer-below-selected)
         (window-height . 15)
         (dedicated . t)
         (body-function . (lambda (window) (select-window window))))))

(defun header-guard ()
  "Add header guard to new C/C++ header files."
  (when (and (buffer-file-name)
             (string-match "\\.\\(h\\|hh\\|hpp\\)\\'" (buffer-file-name))
             (zerop (buffer-size)))
    (let* ((filename (file-name-nondirectory (buffer-file-name)))
           (extension (concat "_" (upcase (file-name-extension filename)) "_"))
           (guard (concat "_" (upcase (file-name-sans-extension filename)) extension)))
      (insert "#if !defined(" guard ")\n\n\n\n#define " guard "\n")
      (insert "#endif /* " guard " */\n")
      (goto-char (point-min))
      (forward-line 2))))

(add-hook 'c-mode-common-hook
          (lambda ()
            (header-guard)))

(defun elisp-headandfoot ()
  "Insert the headers and footers and inbetweeners required by elisp."
  (interactive)
  (when (and (buffer-file-name)
             (string-match "\\.el\\'" (buffer-file-name))
             (zerop (buffer-size)))
    (let ((filename (file-name-nondirectory (buffer-file-name))))
      (insert (concat ";;; " filename " --- \n"))
      (insert ";;; Commentary:\n")
      (insert ";;; Code:\n")
      (insert (concat ";;; " filename " ends here"))
      (forward-line -2)
      (end-of-line))))

(add-hook 'emacs-lisp-mode-hook 'elisp-headandfoot)
(add-hook 'prog-mode-hook (lambda () (setq truncate-lines t)))

;; Nix indenting that follows nixfmt. Line based, so it also works on half-typed
;; code where tree-sitter only sees ERROR nodes.
;; ponytail: no /* */ comments and no nested quotes inside "${...}", add when a real file needs them
(defconst nix-indent--openers '("{" "[" "(" "<<" "let"))
(defconst nix-indent--closers '("}" "]" ")" ">>" "in"))

(defun nix-indent--scan ()
  "Return a vector of (CODE IN-STRING OPEN-LINE INDENT BLANK) for lines up to point.
CODE has strings as S, no comments, and '' strings as << and >>."
  (let ((last (line-number-at-pos)) (in-str nil) (open nil) (n 0) out)
    (save-excursion
      (goto-char (point-min))
      (while (< n last)
        (let* ((line (buffer-substring-no-properties (point) (line-end-position)))
               (len (length line)) (i 0) (code nil)
               (entry (list in-str open (current-indentation) (string-blank-p line))))
          (catch 'eol
            (while (< i len)
              (let ((c (aref line i)))
                (cond
                 (in-str
                  (let ((s (string-search "''" line i)))
                    (unless s (throw 'eol nil))
                    (let ((esc (and (< (+ s 2) len) (aref line (+ s 2)))))
                      (cond ((memq esc '(?' ?$)) (setq i (+ s 3)))
                            ((eq esc ?\\) (setq i (+ s 4)))
                            (t (push ">>" code) (setq in-str nil open nil i (+ s 2)))))))
                 ((and (eq c ?') (< (1+ i) len) (eq (aref line (1+ i)) ?'))
                  (push "<<" code)
                  (setq in-str t open n i (+ i 2)))
                 ((eq c ?\")
                  (let ((j (1+ i)))
                    (while (and (< j len) (not (eq (aref line j) ?\")))
                      (setq j (+ j (if (eq (aref line j) ?\\) 2 1))))
                    (push "S" code)
                    (setq i (1+ j))))
                 ((eq c ?#) (throw 'eol nil))
                 (t (push (string c) code) (setq i (1+ i)))))))
          (push (cons (string-trim (apply #'concat (nreverse code))) entry) out)
          (setq n (1+ n))
          (forward-line 1))))
    (vconcat (nreverse out))))

(defun nix-indent--brackets (code)
  "Brackets in CODE as a list, `let'/`in' included, in order."
  (let ((case-fold-search nil) (i 0) out)
    (while (< i (length code))
      (let ((rest (substring code i)))
        (cond ((string-match "\\`\\(<<\\|>>\\)" rest)
               (push (match-string 1 rest) out)
               (setq i (+ i 2)))
              ((string-match "\\`[[:alpha:]_][[:alnum:]_'-]*" rest)
               (when (member (match-string 0 rest) '("let" "in"))
                 (push (match-string 0 rest) out))
               (setq i (+ i (match-end 0))))
              (t (let ((c (substring rest 0 1)))
                   (when (or (member c nix-indent--openers) (member c nix-indent--closers))
                     (push c out)))
                 (setq i (1+ i))))))
    (nreverse out)))

(defun nix-indent--kw (words code)
  "Non-nil if CODE starts with one of WORDS as a whole word."
  (let ((case-fold-search nil))
    (string-match-p (concat "\\`" (regexp-opt words) "\\([^[:alnum:]_]\\|\\'\\)") code)))

(defun nix-indent--starts-closer (code)
  (or (string-match-p "\\`\\([]})]\\|>>\\)" code) (nix-indent--kw '("in") code)))

(defun nix-indent--binding-p (code)
  (or (string-match-p "\\`[[:alnum:]_.${}'-]+[ \t]*=\\([^=]\\|\\'\\)" code)
      (nix-indent--kw '("inherit") code)))

(defun nix-indent--stmt-end-p (code)
  "Non-nil if CODE ends a statement, which `with x;' and `assert x;' do not."
  (and (string-suffix-p ";" code) (not (nix-indent--kw '("with" "assert") code))))

(defun nix-indent--prev (info n)
  "Index of the last line before N with code."
  (let ((p (1- n)))
    (while (and (>= p 0) (string-empty-p (car (aref info p))))
      (setq p (1- p)))
    (and (>= p 0) p)))

(defun nix-indent--stmt (info p sw)
  "Indent of the statement that ends with the `;' on line P."
  (let ((depth 0) (q p) result)
    (while (and (not result) (>= q 0))
      (let ((code (car (aref info q))))
        (if (and (/= q p) (= depth 0) (nix-indent--stmt-end-p code))
            (let ((n (1+ q)))
              (while (string-empty-p (car (aref info n))) (setq n (1+ n)))
              (setq result (nth 3 (aref info n))))
          (let ((b (reverse (nix-indent--brackets code))))
            (while (and b (not result))
              (setq depth (+ depth (if (member (pop b) nix-indent--closers) 1 -1)))
              (when (< depth 0) (setq result (+ (nth 3 (aref info q)) sw)))))
          (when (and (not result) (= depth 0) (nix-indent--binding-p code))
            (setq result (nth 3 (aref info q))))))
      (setq q (1- q)))
    (or result 0)))

(defun nix-indent--column ()
  "Column for the current line, or nil to leave it alone."
  (let* ((sw nix-ts-mode-indent-offset)
         (info (nix-indent--scan))
         (n (1- (length info)))
         (cur (aref info n)))
    (if (nth 1 cur)
        (let ((open (nth 2 cur))
              (text (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (cond ((and (string-match-p "\\`[ \t]*''\\([^'$\\]\\|\\'\\)" text))
                 (nth 3 (aref info open)))
                ((let ((p (1- n))) (while (nth 4 (aref info p)) (setq p (1- p))) (= p open))
                 (+ (nth 3 (aref info open)) sw))))
      (let ((p (nix-indent--prev info n)))
        (if (not p) 0
          (let* ((pc (car (aref info p))) (pi (nth 3 (aref info p))) (rest pc) (net 0) base)
            ;; leading closers of p already dedented p itself
            (while (nix-indent--starts-closer rest)
              (setq rest (string-trim (replace-regexp-in-string "\\`\\(in\\|>>\\|[]})]\\)" "" rest))))
            (dolist (b (nix-indent--brackets rest))
              (setq net (+ net (if (member b nix-indent--openers) 1 -1))))
            (setq base
                  (cond ((nix-indent--stmt-end-p pc) (nix-indent--stmt info p sw))
                        ((or (> net 0) (string-match-p "\\(=\\|\\_<then\\|\\_<else\\)\\'" pc)
                             (equal pc "if"))
                         (+ pi sw))
                        ;; `x =\n  f\n    arg': arguments of a call that starts a binding value
                        ((let ((pp (nix-indent--prev info p)))
                           (and pp (string-suffix-p "=" (car (aref info pp)))
                                (string-match-p "[[:alnum:]_'.-]\\'" pc)
                                (not (nix-indent--starts-closer pc))))
                         (+ pi sw))
                        (t pi)))
            (let ((cc (car cur)))
              (when (or (nix-indent--starts-closer cc) (nix-indent--kw '("then" "else") cc))
                (setq base (- base sw))))
            (max base 0)))))))

(defun nix-indent-line ()
  "Indent the current line like nixfmt."
  (let ((col (nix-indent--column)))
    (if (not col) 'noindent
      (if (<= (current-column) (current-indentation))
          (indent-line-to col)
        (save-excursion (indent-line-to col))))))

(add-hook 'nix-ts-mode-hook
          (lambda ()
            (setq-local indent-line-function #'nix-indent-line
                        indent-region-function nil
                        electric-indent-chars (append "}])" electric-indent-chars))))

(defvar lsp-target--projects (make-hash-table :test #'equal))
(defvar lsp-target--directories nil)

(defun lsp-target--clangd-command (original)
  "Apply the selected target to ORIGINAL's clangd command for this project."
  (let ((command (funcall original))
        (settings (gethash (file-truename (file-name-as-directory default-directory))
                           lsp-target--projects)))
    (if settings
        (append (list "env" (concat "XDG_CONFIG_HOME=" (car settings)))
                command (list (concat "--query-driver=" (cdr settings))))
      command)))

(defun lsp-target (&optional target)
  "Toggle the current clangd workspace between Linux and Windows.
With a prefix argument, prompt for TARGET.  Project compile flags and
unsaved buffers are preserved.  The selection lasts for this Emacs session."
  (interactive
   (list (when current-prefix-arg
           (intern (completing-read "Clangd target: " '("linux" "windows") nil t)))))
  (require 'lsp-mode)
  (let ((workspace (seq-find
                     (lambda (workspace)
                       (eq (lsp--client-server-id (lsp--workspace-client workspace)) 'clangd))
                     (lsp-workspaces))))
    (unless (and workspace (eq (lsp--workspace-status workspace) 'initialized))
      (user-error "Wait for clangd to attach to a C/C++ buffer"))
    (when (file-remote-p (lsp--workspace-root workspace))
      (user-error "Target switching requires a local clangd workspace"))
    (let* ((root (file-truename (file-name-as-directory (lsp--workspace-root workspace))))
           (current (if (gethash root lsp-target--projects) 'windows 'linux))
           (target (or target (if (eq current 'linux) 'windows 'linux))))
      (unless (memq target '(linux windows))
        (user-error "Target must be linux or windows"))
      (unless (eq target current)
        (if (eq target 'windows)
            (let ((compiler (executable-find "x86_64-w64-mingw32-gcc")))
              (unless compiler
                (user-error "Windows target needs x86_64-w64-mingw32-gcc on PATH"))
              (let* ((directory (make-temp-file "emacs-clangd-windows-" t))
                     (user-config (expand-file-name "clangd/config.yaml"
                                                    (or (getenv "XDG_CONFIG_HOME") "~/.config"))))
                (push directory lsp-target--directories)
                (make-directory (expand-file-name "clangd" directory))
                ;; Override only the parser target, retaining project and user flags.
                (with-temp-file (expand-file-name "clangd/config.yaml" directory)
                  (when (file-readable-p user-config)
                    (insert-file-contents user-config)
                    (goto-char (point-max)))
                  (insert "\n---\n"
                          (json-serialize
                           `((CompileFlags .
                              ((Compiler . ,compiler)
                               (Remove . ["--target=*" "-target" "--sysroot=*"
                                          "-isysroot" "--gcc-toolchain=*"])))))
                          "\n"))
                (puthash root (cons directory compiler) lsp-target--projects)))
          (remhash root lsp-target--projects))
        (lsp-workspace-restart workspace))
      (message "clangd target: %s (current workspace)" target))))

(defun lsp-target--cleanup ()
  "Remove private clangd configs when Emacs exits."
  (dolist (directory lsp-target--directories)
    (when (file-directory-p directory)
      (delete-directory directory t))))

(add-hook 'kill-emacs-hook #'lsp-target--cleanup)
(with-eval-after-load 'lsp-clangd
  (advice-add 'lsp-clients--clangd-command :around #'lsp-target--clangd-command))
(with-eval-after-load 'lsp-mode
  (define-key lsp-mode-map (kbd "C-c l t") #'lsp-target))

;;; config.el ends here
