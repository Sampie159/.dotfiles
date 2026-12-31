;;; config --- -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setq c-default-style "linux"
      c-basic-offset 4
      lua-indent-level 4
      sql-indent-offset 4
      backup-directory-alist '(("." . "~/.trash")))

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
                    :family "JetBrainsMono Nerd Font"
                    :height 105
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

;; Modes color a name by context, so one symbol can get several colors.
;; Color only what is recognizable everywhere, and leave names plain.
(defconst plain-code-kept-faces "keyword\\|number\\|string\\|comment\\|doc\\|warning")
(defconst plain-code-literals
  (regexp-opt '("true" "false" "True" "False" "nil" "null" "NULL" "nullptr" "None"
                "undefined" "NaN" "iota")
              'symbols))

(defun plain-code-fontify (limit)
  "Strip faces up to LIMIT, except keywords, literals, numbers, strings and comments."
  (let ((pos (point)) (case-fold-search nil))
    (save-excursion
      (while (< pos limit)
        (let ((face (get-text-property pos 'face))
              (next (next-single-property-change pos 'face nil limit)))
          (when (and face (not (string-match-p plain-code-kept-faces (format "%s" face))))
            (put-text-property pos next 'face nil)
            ;; `#if' looks like `if'
            (goto-char pos)
            (when (and (eq face 'font-lock-preprocessor-face) (looking-at "[ \t]*#[ \t]*[a-z_]+"))
              (put-text-property pos (min limit (match-end 0)) 'face 'font-lock-keyword-face)))
          (setq pos next))))
    (save-excursion
      (while (re-search-forward plain-code-literals limit t)
        (unless (get-text-property (match-beginning 0) 'face)
          (put-text-property (match-beginning 0) (match-end 0) 'face 'font-lock-constant-face)))))
  nil)

(add-hook 'prog-mode-hook
          (lambda () (font-lock-add-keywords nil '((plain-code-fontify)) 'append)))

;; odin-mode's keyword regexp needs a character before the keyword, so column 0
;; ones lose their color when only their line is refontified
(add-hook 'odin-mode-hook
          (lambda ()
            (font-lock-add-keywords
             nil `((,(concat "^" (regexp-opt odin-keywords 'symbols)) . font-lock-keyword-face)))))

;; Nix indenting that follows nixfmt. Line based, so it also works on half-typed code.
;; ponytail: no /* */ comments and no nested quotes inside "${...}", add when a real file needs them
(defconst nixfmt-indent--openers '("{" "[" "(" "<<" "let"))
(defconst nixfmt-indent--closers '("}" "]" ")" ">>" "in"))

(defun nixfmt-indent--scan ()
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

(defun nixfmt-indent--brackets (code)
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
                   (when (or (member c nixfmt-indent--openers) (member c nixfmt-indent--closers))
                     (push c out)))
                 (setq i (1+ i))))))
    (nreverse out)))

(defun nixfmt-indent--kw (words code)
  "Non-nil if CODE starts with one of WORDS as a whole word."
  (let ((case-fold-search nil))
    (string-match-p (concat "\\`" (regexp-opt words) "\\([^[:alnum:]_]\\|\\'\\)") code)))

(defun nixfmt-indent--starts-closer (code)
  (or (string-match-p "\\`\\([]})]\\|>>\\)" code) (nixfmt-indent--kw '("in") code)))

(defun nixfmt-indent--binding-p (code)
  (or (string-match-p "\\`[[:alnum:]_.${}'-]+[ \t]*=\\([^=]\\|\\'\\)" code)
      (nixfmt-indent--kw '("inherit") code)))

(defun nixfmt-indent--stmt-end-p (code)
  "Non-nil if CODE ends a statement, which `with x;' and `assert x;' do not."
  (and (string-suffix-p ";" code) (not (nixfmt-indent--kw '("with" "assert") code))))

(defun nixfmt-indent--prev (info n)
  "Index of the last line before N with code."
  (let ((p (1- n)))
    (while (and (>= p 0) (string-empty-p (car (aref info p))))
      (setq p (1- p)))
    (and (>= p 0) p)))

(defun nixfmt-indent--stmt (info p sw)
  "Indent of the statement that ends with the `;' on line P."
  (let ((depth 0) (q p) result)
    (while (and (not result) (>= q 0))
      (let ((code (car (aref info q))))
        (if (and (/= q p) (= depth 0) (nixfmt-indent--stmt-end-p code))
            (let ((n (1+ q)))
              (while (string-empty-p (car (aref info n))) (setq n (1+ n)))
              (setq result (nth 3 (aref info n))))
          (let ((b (reverse (nixfmt-indent--brackets code))))
            (while (and b (not result))
              (setq depth (+ depth (if (member (pop b) nixfmt-indent--closers) 1 -1)))
              (when (< depth 0) (setq result (+ (nth 3 (aref info q)) sw)))))
          (when (and (not result) (= depth 0) (nixfmt-indent--binding-p code))
            (setq result (nth 3 (aref info q))))))
      (setq q (1- q)))
    (or result 0)))

(defun nixfmt-indent--column ()
  "Column for the current line, or nil to leave it alone."
  (let* ((sw 2)
         (info (nixfmt-indent--scan))
         (n (1- (length info)))
         (cur (aref info n)))
    (if (nth 1 cur)
        (let ((open (nth 2 cur))
              (text (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (cond ((and (string-match-p "\\`[ \t]*''\\([^'$\\]\\|\\'\\)" text))
                 (nth 3 (aref info open)))
                ((let ((p (1- n))) (while (nth 4 (aref info p)) (setq p (1- p))) (= p open))
                 (+ (nth 3 (aref info open)) sw))))
      (let ((p (nixfmt-indent--prev info n)))
        (if (not p) 0
          (let* ((pc (car (aref info p))) (pi (nth 3 (aref info p))) (rest pc) (net 0) base)
            ;; leading closers of p already dedented p itself
            (while (nixfmt-indent--starts-closer rest)
              (setq rest (string-trim (replace-regexp-in-string "\\`\\(in\\|>>\\|[]})]\\)" "" rest))))
            (dolist (b (nixfmt-indent--brackets rest))
              (setq net (+ net (if (member b nixfmt-indent--openers) 1 -1))))
            (setq base
                  (cond ((nixfmt-indent--stmt-end-p pc) (nixfmt-indent--stmt info p sw))
                        ((or (> net 0) (string-match-p "\\(=\\|\\_<then\\|\\_<else\\)\\'" pc)
                             (equal pc "if"))
                         (+ pi sw))
                        ;; `x =\n  f\n    arg': arguments of a call that starts a binding value
                        ((let ((pp (nixfmt-indent--prev info p)))
                           (and pp (string-suffix-p "=" (car (aref info pp)))
                                (string-match-p "[[:alnum:]_'.-]\\'" pc)
                                (not (nixfmt-indent--starts-closer pc))))
                         (+ pi sw))
                        (t pi)))
            (let ((cc (car cur)))
              (when (or (nixfmt-indent--starts-closer cc) (nixfmt-indent--kw '("then" "else") cc))
                (setq base (- base sw))))
            (max base 0)))))))

(defun nixfmt-indent-line ()
  "Indent the current line like nixfmt."
  (let ((col (nixfmt-indent--column)))
    (if (not col) 'noindent
      (if (<= (current-column) (current-indentation))
          (indent-line-to col)
        (save-excursion (indent-line-to col))))))

(add-hook 'nix-mode-hook
          (lambda ()
            (setq-local indent-line-function #'nixfmt-indent-line
                        indent-region-function nil)))

;;; config.el ends here
