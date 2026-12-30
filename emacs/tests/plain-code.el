;;; plain-code.el --- Check that a symbol has one color everywhere -*- lexical-binding: t; -*-
;; emacs --batch --eval '(package-initialize)' -l emacs/init.el \
;;   -l emacs/tests/plain-code.el -f ert-run-tests-batch-and-exit

(require 'ert)

(defun plain-code-test--faces (mode code)
  "Alist of (WORD . FACES) for CODE in MODE."
  (with-temp-buffer
    (insert code)
    (funcall mode)
    (font-lock-mode 1)
    (font-lock-ensure)
    (goto-char (point-min))
    (let (words)
      (while (re-search-forward "\\_<[[:alpha:]_][[:alnum:]_]*\\_>" nil t)
        (cl-pushnew (get-text-property (match-beginning 0) 'face)
                    (alist-get (match-string-no-properties 0) words nil nil #'equal)))
      words)))

(ert-deftest plain-code-one-face-per-symbol ()
  (pcase-dolist
      (`(,mode ,code ,keyword ,literal)
       '((c-mode "#if A\n  #if B\n  #endif\n#endif\ntypedef int T;\nT f(T a) { if (a) goto out; out: return f(a) == NULL; }\nvoid *p = NULL;\n"
                 "if" "NULL")
         (c++-mode "class Pool { Pool(); };\nPool::Pool() { std::string s; string t = s; return nullptr; }\n"
                   "class" "nullptr")
         (go-mode "package main\ntype T struct { name int }\nfunc f(name int) *T { a := true; b := T{name: name}; if a == true { return nil }; return &b }\n"
                  "func" "true")
         (rust-mode "use std::fs;\n#[derive(Debug)]\nstruct A;\nconst MAX: i32 = 3;\nfn f(fs: Debug) -> A { let x = MAX; None }\n"
                    "struct" "None")))
    (let ((words (plain-code-test--faces mode code)))
      (dolist (word words)
        (ert-info ((format "%s: %S" mode word))
          (should (= (length (cdr word)) 1))))
      (should (equal (cdr (assoc keyword words)) '(font-lock-keyword-face)))
      (should (equal (cdr (assoc literal words)) '(font-lock-constant-face))))))

(ert-deftest plain-code-odin-keywords-survive-edits ()
  (with-temp-buffer
    (insert "package main\n\nimport \"core:fmt\"\n\ninit :: #force_inline proc() {}\n")
    (odin-mode)
    (font-lock-mode 1)
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "import")
    (save-excursion
      (font-lock-fontify-region (line-beginning-position) (line-end-position)))
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-keyword-face))
    (search-forward "#force_inline")
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-keyword-face))))

(ert-deftest plain-code-c-names-stay-plain-after-edits ()
  (pcase-dolist
      (`(,mode ,code)
       '((c-mode "typedef struct arena {\n    u8* cur;\n} Arena;\n\nstatic Arena arena_begin(Arena* a) {\n    return (Arena) {\n        .cur = a->cur,\n    };\n}\n\nstatic void arena_end(Arena a) {\n    a.cur = 0;\n}\n")
         (c++-mode "class Pool {\npublic:\n    Pool(int size);\n};\nPool::Pool(int size) {\n}\nstatic Item make_item(Pool &p) {\n}\n")
         (glsl-mode "struct Light { vec3 color; };\nfloat scale(float v) { return v; }\nvoid main() { float k = scale(1.0); }\n")))
    (with-temp-buffer
      (insert code)
      (funcall mode)
      (font-lock-mode 1)
      (font-lock-ensure)
      (let ((lines (number-sequence 0 (count-lines (point-min) (point-max)))))
        (dolist (line (append lines (reverse lines)))
          (goto-char (point-min))
          (forward-line line)
          (font-lock-fontify-region (line-beginning-position) (line-end-position))
          (goto-char (point-min))
          (while (re-search-forward "\\_<[[:alpha:]_][[:alnum:]_]*\\_>" nil t)
            (ert-info ((format "%s: %s after line %d" mode (match-string 0) line))
              (should (memq (get-text-property (match-beginning 0) 'face)
                            '(nil font-lock-keyword-face))))))))))
;;; plain-code.el ends here
