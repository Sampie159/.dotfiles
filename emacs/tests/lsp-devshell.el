;;; lsp-devshell.el --- Test editor support for unrecognized files -*- lexical-binding: t; -*-
;; emacs --batch --eval '(package-initialize)' -l emacs/init.el \
;;   -l emacs/tests/lsp-devshell.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'lsp-mode)

(ert-deftest lsp-devshell-matches-unknown-files-by-extension ()
  (let ((lsp-clients (make-hash-table :test 'eq))
        (process-environment (copy-sequence process-environment))
        deferred)
    (setenv "EMACS_LSP" "{\"sample\":[\"sample-language\",\"emacs\",\"--stdio\"]}")
    (cl-letf (((symbol-function 'lsp-deferred) (lambda () (setq deferred t))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/example.sample")
        (run-hooks 'find-file-hook)
        (should deferred)
        (should (eq major-mode 'fundamental-mode))
        (should (equal (lsp-buffer-language) "sample-language"))
        (should (lsp--supports-buffer? (gethash (car lsp-enabled-clients) lsp-clients))))
      (setq deferred nil)
      (with-temp-buffer
        (text-mode)
        (setq buffer-file-name "/tmp/example.sample")
        (run-hooks 'find-file-hook)
        (should-not deferred))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/example.unknown")
        (run-hooks 'find-file-hook)
        (should-not deferred)))))

(ert-deftest lsp-devshell-loads-project-mode-before-lsp ()
  (let* ((prefix (make-temp-file "emacs-devshell-mode-" t))
         (library (expand-file-name "share/emacs/site-lisp/elpa/sample-mode-1" prefix))
         (process-environment (copy-sequence process-environment))
         (lsp-clients (make-hash-table :test 'eq))
         (starts 0))
    (unwind-protect
        (progn
          (make-directory library t)
          (with-temp-file (expand-file-name "sample-mode.el" library)
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(define-derived-mode sample-mode prog-mode \"Sample\")\n"
                    "(add-to-list 'auto-mode-alist '(\"samplefile\\\\'\" . sample-mode))\n"))
          (setenv "EMACS_MODES" (json-serialize `(:sample ["sample-mode" ,prefix])))
          (setenv "EMACS_LSP" "{\"sample\":[\"sample-language\",\"emacs\",\"--stdio\"]}")
          (cl-letf (((symbol-function 'lsp-deferred)
                     (lambda ()
                       (cl-incf starts)
                       (setq-local lsp--buffer-deferred t))))
            (with-temp-buffer
              (setq buffer-file-name "/tmp/example.sample")
              (run-hooks 'find-file-hook)
              (should (eq major-mode 'sample-mode))
              (should (member (expand-file-name "lib" prefix) treesit-extra-load-path))
              (should (equal (lsp-buffer-language) "sample-language"))
              (should (lsp--supports-buffer? (gethash (car lsp-enabled-clients) lsp-clients)))
              (should (= starts 1))))
          (should-not (rassq 'sample-mode auto-mode-alist)))
      (delete-directory prefix t))))
