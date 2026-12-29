;;; devshell-mode.el --- Test dev shell major modes for unrecognized files -*- lexical-binding: t; -*-
;; emacs --batch --eval '(package-initialize)' -l emacs/init.el \
;;   -l emacs/tests/devshell-mode.el -f ert-run-tests-batch-and-exit

(require 'ert)

(ert-deftest devshell-loads-project-mode ()
  (let* ((prefix (make-temp-file "emacs-devshell-mode-" t))
         (library (expand-file-name "share/emacs/site-lisp/elpa/sample-mode-1" prefix))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (make-directory library t)
          (with-temp-file (expand-file-name "sample-mode.el" library)
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(define-derived-mode sample-mode prog-mode \"Sample\")\n"
                    "(add-to-list 'auto-mode-alist '(\"samplefile\\\\'\" . sample-mode))\n"))
          (setenv "EMACS_MODES" (json-serialize `(:sample ["sample-mode" ,prefix])))
          (with-temp-buffer
            (setq buffer-file-name "/tmp/example.sample")
            (run-hooks 'find-file-hook)
            (should (eq major-mode 'sample-mode))
            (should (member (directory-file-name library) (mapcar #'directory-file-name load-path))))
          (with-temp-buffer
            (setq buffer-file-name "/tmp/example.unknown")
            (run-hooks 'find-file-hook)
            (should (eq major-mode 'fundamental-mode)))
          (should-not (rassq 'sample-mode auto-mode-alist)))
      (delete-directory prefix t))))
