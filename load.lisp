(in-package :cl-user)

(setf (logical-pathname-translations "tests")
      `(("**;*.*" ,(merge-pathnames "**/*.*" *load-truename*))))

(defun load-tests (&key (ansi t) (ccl t) (stress t))
  (handler-bind ((warning
		  (lambda (c)
		    (if (typep c 'ccl::shadowed-typecase-clause)
		      (muffle-warning c)))))
    (cwd "tests:ansi-tests;")
    ;; This loads the infrastructure
    (load "gclload1.lsp")
    (when ansi
      (load "gclload2.lsp"))
    (load "tests:ansi-tests;beyond-ansi;package-local-nicknames.lisp")
    (when ccl
      (load "ccl.lsp")
      (load "tests:ccl-tests;tests.lisp")
      (load "tests:ccl-tests;compiler.lisp"))
    (when stress
      (load "tests:ccl-tests;stress.lisp"))))

(defun run-tests (&key verbose (compile t) exit (ansi t) (ccl t) (stress t))
  (load-tests :ansi ansi :ccl ccl :stress stress)
  (ccl:cwd "tests:ansi-tests;")
  (ccl:run-program "make" '("clean"))
  (let ((do-tests (find-symbol "DO-TESTS" "RT"))
	(failed (find-symbol "*FAILED-TESTS*" "RT")))
    (time (funcall do-tests :compile compile :verbose verbose :catch-errors t))
    (let ((failed-tests (symbol-value failed)))
      (when exit
	(ccl:quit (if failed-tests 1 0)))
      failed-tests)))
