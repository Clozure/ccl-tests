;;;-*-Mode: LISP; Package: CL-TEST -*-
;;;
;;;   Copyright (C) 2008 Clozure Associates

(in-package :cl-test)

(defvar *test-source-file-counter* 0)

(defun test-source-file (format-string &rest format-args)
  (let ((file (format nil "temp~s.dat" (incf *test-source-file-counter*))))
    (with-open-file (s file :direction :output :if-exists :supersede)
      (apply #'format s format-string format-args)
      (terpri s)
      (truename s))))

(defun test-compile (lambda-or-file &rest args &key hide-warnings (safety 1) &allow-other-keys)
  ;; Compile in a more-or-less standard environment
  (let ((*error-output* (if hide-warnings (make-broadcast-stream) *error-output*))
        (ccl::*nx-speed* 1)
        (ccl::*nx-space* 1)
        (ccl::*nx-safety* safety)
        (ccl::*nx-cspeed* 1)
        (ccl::*nx-debug* 1))
    (remf args :hide-warnings)
    (remf args :safety)
    (if (consp lambda-or-file)
      (apply #'compile nil lambda-or-file args)
      (apply #'compile-file lambda-or-file args))))

;;; CCL-specific regression tests, for CCL-specific behavior.

(deftest ccl.40199  ;; fixed in r9116 and r9121
    (when (equalp (let ((*print-pretty* t))
                    (format nil "~a" (make-array nil :initial-element 0)))
                  "#0A0")
      :good)
  :good)

(deftest ccl.40492 ;; fixed in r9134 and r9131
    (let (obj (slot (gensym)))
      (eval `(defclass ccl.40492 ()
               ((,slot :accessor ,slot :initform :good))))
      (setq obj (make-instance 'ccl.40492))
      (ccl::%snap-reader-method (symbol-function slot))
      (unwind-protect
           (let ((*trace-output* (make-broadcast-stream))) ;; don't care about trace output
             (ccl:trace-function slot)
             (funcall slot obj))
        (eval `(untrace ,slot))))
  :good)

(deftest ccl.40207  ;; fixed in r9163 and r9165
  (progn
    (fmakunbound 'cl-test::ccl.40207-fn)
    ;; Check that these compile-time errors don't abort compilation.
    (let* ((test (test-source-file "(defun cl-test::ccl.40207-fn ()
                                     (and (typep (lambda (x) (setq x)) 'function)
                                          (typep (lambda (x) (setf x)) 'function)
                                          (typep (lambda (((foo))) foo) 'function)
                                          :good))")))
      (test-compile test :hide-warnings t :break-on-program-errors nil :load t)
      (funcall 'cl-test::ccl.40207-fn)))
  :good)

(deftest ccl.40927  ;; fixed in r9183 and r9184
    (let ((s (make-string-output-stream))
          (line1 "Line1
")
          (line2 "Line2"))
      (count #\Newline (format nil "~a~&~a" line1 line2)))
  1)

;;; It's not clear if it's ever been different, but typechecking done
;;; by defstruct constructors depends on optimization settings in effect
;;; when the constructor was compiled.
;;; Do we inline constuctors ???

(locally
    (declare (optimize (safety 3)))
  (defstruct ccl.40055 (a 0 :type integer)))

(deftest ccl.40055 ;; fixed in r9237 and r9240
    (locally
        (declare (optimize (safety 3)))
      (and (signals-error (make-ccl.40055 :a nil) type-error)
           (signals-error (setf (ccl.40055-a (make-ccl.40055)) nil) type-error)))
  t)


(deftest ccl.bug#235
    (handler-case
        (test-compile `(lambda (x)
                         (make-array x :element-type ',(gensym))))
      (warning (c)
        (when (typep c 'ccl::compiler-warning)
          (ccl::compiler-warning-warning-type c))))
  :undefined-type)


(defclass ccl.bug#285 () ())

(defmethod initialize-instance ((c ccl.bug#285) &rest args)
  (declare (optimize (safety 3)))
  (apply #'call-next-method c args))

(deftest ccl.bug#285
    (typep (make-instance 'ccl.bug#285) 'ccl.bug#285)
  t)

(deftest ccl.bug#286
    (and (test-compile '(lambda ()
                         (typep nil '(or ccl.bug#286-unknown-type-1 null)))
                       :hide-warnings t)
         (test-compile '(lambda ()
                         (ccl:require-type nil '(or ccl.bug#286-unknown-type-2 null)))
                       :hide-warnings t)
         :no-crash)
  :no-crash)


(deftest ccl.bug#287
    (progn
      (defmethod ccl.bug#287 (x) x)
      (trace ccl.bug#287)
      (let ((*trace-output* (make-broadcast-stream))) ;; don't care about trace output
        (prog1
            (ccl.bug#287 :no-crash)
          (untrace))))
  :no-crash)


(deftest ccl.41226
    (let ((file (test-source-file "(defmacro ccl.41226 (x) (eq (caar x)))")))
      (handler-case
          (test-compile file :hide-warnings t :break-on-program-errors nil)
        ;; Might still signal due to macros being implicitly eval-when compile.
        ;; Ok so long as it's not the make-load-form error (which is not a program-error).
        (program-error () nil))
      :no-crash)
  :no-crash)

(deftest ccl.bug#288
    (let ((file (test-source-file "(prog1 (declare (ignore foo)))")))
      (test-compile file :hide-warnings t :break-on-program-errors nil)
      :no-crash)
  :no-crash)

(deftest ccl.bug#288-1 ;; follow-on bug, not really the same
    (let ((file (test-source-file "(defun cl-test::ccl.bug#288-1-fn ((x integer)) x)")))
      (test-compile file :hide-warnings t :break-on-program-errors nil :load t)
      (handler-case
	  (progn (ccl.bug#288-1-fn 17) :no-warnings)
	(program-error (c) (if (search "(X INTEGER)" (princ-to-string c)) :lambda-list-error c))))
  :lambda-list-error)

(deftest ccl.40055-1
    (let ((file (test-source-file "

 (defclass ccl.40055-1-class () ())
 (eval-when (eval compile load)
  (defstruct ccl.40055-1-struct (slot nil :type (or ccl.40055-1-class null))))
 (defun ccl.40055-1-fn ()
   (make-array 0 :element-type 'ccl.40055-1-struct))
 ")))
      (handler-case
          (progn (test-compile file) :no-warnings)
        (warning (c) (format nil "~a" c))))
  :no-warnings)

(deftest ccl.40055-2
    (let ((file (test-source-file "

 (defclass ccl.40055-2-class () ())
 (defstruct ccl.40055-2-struct (slot nil :type (or ccl.40055-2-class null)))
 (defun ccl.40055-2-class-arr ()
   (make-array 0 :element-type 'ccl.40055-2-class))
 (defun ccl.40055-2-struct-arr ()
   (make-array 0 :element-type 'ccl.40055-2-struct))
 (defun ccl.40055-2-struct-arr-2 ()
   (make-array 0 :element-type '(or (member 17 32) ccl.40055-2-struct)))
 (defun ccl.40055-2-fn (x) (setf (ccl.40055-2-struct-slot x) nil))
 ")))
      (handler-case
          (progn (test-compile file :break-on-program-errors nil) :no-warnings)
        (warning (c) c)))
  :no-warnings)


(deftest ccl.40055-3
    (let ((file (test-source-file "
 (defclass ccl.40055-3-class () ())
 (defun ccl.40055-3-cfn () (require-type nil '(or ccl.40055-3-class null)))
 (defstruct ccl.40055-3-struct)
 (defun ccl.40055-3-rfn () (require-type nil '(or ccl.40055-3-struct null)))")))
      (handler-case
          (progn (test-compile file :break-on-program-errors nil) :no-warnings)
        (warning (c) c)))
  :no-warnings)

(deftest ccl.bug#289
    (let ((file (test-source-file "
 (defclass ccl.bug#289-meta (standard-class) ())
 (defclass ccl.bug#289-class () () (:metaclass ccl.bug#289-meta))")))
      (test-compile file)
      :no-crash)
  :no-crash)

(deftest ccl.bug#295
    (let ((file (test-source-file "
  (defun outer-fun ()
     (defun inner-fun () nil)
     (inner-fun))")))
      (handler-case (progn (test-compile file :safety 3) :no-warnings)
        (warning (c) c)))
  :no-warnings)


(deftest ccl.41836  ;; fixed in r9391
    (let ((file (test-source-file "
  (defvar *a* 1)
  (defvar *b* (load-time-value *a*))")))
      (handler-case (progn (test-compile file :break-on-program-errors nil) :no-warnings)
        (warning (c) c)))
  :no-warnings)


(deftest ccl.42698  ;; fixed in r9589/r9590
    (locally (declare (optimize (safety 3)))
      (handler-case (schar "abc" -1) ;; used to crash hard
        (error () :error)))
  :error)

(deftest ccl.42232-1
    (let ((file (test-source-file "
  (defun ccl.42232-1 (foo)
    (declare (ignore foo))
    foo)")))
      (handler-case (progn (test-compile file) :no-warnings)
        (warning (c) :warning)))
  :warning)

(deftest ccl.42232-2
    (let ((file (test-source-file "
  (defun ccl.42232-2 ()
    (declare (ignore bar)))")))
      (handler-case (progn (test-compile file :break-on-program-errors nil) :no-warnings)
        (warning (c) :warning)))
  :warning)

(deftest ccl.42830
    (let ((*standard-output* (make-broadcast-stream)))
      (defun cl-user::ccl.42830 (stream int colon-p at-sign-p)
        (declare (ignore at-sign-p colon-p))
        (check-type int integer)
        (write int :stream stream))
      (defun test-ccl.42830 (a b stream)
        (format stream "~A ~/ccl.42830/" a b))
      (and (eq (test-ccl.42830 "a" 1 t) nil)
           (string-equal (test-ccl.42830 "a" 1 nil) "a 1")
           :no-errors))
  :no-errors)


(deftest ccl.bug#305
    (let* ((file (test-source-file "
  (in-package :cl-test)
  (defclass ccl.bug#305-inner () ((ccl.bug#305-inner-slot :accessor ccl.bug#305-inner-slot)))
  (macrolet ((generator ()
               `(defclass ccl.bug#305 (ccl.bug#305-inner)
                  ,(loop for i from 0 to 600
                         for slot = (intern (format nil \"CCL.BUG#305-SLOT-~~A\" i) :cl-user)
                         collect `(,slot :initform ,i)))))
    (generator))
  (defmethod initialize-instance :after ((x ccl.bug#305-inner) &key)
    (setf (ccl.bug#305-inner-slot x) 42))
  (defun ccl.bug#305-test () (make-instance 'ccl.bug#305))"))
           (fasl (test-compile file)))
      (load fasl :verbose nil)
      (ccl.bug#305-inner-slot (ccl.bug#305-test)))
  42)

(deftest ccl.42923
    (progn
      (fmakunbound 'ccl.42923)
      (defmethod ccl.42923 ((x (eql 'x)) &key y &allow-other-keys)
        (list x y) 'x)
      (defmethod ccl.42923 ((x (eql 'foo)) &key y &allow-other-keys)
        (list x y) 'foo)
      (defmethod ccl.42923 ((x (eql 'bar)) &key y z a b c)
        (list x y z (list a b c)) 'bar)
      (ccl::maybe-hack-eql-methods #'ccl.42923)
      (ccl:advise ccl.42923 'advise)
      (ccl.42923 'foo :y 1 :z 2 :a 1 :b 2 :c 3))
  foo)

(deftest ccl.bug#252a
    (let ((pn "bug252.dat"))
      (when (probe-file pn)
	(delete-file pn))
      (let ((stream (open pn :direction :output :if-exists :error)))
        (print "something" stream)
        (close stream :abort t)
        (probe-file pn)))
  nil)

(deftest ccl.bug#252b
    (let ((pn "bug252.dat"))
      (when (probe-file pn)
	(delete-file pn))
      (let ((stream (open pn :direction :output)))
        (format stream "something~%")
        (close stream))
      (let ((stream (open pn :direction :output :if-exists :supersede)))
        (format stream "other~%")
        (force-output stream)
        (close stream :abort t))
      (with-open-file (stream pn)
        (let ((line  (read-line stream)))
          (if (equalp line "something") :something line))))
  :something)

(deftest ccl.bug#310
    (remove-duplicates '(1 0 1 1 1 0 0 0 1 0 1 0 1) :end 11)
  (0 1 0 1))

(deftest ccl.bug#294-1
  (handler-case
      (let ((ccl::*nx-safety* 1)) ;; At safety 3, we don't know from EQ...
        (eval '(defun cl-test::ccl.bug#294-1 (x y)
                (if x) y)))
    (program-error () :program-error))
  :program-error)

(deftest ccl.bug#294-2
  (let* ((file (test-source-file
                "(defun cl-test::ccl.bug#294-2 (x y) (if x) y)")))
    (fmakunbound ' cl-test::ccl.bug#294-2)
    (handler-case (test-compile file :break-on-program-errors t)
      (program-error () :program-error)))
  :program-error)

(deftest ccl.buf#294-3
  (let* ((file (test-source-file
                "(defun cl-test::ccl.bug#294-3 (x y) (if x) y)"))
         (warnings nil))
    (fmakunbound ' cl-test::ccl.bug#294-3)
    (list
     (let ((*error-output* (make-broadcast-stream)))
       (handler-case
           (handler-bind ((warning (lambda (c) (setq warnings t))))
             (test-compile file :break-on-program-errors :defer))
         (error (c) :error)))
     warnings))
  (:error t))


(deftest ccl.buf#294-4
  (let* ((file (test-source-file
                "(defun cl-test::ccl.bug#294-4 (x y) (eq x) y)"))
         (warnings nil))
    (fmakunbound 'cl-test::ccl.bug#294-4)
    (list
     (let ((*error-output* (make-broadcast-stream)))
       (handler-bind ((warning (lambda (c) (setq warnings t))))
         (test-compile file :break-on-program-errors nil :load t))
       (handler-case (and (fboundp 'cl-test::ccl.bug#294-4)
                          (funcall 'cl-test::ccl.bug#294-4 1 2))
         (program-error (c) :program-error)))
     warnings))
  (:program-error t))

(deftest ccl.bug#315
    (let* ((file (test-source-file
                  "(defmethod ccl.bug#315-fn ((a sequence))
                       (reduce #'or a :key #'identity))"))
           (warning nil))
      (handler-bind ((warning
                      (lambda (c)
                        (let ((s (princ-to-string c)))
                          (setq warning
                                (if (and (search "FUNCTION" s) (search "macro OR" s))
                                  (or warning :macro-or)
                                  c))))))
        (test-compile file :hide-warnings t :break-on-program-errors nil :load t))
      warning)
  :macro-or)

(deftest ccl.43101a
    (progn
      (untrace)
      (fmakunbound 'ccl.43101a-fun)
      (defun ccl.43101a-fun (x) x)
      (trace ccl.43101a-fun)
      (let ((file (test-source-file "(defun cl-test::ccl.43101a-fun (x) (1+ x))")))
        (test-compile file :hide-warnings t :load t))
      (not (equal "" (with-output-to-string (*trace-output*)
                       (assert (eql (ccl.43101a-fun 4) 5))))))
  t)

(deftest ccl.43101b
    (progn
      (untrace)
      (fmakunbound 'ccl.43101b-gf)
      (defmethod ccl.43101b-gf (x) x)
      (trace ccl.43101b-gf)
      (let ((file (test-source-file "(defmethod cl-test::ccl.43101b-gf (x) (1+ x))")))
        (test-compile file :hide-warnings t :load t))
      (not (equal "" (with-output-to-string (*trace-output*)
                       (assert (eql (ccl.43101b-gf 4) 5))))))
  t)



(deftest ccl.file-stream-typep
    (with-open-file (f "temp.dat" :direction :output :if-exists :supersede)
      (funcall (lambda (f) (let ((type (type-of f)))
                             (and (typep f 'file-stream) (subtypep type 'file-stream) t)))
               f))
  t)


(deftest ccl.complex-cos
    (< (imagpart (cos (complex 1 1))) 0)
  t)

(deftest ccl.space-symbol
    (let* ((list '(|aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa|
		   | | | | | | | | | | | | | | | | | | | | | |
		   |aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa|))
	   (result (read-from-string
		    (with-output-to-string (s)
		      (let ((*print-readably* t))
			(pprint list s))))))
      (or (equal list result) result))
  t)

(deftest ccl.46016
    (let ((file (test-source-file "
  (defvar var.46016 nil)
  (declaim (boolean var.46016))")))
      (handler-case (progn (test-compile file :load t :break-on-program-errors nil) :no-warnings)
        (warning (c) :warning)))
  :no-warnings)


(deftest ccl.47102
    (handler-case
        (progn
          (defclass ccl.47102 () ((slot :allocation :class)))
          ;; This happens as part of snap-reader-methods optimization
          (ccl::optimize-make-instance-for-class-cell (gethash 'ccl.47102 ccl::%find-classes%))
          :no-warnings)
      (warning (c) :warning))
  :no-warnings)
 

(deftest ccl.47762
    (let ((file (test-source-file
                  "(defun ccl.47762 ()
                     (funcall (find-symbol \"TEST.47762a\" \"NO_SUCH_PACKAGE\"))
                     (funcall (intern \"TEST.47762b\" \"NO_SUCH_PACKAGE-1\")))")))
      (handler-case
          (progn (test-compile file :load t) :no-error)
        (error (c) c)))
  :no-error)


(deftest ccl.bug#254
  (let ((warnings nil)
        (test "
(define-method-combination ccl.bug#254 ()
         ((around (:around))
          (before (:before))
          (primary () :required t)
          (after (:after)))
   (:arguments &optional args)

   (flet ((call-methods (methods)
            (mapcar #'(lambda (method)
                        `(call-method ,method))
                    methods)))
     (let ((form (if (or before after (rest primary))
                     `(multiple-value-prog1
                        (progn ,@(call-methods before)
                               (call-method ,(first primary)
                                            ,(rest primary)))
                        ,@(call-methods (reverse after)))
                     `(call-method ,(first primary)))))
        `(progn (print ,args)
       ,(if around
           `(call-method ,(first around)
                         (,@(rest around)
                          (make-method ,form)))
           form)))))
"))
    (handler-bind ((warning (lambda (c)
                              (push c warnings)
                              (muffle-warning c))))
      (test-compile (test-source-file test)))
    warnings)
  ())

(defun test-dup-warnings (test1 &optional test2)
  (let ((warnings nil))
    (handler-bind ((warning (lambda (c)
                              (let ((msg (format nil "~a" c)))
                                (push (if (search "Duplicate" msg :test #'equalp)
                                        :duplicate-definition
                                        c) warnings)
                                (muffle-warning c)))))
      (if test2
        (with-compilation-unit (:override t)
          (test-compile (test-source-file test1) :hide-warnings t)
          (test-compile (test-source-file test2) :hide-warnings t))
        (test-compile (test-source-file test1) :hide-warnings t)))
    warnings))



(deftest ccl.41334-1
    (test-dup-warnings
     "(defun test.ccl-41334-1 (x) x)
      (defun test.ccl-41334-1 (x) x)")
  (:duplicate-definition))


(deftest ccl.41334-2
    (test-dup-warnings
     "(defmethod test.ccl-41334-2 ((x stream)) x)
      (defmethod test.ccl-41334-2 ((x stream)) x)")
  (:duplicate-definition))


(deftest ccl.41334-3
    (test-dup-warnings
     "(defmacro test.ccl-41334-3 (x) x)
      (defmacro test.ccl-41334-3 (x) x)")
  (:duplicate-definition))

(deftest ccl.41334-4
    (test-dup-warnings
     "(defgeneric test.ccl-41334-4 (x))
      (defun test.ccl-41334-4 (x) x)")
  (:duplicate-definition))


(deftest ccl.41334-1a
    (test-dup-warnings
     "(defun test.ccl-41334-1 (x) x)"
     "(defun test.ccl-41334-1 (x) x)")
  (:duplicate-definition))


(deftest ccl.41334-2a
    (test-dup-warnings
     "(defmethod test.ccl-41334-2 ((x stream)) x)"
     "(defmethod test.ccl-41334-2 ((x stream)) x)")
  (:duplicate-definition))


(deftest ccl.41334-3a
    (test-dup-warnings
     "(defmacro test.ccl-41334-3 (x) x)"
     "(defmacro test.ccl-41334-3 (x) x)")
  (:duplicate-definition))

(deftest ccl.41334-4a
    (test-dup-warnings
     "(defgeneric test.ccl-41334-4 (x &key foo))"
     "(defmacro test.ccl-41334-4 (x) x)")
  (:duplicate-definition))


(deftest ccl.41334-5
    (test-dup-warnings
     "(defclass test.41334-5 () ((41334-5-slot :accessor test.41334-5-slot)))"
     "(defmethod (setf test.41334-5-slot) (v (x test.41334-5)) v)")
  (:duplicate-definition))


(deftest ccl.41334-6
    (test-dup-warnings
     "(defun test.41334-6 () nil)"
     "(let ((closed nil))
        (defun test.41334-6 () closed))")
  (:duplicate-definition))

(deftest ccl.41334-7
    (test-dup-warnings
     "(defun test.41334-7 () nil)"
     "(unless (fboundp 'test.31334-7)
        (defun test.41334-7 () t))")
  nil)

(deftest ccl.41334-8
    (test-dup-warnings
     "(defun (setf test.41334-8) (val) val)"
     "(let ((closed nil))
         (defun (setf test.41334-8) (val) val closed))")
  (:duplicate-definition))

(deftest ccl.49321
    (test-dup-warnings
     "(defclass ccl.49321 () ((x :initarg :x)))
      (progn
         (print 'ccl.49321)
         (let ((go (defun make-ccl.49321 (&key x) (make-instance 'ccl.49321 :x x))))
            go))")
  nil)

#+not-yet
(deftest ccl.bug#340
    (labels ((fact (n) (if (zerop n) 1 (* n (fact (1- n))))))
      (let ((res (format nil "~s" (log (fact 1000) 10.0d0))))
        (or (string-equal "2567.60464" res :end2 10) res)))
  t)

(deftest ccl.bug#344
    (flet ((try (count)
             (let ((cname (gensym))
                   (gname (gensym)))
               (eval `(progn
                        (defclass ,cname () ())
                        ,.(loop for n from 1 to count
                                collect `(defmethod ,gname ((arg0 ,cname) (arg1 (eql ,n)))))))
               (handler-case (progn (funcall gname (make-instance cname) 1) nil)
                 (error (c) :error)))))
      (list (try 46) (try 200)))
  (nil nil))


(deftest ccl.50130
    ;; The compiler policy hack is just to have a predicatable way to catch the bug.
    ;; It doesn't have anything to do with causing the bug to happen.
    (let ((ccl::*default-file-compilation-policy* (ccl::new-compiler-policy :declarations-typecheck
                                                                            t))
          (f (test-source-file "(defun cl-test::ccl.50130-fn (arr idx)
                                  (aref (the (or (vector fixnum) (vector (unsigned-byte 8))) arr) idx))")))
      (test-compile f :load t)
      (funcall 'cl-test::ccl.50130-fn (make-array 4 :element-type 'fixnum :initial-element 17) 2))
  17)

(deftest ccl.50646-bug#378
    (progn
      (define-method-combination ccl.50646-method-combination ()
        ((around (:around)) (primary ()))
        `(call-method ,(first around) ((make-method (call-method ,(first primary))))))
      (defgeneric ccl.50646-gf (x) (:method-combination ccl.50646-method-combination))
      (defmethod ccl.50646-gf ((x integer)) x)
      (defmethod ccl.50646-gf :around ((x integer)) (call-next-method x))
      (ccl.50646-gf 23))
  23)

(deftest ccl.50911
    (progn
      (defclass ccl.50911-class () ((slot-a :initarg :a :reader ccl.50911-slot-a)))
      (ccl::%snap-reader-method #'ccl.50911-slot-a)
      (ccl:finalize-inheritance (find-class 'ccl.50911-class))
      (ccl.50911-slot-a (make-instance 'ccl.50911-class :a :test)))
  :test)

(deftest ccl.50911-a
    (let ((called 0))
      (defclass ccl.50911-a () ())
      (defun ccl.50911-a-fn () (make-instance 'ccl.50911-a))
      (defmethod initialize-instance ((x ccl.50911-a) &rest keys) keys (incf called))
      (ccl.50911-a-fn)
      (defmethod initialize-instance :after ((x ccl.50911-a) &rest keys) keys (incf called))
      (ccl.50911-a-fn)
      (ccl::optimize-make-instance-for-class-name 'ccl.50911-a)
      (ccl.50911-a-fn)
      called)
  5)


(deftest ccl.bug-misc-init
    (progn
      (funcall (lambda () (make-array 1 :element-type '(signed-byte 16) :initial-element -1)))
      t)
  t)
  
(deftest ccl.bug#382
    (string= (with-output-to-string (s)
	       (funcall #'(lambda () (write-string "foobar" s :end 2))))
	     "fo")
  t)
  
(deftest ccl.52006
    (progn
      (defclass ccl.52006-class () ((slot :initarg :slot)) (:default-initargs :slot nil))
      (defun test-1 (args) (apply #'make-instance 'ccl.52006-class args))
      (ccl::optimize-make-instance-for-class-name 'ccl.52006-class)
      (slot-value (test-1 nil) 'slot))
  nil)


(deftest ccl.bug#387
    (handler-case
        (coerce #(127 0 0 256) '(simple-array (unsigned-byte 8) (*)))
      (type-error () :type-error))
  :type-error)

(deftest ccl.49462
    (let ((file (test-source-file "(defun ccl.49462-fn (x) x)
(defmacro ccl.49462-macro (x) (error \"(macro ~~s)\" x))
(ccl.49462-macro 1)")))
      (handler-case
          (with-compilation-unit (:override t)
            (handler-bind ((error (lambda (c)
                                    (declare (ignore c))
                                    (with-open-file (f file :direction :output)
                                      (format f "(defun ccl.49462-fn (x) x)"))
                                    (invoke-restart 'ccl::retry-compile-file))))
              (test-compile file :hide-warnings t))
            nil)
        (warning (c) c)))
  nil)

(deftest ccl.49462-redux-1
    (let ((file (test-source-file "(defun ccl.49462-redux-1-fn (x) x)")))
      (handler-case 
          (with-compilation-unit (:override t)
            (test-compile file :hide-warnings t)
            (test-compile file :hide-warnings t)
            nil)
        (warning (c) c)))
  nil)


(deftest ccl.49462-redux-2
    (let ((file (test-source-file "(defun ccl.49462-redux-2-fn (x) x)"))
          (warnings ()))
      (handler-bind ((warning (lambda (c) (push c warnings))))
        (with-compilation-unit (:override t)
          (with-compilation-unit ()
            (test-compile file))
          (test-compile file :hide-warnings t)))
      (length warnings))
  1)


(deftest ccl.bug-overflow-handling
    (funcall (test-compile '(lambda ()
                             (let ((upper-bound most-positive-fixnum))
                               (let ((lower-bound (- (1+ upper-bound))))
                                 lower-bound)))))
  #.most-negative-fixnum)


(deftest ccl.bug#412
    (funcall (test-compile '(lambda ()
                             (let* ((x most-negative-fixnum)
                                    (y 1))
                               (- x y)))))
  #.(1- most-negative-fixnum))

(deftest ccl.bug#411
    (funcall (test-compile '(lambda ()
                             (let ((x 0)) (+ 3416133997 x)))))
  3416133997)

(deftest ccl.51790
    (let ((var))
      (setq var t)
      (list
       (handler-case (format nil "~:[First case;second case~]" var)
         (error () :error))
       (handler-case (format nil "~:[First case;second case~]" (not var))
         (error () :error))))
  (:error :error))

(deftest ccl.bug#409
    (let ((errors ()))
      (handler-bind ((ccl::compiler-warning
                      (lambda (c)
                        (push (ccl::compiler-warning-function-name c) errors)
                        (muffle-warning c))))
        (let ((file (test-source-file "(in-package :cl-test)
                                       (defun ccl.bug#409a1 (x) (declare (type 17 x)) x)
                                       (defun ccl.bug#409a2 (x) x (the 17 x))
                                       (defun ccl.bug#409a3 (x) x (typep x 17))
                                       (defun ccl.bug#409a4 (x) x (make-array 3 :element-type 17))

                                       (defun ccl.bug#409b1 (x) (declare (type (cons number number list) x)) x)
                                       (defun ccl.bug#409b2 (x) x (the (cons number number list) x))
                                       (defun ccl.bug#409b3 (x) x (typep x '(cons number number list)))
                                       (defun ccl.bug#409b4 (x) x (make-array 3 :element-type '(cons number number list)))

                                       (defun ccl.bug#409c1 (x) (declare (type (sequence symbol) x)) x)
                                       (defun ccl.bug#409c2 (x) x (the (sequence symbol) x))
                                       (defun ccl.bug#409c3 (x) x (typep x '(sequence symbol)))
                                       (defun ccl.bug#409c4 (x) x (make-array 3 :element-type '(sequence symbol) :initial-element x))
                                      ")))
          (test-compile file :hide-warnings t :break-on-program-errors nil)))
      errors)
  ((ccl.bug#409c4) (ccl.bug#409c3) (ccl.bug#409c2) (ccl.bug#409c1)
   (ccl.bug#409b4) (ccl.bug#409b3) (ccl.bug#409b2) (ccl.bug#409b1)
   (ccl.bug#409a4) (ccl.bug#409a3) (ccl.bug#409a2) (ccl.bug#409a1)))

(deftest ccl.53584
    (let ((file (test-source-file "(defclass cl-test::ccl.53584 () ((x :type (sequence integer) :initarg :x)))"))
          (warnings ()))
      (handler-case
          (handler-bind ((ccl::compiler-warning
                          (lambda (c) (push :compile-time warnings) (muffle-warning c)))
                         (warning
                          (lambda (c) (push :load-time warnings) (muffle-warning c))))
            (test-compile file :hide-warnings t :load t)
            (make-instance 'ccl.53584 :x '(17)))
        (error () (push :run-time warnings)  warnings)))
  (:run-time :load-time :compile-time))

(deftest ccl.bug#321
    (handler-case
        (progn
          (format nil "~a" (make-condition 'style-warning))
          :no-error)
      (error () :error))
  :no-error)

(deftest ccl.loop-array
    (let ((x nil))
      (declare (optimize (safety 3) (speed 1)))
      (setq x nil)
      (handler-case
          (loop for a across x collect a)
        (type-error () :error)))
  :error)

(deftest ccl.loop-on
    (locally (declare (optimize (safety 3) (speed 1)))
      (loop for (head . tail) on '(a . b) when head collect tail))
  (b))


;;; This is likely to return random nonsense (without necessarily
;;; getting a memory fault) on some platforms.
#+bogus-test
(deftest ccl.57900.1 ;; don't crash on simple access errors
    (handler-case (funcall (lambda (x) (declare (optimize (safety 1) (speed 1))) (ccl::%caar x))
                           *standard-input*)
      (storage-condition () :storage-condition))
  :storage-condition)

(deftest ccl.57900.2
    (handler-case (funcall (lambda (x) (declare (optimize (safety 1) (speed 1))) (ccl::%caar x))
                           0)
      (storage-condition () :storage-condition))
  :storage-condition)

(deftest ccl.next-method-p
    (let ((file (test-source-file "(defmethod cl-test::ccl.next-method-gf (x) (if (next-method-p) (call-next-method) x))")))
      (fmakunbound 'cl-test::ccl.next-method-gf)
      (test-compile file :load t)
      (funcall 'cl-test::ccl.next-method-gf 3))
  3)

(deftest ccl.49345-1
    (test-dup-warnings
     "(defclass test.ccl-49345-1 () ())
      (defclass test.ccl-49345-1 () ())")
  (:duplicate-definition))

(deftest ccl.49345-2
    (test-dup-warnings
     "(defstruct (test.ccl-49345-2 (:copier  nil) (:predicate nil) (:constructor nil)))
      (defstruct (test.ccl-49345-2 (:copier  nil) (:predicate nil) (:constructor nil)))")
  (:duplicate-definition))

(deftest ccl.49345-3
    (test-dup-warnings
     "(deftype test.ccl-49345-3 () 'integer)
      (deftype test.ccl-49345-3 () 'integer)")
  (:duplicate-definition))

(deftest ccl.49345-4
    (test-dup-warnings
     "(defclass test.ccl-49345-4 () ())
      (deftype test.ccl-49345-4 () 'integer)")
  (:duplicate-definition))

#+not-yet
(deftest ccl.49345-5
    (test-dup-warnings
     "(defclass test.ccl-49345-5 () ())
      (let ((closed nil))
         (defclass test.ccl-49345-5 () ((slot :initform closed))))")
  (:duplicate-definition))

#+not-yet
(deftest ccl.49345-6
    (test-dup-warnings
     "(defclass test.ccl-49345-6 () ())"
     "(let ((closed nil))
         (defstruct test.ccl-49345-6 (x closed)))")
  (:duplicate-definition))

(deftest ccl.49345-7
    (test-dup-warnings
     "(defclass test.ccl-49345-7 () ())
      (when (find-class 'test.ccl-49345-7 nil)
         (defclass test.ccl-49345-7 () ()))")
  ())

(defun test-compiler-warning (text &key (safety 1))
  (let ((warnings nil))
    (handler-bind ((ccl::compiler-warning (lambda (c)
					    (push (ccl::compiler-warning-warning-type c) warnings)
					    (muffle-warning c))))
      (test-compile (test-source-file "~a" text) :hide-warnings t :break-on-program-errors nil :safety safety))
    (nreverse warnings)))
  
(deftest ccl.49345-u1
    (test-compiler-warning "(defun ccl.49345-u1 (x) (typep x 'ccl.49345-u1-type))")
  (:undefined-type))

(deftest ccl.49345-u2
    (test-compiler-warning "(defun ccl.49345-u2 (x) (declare (type ccl.49345-u2-type x)) x)")
  (:unknown-type-in-declaration))

(deftest ccl.49345-u3
    (test-compiler-warning "(defun ccl.49345-u3 (x) (the ccl.49345-u3-type x))")
  (:unknown-type-in-declaration))

(deftest ccl.49345-u4
    (test-compiler-warning "(defun ccl.49345-u4 (x) (make-array x :element-type 'ccl.49345-u4-type))")
  (:undefined-type))

(deftest ccl.49345-u5
    (test-compiler-warning "(defun ccl.49345-u5 (x) (coerce x 'ccl.49345-u5-type))")
  (:undefined-type))

(deftest ccl.49345-u6
    (test-compiler-warning "(declaim (type ccl.49345-u6-type *ccl.49345-u6*))")
  (:undefined-type))

(deftest ccl.49345-i1
    (test-compiler-warning "(defun ccl.49345-i1 (x) (typep x '(sequence integer)))")
  (:invalid-type))

(deftest ccl.49345-i2
    (test-compiler-warning "(defun ccl.49345-i2 (x) (declare (type (sequence integer) x)) x)")
  (:invalid-type))

(deftest ccl.49345-i3
    (test-compiler-warning "(defun ccl.49345-i3 (x) (the (sequence integer) x))")
  (:invalid-type))

(deftest ccl.49345-i4
    (test-compiler-warning "(defun ccl.49345-i4 (x) (make-array x :element-type '(sequence integer)))")
  (:invalid-type))

(deftest ccl.49345-i5
    (test-compiler-warning "(defun ccl.49345-i5 (x) (coerce x '(sequence integer)))")
  (:invalid-type))

(deftest ccl.49345-i6
    (test-compiler-warning "(declaim (type (sequence integer) *ccl.49345-i6*))")
  (:invalid-type))

(deftest ccl.49345-fwd
    (test-compiler-warning "(defun ccl.49345-fwd-fn (x ) (typep x 'ccl.49345-fwd-type))
                            (defclass ccl.49345-fwd-type () ())")
  ())

(deftest ccl.57879-1
    (test-compiler-warning "(defun foo (x) (declare (ccl.57879-1 'foo)) x)")
  (:bad-declaration))

(deftest ccl.57879-2
    (handler-case
        (test-compile (test-source-file "(proclaim '(ccl.57879-2 3))") :hide-warnings t :load t)
      (program-error () :error))
  :error)

(deftest ccl.57879-3
    (test-compiler-warning "(declaim (ccl.57879-3 3))")
  (:bad-declaration))

(deftest ccl.57879-4
    (handler-case
        (test-compile (test-source-file "(proclaim '(optimize (ccl.57879-4a ccl.57879-4b)))") :hide-warnings t :load t)
      (program-error () :error))
  :error)

(deftest ccl.57879-5
    (test-compiler-warning "(declaim (optimize (ccl.57879-5a ccl.57879-5b)))")
  (:bad-declaration))

;; By special dispensation, don't complain, even though can't optimize the slot reference.
(deftest ccl.57879-6
    (test-compiler-warning "(defstruct ccl.57879-6-struct (slot nil :type (or null ccl.57879-6-type)))
                            (defun ccl.57879-6-fn (x) (ccl.57879-6-struct-slot x))

                            (deftype ccl.57879-6-type () 'null)")
  ())

;; Same as above, but at safety 3.
(deftest ccl.86893
    (test-compiler-warning "(defstruct ccl.86893-struct (slot nil :type (or null ccl.86893-type)))
                            (defun ccl.86893-fn (x) (ccl.86893-struct-slot x))

                            (deftype ccl.86893-type () 'null)"
                           :safety 3)
  ())

(deftest ccl.sbcl-bootstrap-1 ;; For sbcl bootstrap, undefined type needs to be a style warning.
    (multiple-value-bind (truename warnings-p serious-p)
	(test-compile (test-source-file "(defun ccl.sbcl-bootstrap-1a (x)
                                           (declare (type unknown-type-ccl.sbcl-bootstrap-1a x))
                                           x)")
		      :hide-warnings t)
      (declare (ignore truename))
      (list warnings-p serious-p))
    (t nil))


(deftest ccl.59726
    (test-compiler-warning "(defun ccl.59726-fn () #'ccl.59726-unknown)")
  (:undefined-function))

(deftest ccl.bug#470
    (funcall (lambda ()
               (declare (optimize (safety 1) (speed 1)))
               (let ((array (make-array '(1 1) :initial-element 2.0
                                        :element-type 'single-float))
                     (var 1.0))
                 (setf (aref array 0 0) var
                       var nil))))
  nil)

(deftest ccl.55959.bug#474
    (block test
      (handler-bind ((program-error (lambda (c)
                                      (declare (ignore c))
                                      (return-from test
                                        (handler-case (progn
                                                        (with-output-to-string (s)
                                                          (ccl:print-call-history :stream s))
                                                        :success)
                                          (error (c) c))))))
        (labels ((inner (x &key a)
                   ;; try to make sure this will use at least one saved register
                   (loop (concatenate x a) (concatenate x a) (concatenate x a)))
                 (outer (x)
                   ;; try to make sure this will use a saved register for X so backtrace will try to find it.
                   (setq x (list (list x) :bogus-key (list (list x) (list x))))
                   ;; call inner with bad keyword arg, to cause error before it saves its saved regs
                   (apply #'inner x)
                   x))
          (declare (notinline inner outer))
          (outer 3))))
  :success)

(deftest ccl.r12217
    (with-input-from-string (s "123")
      (file-position s 3))
  3)

(deftest ccl.the-with-constant-values
  (eval '(the (values integer) 23))
  23)

(defmacro ccl.bug#543.macro (init) `(make-array (length ,init)))

(deftest ccl.bug#543
    (length (funcall (lambda () (progn (the array (ccl.bug#543.macro '(a b)))))))
  2)

(deftest ccl.bug#543a
    (handler-case
        (progn
          (test-compile '(lambda (x y)
                          (the fixnum (- (the fixnum (aref (the (array fixnum 1) x) (aref (the (simple-array fixnum 1) y) 0)))))))
          :win)
      (serious-condition (c) c))
  :win)

(deftest ccl.r12429
    (let ((ccl::*print-string-length* 10))
      (with-standard-io-syntax
	  (values (read-from-string (prin1-to-string "123456789012345")))))
  "123456789012345")

(deftest ccl.63842a
    (test-compiler-warning "(defun ccl.63842a-1 () (declare (inline ccl.63842a-2)))")
  (:unknown-declaration-function))

(deftest ccl.63842b
    (test-compiler-warning "(defun ccl.63842b-1 () (declare (dynamic-extent #'ccl.63842b-2)))")
  (:unknown-declaration-function))

(deftest ccl.decl.1
    (test-compiler-warning "(defun ccl.decl.1 (a) (lambda () (declare (fixnum a)) a))")
  ())

(deftest ccl.decl.2
    (test-compiler-warning "(defun ccl.decl.2 (a) (flet ((fn () (declare (fixnum a)) a)) #'fn))")
  ())

(deftest ccl.decl.3
    (test-compiler-warning "(defun ccl.decl.3 ()
                              (declare (dynamic-extent #'ccl.decl.3-none-such)
                                       (notinline ccl.decl.3-none-other)))")
  (:unknown-declaration-function :unknown-declaration-function))

(deftest ccl.decl.4
    (test-compiler-warning "(defun ccl.decl.4 () (flet ((fn () t) (fn1 () t)) (declare (inline fn) (dynamic-extent #'fn1)) (list (fn) (fn1))))")
  ())

(deftest ccl.decl.5
    (test-compiler-warning "(defun ccl.decl.5 () (flet ((fn () t)) (declare (notinline ccl.decl.5-none-sch) (dynamic-extent #'ccl.decl.5-non-other)) #'fn))")
  (:unknown-declaration-function :unknown-declaration-function))

(deftest ccl.ftype.1
    (test-compiler-warning "(lambda () (declare (ftype integer ccl.ftype.1)))")
  (:bad-declaration))

(deftest ccl.ftype.2
    (test-compiler-warning "(lambda () (declare (ftype function ccl.ftype.2)) #'ccl.ftype.2)")
  ())

(deftest ccl.ftype.3
    (test-compiler-warning "(declaim (ftype (function (t) (values integer)) ccl.ftype.3))
                            (defun ccl.ftype.3-caller () (the cons (ccl.ftype.3 nil)))")
  (:type-conflict))


(deftest ccl.ftype.4
    (test-compiler-warning "(declaim (ftype (function (t) (values integer)) ccl.ftype.4))
                            (defun ccl.ftype.4-caller () (ccl.ftype.4))")
  (:ftype-mismatch))

(deftest ccl.ftype.5
    (test-compiler-warning "(declaim (ftype (function (t &key (:a integer)) (values integer)) ccl.ftype.5))
                            (defun ccl.ftype.5-caller () (ccl.ftype.5 1 :a :x))")
  (:type))

(deftest ccl.ftype.6
    (test-compiler-warning "(declaim (ftype (function (t &key (:a integer)) (values integer)) ccl.ftype.6))
                            (defun ccl.ftype.6-caller () (ccl.ftype.6 :b 17))")
  (:ftype-mismatch))


(deftest ccl.ftype.7
    (test-compiler-warning "(declaim (ftype (function (t t t) t) ccl.ftype.7))
                            (defun ccl.ftype.7-caller () (ccl.ftype.7))")
  (:ftype-mismatch))

(deftest ccl.ftype.8
    (test-compiler-warning "(declaim (ftype (function (t t t) t) ccl.ftype.8))
                            (defun ccl.ftype.8-caller ()
                               (flet ((ccl.ftype.8 () t)) (ccl.ftype.8)))")
  ())

(deftest ccl.ftype.9-pre
    (test-compiler-warning "(declaim (ftype (function (unknown) t) ccl.ftype.9-pre))")
  (:undefined-type))

(deftest ccl.ftype.9
    (test-compiler-warning "(defun ccl.ftype.9 (x) x)
                            (declaim (ftype (function (unknown) t) ccl.ftype.9))
                            (defun ccl.ftype.9-caller () (ccl.ftype.9 17))")
  ;; The :undefined-type is from the declaim itself (see ccl.ftype.9-pre).  There
  ;; should be no added type warnings from the actual use of the fn
  (:undefined-type))

(deftest ccl.ftype.10
    (test-compiler-warning "(defun ccl.ftype.10-caller (x)
                              (declare (ftype (function (t) t) ccl.ftype.10))
                              (ccl.ftype.10 x))")
  ())


(deftest ccl.ftype.11-pre
    (test-compiler-warning "(defun ccl.ftype.11-pre-caller (x)
                              (declare (ftype (function (unknown) t) ccl.ftype.11-pre))
                              x)")
  (:unknown-type-in-declaration))

(deftest ccl.ftype.11
    (test-compiler-warning "(defun ccl.ftype.11-caller (x)
                              (declare (ftype (function (unknown) t) ccl.ftype.11))
                              (ccl.ftype.11 x))")
  ;; The :unknown-type-in-declaration is from the declare itself (see ccl.ftype.11-pre).  There
  ;; should be no added type warnings from the actual use of the fn
  (:unknown-type-in-declaration :undefined-function))

(deftest ccl.ftype.54161
  (test-compiler-warning "(declaim (ftype (function (integer) (values integer)) ccl.ftype.54161))
  (defun ccl.ftype.54161-caller () (ccl.ftype.54161 :x))")
  (:type))


(deftest ccl.macroexpand-all.r12550a
  (ccl:macroexpand-all '(macrolet ((foo () 'macro)) (flet ((foo () (foo))) (foo))))
  (progn (flet ((foo () macro)) (foo))))

(deftest ccl.macroexpand-all.r12550b
  (ccl:macroexpand-all '(macrolet ((foo () 'macro)) (labels ((foo () (foo))) (foo))))
  (progn (labels ((foo () (foo))) (foo))))


(deftest ccl.rational-exponent-marker
  (mapcar #'typep
          '(1.5r0    1.0f0        1.0d0)
          '(rational single-float double-float))
  (t t t))

(deftest ccl.rational-default-float-format
  (typep (let ((*read-default-float-format* 'rational))
           (read-from-string "1.5"))
         'rational)
  t)

(deftest ccl.rational-math
  (list (- 1.2f0 1.0f0)
        (- 1.2r0 1.0r0))
  (0.20000005 1/5))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ADVISE

(defun function-to-advise (x) (car x))
(defun another-function-to-advise (x) (cdr x))
(defun (setf function-to-advise) (val arg) (setf (car arg) val))

(declaim (notinline function-to-advise
                    another-function-to-advise
                    (setf function-to-advise)))

(defvar *advise-var* nil)


(deftest advise.1
  (progn
    (ccl:unadvise t)
    (function-to-advise '(a)))
  a)

(deftest advise.2
  (progn
    (ccl:unadvise t)
    (ccl:advise function-to-advise (return 'advise.2))
    (function-to-advise '(b)))
  advise.2)

(deftest advise.3
  (progn
    (ccl:unadvise t)
    (ccl:advise function-to-advise 'advised.3 :when :around :name test)
    (assert (eq 'advised.3 (function-to-advise '(a))))
    (prog1 (ccl:advisedp t)
      (ccl:unadvise t)
      (assert (null (ccl:advisedp t)))))
  ((function-to-advise :around test)))


(deftest advise.4
  (progn
    (ccl:unadvise t)
    (ccl:advise function-to-advise (return 'advise.4) :name test)
    (handler-bind ((warning #'muffle-warning))
      (ccl:advise function-to-advise (return 'readvised) :name test))
    (prog1 (ccl:advisedp t)
      (ccl:unadvise t)
      (assert (null (ccl:advisedp t)))))
  ((function-to-advise :before test)))

(deftest advise.4a
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise function-to-advise (push 'advise.4a *advise-var*) :name test)
    (handler-bind ((warning #'muffle-warning))
      (ccl:advise function-to-advise (push 'readvise.4a *advise-var*) :name test))
    (assert (eq (function-to-advise '(c)) 'c))
    *advise-var*)
  (readvise.4a none))

(deftest advise.5
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise (setf function-to-advise) (push 'advise.5 *advise-var*))
    (prog1 (ccl:advisedp t)
      (ccl:unadvise t)
      (assert (null (ccl:advisedp t)))))
  (((setf function-to-advise) :before nil)))

(deftest advise.6
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise (setf function-to-advise) (push 'advise.6 *advise-var*))
    (handler-bind ((warning #'muffle-warning))
      (ccl:advise (setf function-to-advise) (push 'readvise.6 *advise-var*)))
    (prog1 (ccl:advisedp t)
      (ccl:unadvise t)
      (assert (null (ccl:advisedp t)))))
  (((setf function-to-advise) :before nil)))

(deftest advise.6a
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise (setf function-to-advise) (push 'advise.6a *advise-var*) :when :after)
    (handler-bind ((warning #'muffle-warning))
      (ccl:advise (setf function-to-advise) (push 'readvise.6a *advise-var*) :when :after))
    (let ((x (list nil)))
      (list* (setf (function-to-advise x) 17)
             (car x)
             *advise-var*)))
  (17 17 readvise.6a none))

(deftest advise.7
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (let ((x (list nil)))
      (assert (eql (setf (function-to-advise x) 'a) 'a))
      (assert (equal x '(a)))
      *advise-var*))
  (none))

(deftest advise.8
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise (setf function-to-advise) (push 'advise.8 *advise-var*))
    (let ((x (list nil)))
      (assert (eql (setf (function-to-advise x) 'a) 'a))
      (assert (equal x '(a)))
      *advise-var*))
  (advise.8 none))

(deftest advise.9
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise function-to-advise (push 'advise.9 *advise-var*))
    (ccl:advise another-function-to-advise (push 'another-advise.9 *advise-var*))
    (assert (eql (function-to-advise '(b)) 'b))
    (assert (eql (another-function-to-advise '(c . d)) 'd))
    (assert (equal *advise-var* '(another-advise.9 advise.9 none)))
    (prog1
	(sort (copy-list (ccl:advisedp t))
              #'(lambda (k1 k2) (string< (princ-to-string k1)
                                         (princ-to-string k2))))
      (ccl:unadvise t)))
  ((another-function-to-advise :before nil) (function-to-advise :before nil)))

(deftest advise.10
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (assert (null (ccl:advisedp t)))
    (ccl:advise function-to-advise (push 'advise.10 *advise-var*))
    (ccl:unadvise function-to-advise)
    (assert (null (ccl:advisedp t)))
    (handler-bind ((warning #'muffle-warning)) (ccl:unadvise function-to-advise))
    (assert (null (ccl:advisedp t)))
    nil)
  nil)

(deftest advise.11
  (progn
    (ccl:unadvise t)
    (ccl:advise function-to-advise  (return 17))
    (ccl:advise another-function-to-advise (return 18))
    (ccl:unadvise function-to-advise)
    (ccl:unadvise another-function-to-advise)
    (ccl:advisedp t))
  nil)

;;; advising a generic function

(declaim (notinline generic-function-to-advise))

(deftest advise.12
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (eval '(defgeneric generic-function-to-advise (x y)))
    (ccl:advise generic-function-to-advise (push 'advise.12 *advise-var*))
    (prog1 (ccl:advisedp t) (ccl:unadvise t)))
  ((generic-function-to-advise :before nil)))

(deftest advise.13
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (eval '(defgeneric generic-function-to-advise (x y)))
    (ccl:advise generic-function-to-advise (push 'advise.13 *advise-var*))
    (eval '(defmethod generic-function-to-advise ((x t)(y t)) nil))
    (prog1 (ccl:advisedp t) (ccl:unadvise t)))
  ((generic-function-to-advise :before nil)))

(deftest advise.14
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (eval '(defgeneric generic-function-to-advise (x y)))
    (ccl:advise generic-function-to-advise (push 'advise.14 *advise-var*))
    (eval '(defmethod generic-function-to-advise ((x t)(y t)) nil))
    (assert (null (generic-function-to-advise 'a 'b)))
    (assert (equal *advise-var* '(advise.14 none)))
    (prog1
	(ccl:advisedp t)
      (ccl:unadvise generic-function-to-advise)
      (assert (null (ccl:advisedp t)))))
  ((generic-function-to-advise :before nil)))

(declaim (notinline generic-function-to-advise2))

(deftest advise.15
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (let* ((gf (eval '(defgeneric generic-function-to-advise2 (x y))))
	   (m (eval '(defmethod generic-function-to-advise2
		       ((x integer)(y integer))
		       :foo))))
      (eval '(defmethod generic-function-to-advise2
	       ((x symbol)(y symbol)) :bar))
      (assert (eql (generic-function-to-advise2 1 2) :foo))
      (assert (eql (generic-function-to-advise2 'a 'b) :bar))
      (ccl:advise generic-function-to-advise2 (push 'advise.15 *advise-var*))
      (assert (equal (ccl:advisedp t) '((generic-function-to-advise2 :before nil))))
      (remove-method gf m)
      (prog1 (ccl:advisedp t) (ccl:unadvise t))))
  ((generic-function-to-advise2 :before nil)))


(deftest advise.16
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (ccl:advise function-to-advise (push 'advise.16-1 *advise-var*) :name test-1)
    (ccl:advise function-to-advise (push 'advise.16-2 *advise-var*) :name test-2)
    (prog1 (cons (function-to-advise '(foo)) *advise-var*) (ccl:unadvise t)))
  (foo advise.16-1 advise.16-2 none))

(deftest advise.17
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (untrace)
    (ccl:advise function-to-advise (push 'advise.17-1 *advise-var*) :name test-1)
    (trace function-to-advise)
    (ccl:advise function-to-advise (push 'advise.17-2 *advise-var*) :name test-2)
    (prog1
        (list (not (equal "" (with-output-to-string (*trace-output*)
                               (function-to-advise '(foo)))))
              *advise-var*
              (ccl:unadvise function-to-advise :name test-1)
              (not (equal "" (with-output-to-string (*trace-output*)
                               (function-to-advise '(bar)))))
              *advise-var*
              (untrace)
              (with-output-to-string (*trace-output*)
                (function-to-advise '(bar)))
              *advise-var*)
      (ccl:unadvise t)
      (untrace)))
  (t (advise.17-1 advise.17-2 none) ((function-to-advise :before test-1))
     t (advise.17-2 advise.17-1 advise.17-2 none) (function-to-advise) "" 
     (advise.17-2 advise.17-2 advise.17-1 advise.17-2 none)))


(deftest advise.18
  (progn
    (ccl:unadvise t)
    (setq *advise-var* '(none))
    (untrace)
    (fmakunbound 'generic-function-to-advise.18)
    (eval '(defgeneric generic-function-to-advise.18 (x y)))
    (eval '(defmethod generic-function-to-advise.18 ((x integer)(y integer)) :foo))
    (eval '(defmethod generic-function-to-advise.18 ((x symbol)(y symbol)) :bar))
    (ccl:advise generic-function-to-advise.18 (push 'advise.18-1 *advise-var*) :name test-1)
    (trace generic-function-to-advise.18)
    (ccl:advise generic-function-to-advise.18 (push 'advise.18-2 *advise-var*) :name test-2)
    (prog1
        (list (not (equal "" (with-output-to-string (*trace-output*)
                               (assert (eq :bar (generic-function-to-advise.18 'a 'b))))))
              *advise-var*
              (ccl:unadvise generic-function-to-advise.18 :name test-1)
              (not (equal "" (with-output-to-string (*trace-output*)
                               (assert (eq :foo (generic-function-to-advise.18 1 2))))))
              *advise-var*
              (untrace)
              (with-output-to-string (*trace-output*)
                (generic-function-to-advise.18 'x 'y))
              *advise-var*)
      (ccl:unadvise t)
      (untrace)))
  (t (advise.18-1 advise.18-2 none) ((generic-function-to-advise.18 :before test-1))
     t (advise.18-2 advise.18-1 advise.18-2 none) (generic-function-to-advise.18) "" 
     (advise.18-2 advise.18-2 advise.18-1 advise.18-2 none)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest ccl.56248a
    (test-compiler-warning "(defmacro ccl.56248a (&whole whole) t)")
  (:unused))

(deftest ccl.56248b
    (test-compiler-warning "(defmacro ccl.56248b (&environment env) t)")
  (:unused))


(deftest ccl.ctype-hashing
    (let ((path #P"x"))
      (and (not (typep path '(member #P"x")))
           (typep path `(member ,path))
           t))
  t)


(deftest ccl.61783-1
    (test-compiler-warning "(defgeneric ccl.61783-1 (x y))
                            (defmethod ccl.61783-1 ((x integer)) x)")
  (:incongruent-method-lambda-list))

(deftest ccl.61783-1-rev
    (test-compiler-warning "(defmethod ccl.61783-1-rev ((x integer)) x)
                            (defgeneric ccl.61783-1-rev (x y))")
  (:incongruent-gf-lambda-list))


(deftest ccl.61783-2
    (test-compiler-warning "(defmethod ccl.61783-2 ((x integer)) x)
                            (defmethod ccl.61783-2 ((x string) &key) x)")
  (:incongruent-method-lambda-list))

(deftest ccl.61783-3
    (test-compiler-warning "(defgeneric ccl.61783-3 (&key a b))
                            (defmethod ccl.61783-3 (&key a) a)")
  (:gf-keys-not-accepted))

(deftest ccl.61783-3-rev
    (test-compiler-warning "(defmethod ccl.61783-3-rev (&key a) a)
                            (defgeneric ccl.61783-3-rev (&key a b))")
  (:gf-keys-not-accepted))

(deftest ccl.61783-4
    (test-compiler-warning "(defgeneric ccl.61783-4 (&key a))
                            (defgeneric ccl.61783-4 (&key a))")
  (:duplicate-definition))

(deftest ccl.61783-5
    (test-compiler-warning "(defmethod ccl.61783-5 ((x integer) &key a) a)
                            (defun ccl.61783-5-caller () (ccl.61783-5 1 :a 12 :b 0))")
  (:environment-mismatch))

(deftest ccl.61783-5-rev
    (test-compiler-warning "(defun ccl.61783-5-rev-caller () (ccl.61783-5-rev 1 :a 12 :b 0))
                            (defmethod ccl.61783-5-rev ((x integer) &key a) a)")
  (:environment-mismatch))


(deftest ccl.61783-6
    (test-compiler-warning "(defgeneric ccl.61783-6 (x &key a &allow-other-keys))
                            (defun ccl.61783-6-caller () (ccl.61783-6 1 :a 12 :b 0))")
  ())

(deftest ccl.61783-6-rev
    (test-compiler-warning "(defun ccl.61783-6-rev-caller () (ccl.61783-6-rev 1 :a 12 :b 0))
                            (defgeneric ccl.61783-6-rev (x &key a &allow-other-keys))")
  ())


(deftest ccl.61783-7
    (test-compiler-warning "(defgeneric ccl.61783-7 (x &key a &allow-other-keys))
                            (defmethod ccl.61783-7 ((x integer) &rest args) args)")
  ())

(deftest ccl.bug#592
    (test-compiler-warning "(macrolet ((tag () 1))
                              (eval-when (:compile-toplevel :load-toplevel :execute)
                                (assert (= 1 (tag)))))")
  ())

(deftest ccl.bug#601
    (flet ((dispatch-macro-char-p (char &optional (rt *readtable*))
             (handler-case
                 (prog1 t
                   (get-dispatch-macro-character char #\x rt))
               (error () nil))))
      (let ((*readtable* (copy-readtable nil)))
        (values (dispatch-macro-char-p #\$)
                (make-dispatch-macro-character #\$ nil)
                (dispatch-macro-char-p #\$))))
  nil t t)

(deftest ccl.bug#612-1
    (flet ((fn (x)
             (declare (optimize (safety 2) (speed 1)))
             (+ (load-time-value -14930786 t) 1826522792 x)
             ))
      (fn 0))
  1811592006)

(deftest ccl.bug#612-2
    (flet ((fn (x)
             (declare (optimize (safety 2)))
             (+ (load-time-value 1) 1826522792 x)))
      (fn 0))
  1826522793)

;;;  This test is bogus.  CCL::%INC-PTR's second argument
;;;  is documented to be a FIXNUM; if some 32-bit ports
;;;  complain that (EXPT 2 31) isn't a FIXNUM, they're
;;;  just being reasonable.
;;;  (This may have originally been intended to test the
;;;  x8664 compiler's ability to deal with 32-bit constants.)
#+bogus-test
(deftest ccl.bug#612-3
    (flet ((fn (p)
             (declare (optimize (safety 1) (speed 1)))
             (ccl::%inc-ptr p (expt 2 31))))
      (fn (ccl::%null-ptr))
      t)
  t)

(deftest ccl.symbol-macrolet-special
    (let ((x :special))
      (declare (special x))
      (symbol-macrolet ((x :symbol-macro))
        (values x (locally (declare (special x)) x))))
  :symbol-macro
  :special)

(deftest ccl.bug#617
    (flet ((test ()
             (declare (optimize (speed 1) (safety 1)))
             (symbol-macrolet ((inc 0.5))
               (loop with y = 0 do (incf y inc) while (< y 2)))))
      (test))
  nil)

(deftest ccl.bug#620
    (progn
      (test-compile (test-source-file "(defun ccl.bug#620.fn (buckets x y)
                                        (declare (type (simple-array t (* *)) buckets))
                                        (let ((result (aref buckets x y)))
                                            result))"))
      :win)
  :win)

(deftest ccl.bug#621
    (test-compiler-warning "(defun ccl.bug#621.fn ()
                              (the (values integer real) (round 2.5)))")
  ())

(deftest ccl.bug-defmethod-key-warning
         (progn
           (fmakunbound 'ccl.bug-defmethod-key-warning.gf)
           (defmethod ccl.bug-defmethod-key-warning.gf ((x integer) &key a))
           (test-compiler-warning "(in-package :cl-test)
                                   (defmethod ccl.bug-defmethod-key-warning.gf ((x string) &key) t)
                                   (defun ccl.bug-defmethod-key-warning.gf-caller (x a)
                                     (ccl.bug-defmethod-key-warning.gf x :a a))"))
  nil)

(deftest ccl.58983-1
    (test-compiler-warning "(defun ccl.58983-1 () (format t \"~A ~A\" 2 3 4))")
  (:format-error))

(deftest ccl.58983-2
    (test-compiler-warning "(defun ccl.58983-2 () (format t \"~a ~a ~2:*~a\" 1 2))")
  ())

(deftest ccl.58983-3
    (test-compiler-warning "(defun ccl.58983-3 () (format t \"~a ~a ~2:*\" 1 2))")
  (:format-error))

(deftest ccl.58983-4
    (test-compiler-warning "(defun ccl.58983-3 () (format t \"M~A ~A ~0@*~A\" 'adam \"I'M\"))")
  ())

(deftest ccl.defmethod-bad-lambda-list
    ;; This should warn, but not err out.
    (test-compiler-warning "(defmethod ccl.defmethod-bad-lambda-list ((s stream) s) s)")
  (:program-error))

(deftest ccl.bug#644
    (progn
      (test-compile (test-source-file "(defun test.bug#644 (x) (declare (optimize (speed 0) (safety 2) (debug 3)) (type (or null (function (t) t)) x)) x)
                                     (test.bug#644 (lambda (x) x))") :load t)
      :win)
  :win)

(deftest ccl.bug#645
    (let ((arr (make-array 5 :element-type 'single-float))
          (f (test-source-file  "~,,v,va" 30 #\null "")))
      (with-open-file (s f :direction :input :element-type '(unsigned-byte 8))
        (ccl:stream-read-ivector s arr 0 20)
        (aref arr 0)))
  0.0s0)

(deftest ccl.bug#660
    (progn
      (fmakunbound 'test.bug#660)
      (test-compile
       (test-source-file "(defun cl-test::test.bug#660 (x)
                           (declare (type (unsigned-byte ~d) x))
                           (ash x -1000))"
                         target::nbits-in-word)
       :load t)
      (test.bug#660 (ash 1 (1- target::nbits-in-word))))
  0)

(deftest ccl.bug#666
    (progn
      (fmakunbound 'test.bug#666)
      (test-compile
       (test-source-file "(defun cl-test::test.bug#666 (x y)
                            (declare (type fixnum x y))
                            (truncate x y))")
       :load t)
      (eql (test.bug#666 most-negative-fixnum -1) (abs most-negative-fixnum)))
  t)

(deftest ccl.bug#588
    (let ((*readtable* (copy-readtable)))
      (set-macro-character #\Left-Pointing_Double_Angle_Quotation_Mark
                           (lambda (stream ch)
                             (declare (ignore stream ch))
                             :win))
      (prog1
          (read-from-string (coerce '(#\Left-Pointing_Double_Angle_Quotation_Mark #\space) 'string))
        (set-macro-character #\Left-Pointing_Double_Angle_Quotation_Mark nil)))
  :win)

(deftest ccl.bug#708
    (flet ((one (b)
	     (declare (type (integer 51357426816569 68500595286128) b)
		      (optimize (speed 1) (safety 1)))
	     (logand b -2))
	   (two (b)
	     (logand b -2)))
      (- (one 67660763903986) (two 67660763903986)))
  0)

(deftest ccl.bug#735
  (flet ((diff (x)
	   (- (locally
		  (declare (type (integer 1000000000 2000000000) x))
		(lognor -10 x))
	      (lognor -10 x))))
    (diff 20))
  0)

(deftest ccl.bug#736
  (flet ((foo (a b)
	   (declare (type (integer -314476952 -84061465) a))
	   (declare (type (integer 16008 1204497162) b))
	   (logand b (the integer a))))
    (foo -299404531 1081111751))
  1075867653)

(deftest ccl.bug#828
  (float-sign (realpart (atan #c(-0d0 2d0))))
  -1d0)

(deftest ccl.bug#829
  (float-sign (imagpart (atanh #c(-2d0 -0d0))))
  -1d0)

(deftest ccl.bug#830
  (let ((val #c(1d300 1d300)))
    (handler-case
	(progn
	  (abs val)
	  :win)
      (floating-point-overflow (c) c)))
  :win)

(deftest ccl.bug#831
  (let ((val #c(1d300 1d300)))
    (handler-case
	(progn
	  (log val)
	  :win)
      (floating-point-overflow (c) c)))
  :win)

(deftest ccl.bug#832
  (let ((val #c(1d300 1d300)))
    (handler-case
	(progn
	  (sqrt val)
	  :win)
      (floating-point-overflow (c) c)))
  :win)

(deftest ccl.bug#674
  (let ((val #c(1d160 1)))
    (handler-case
	(progn
	  (/ val)
	  :win)
      (floating-point-overflow (c) c)))
  :win)

(deftest ccl.bug#840
  (progn
    (fmakunbound 'test.bug#840a)
    (fmakunbound 'test.bug#840b)
    (test-compile (test-source-file "(in-package :cl-test)
				     (declaim (inline test.bug#840a))
				     (defun test.bug#840a (x)
				       (+ x 42))
				     (defun test.bug#840b ()
				       (flet ((test.bug#840a (x y)
						(+ x y)))
					 (test.bug#840a 1 2)))")
		  :load t)
    :win)
  :win)

(deftest ccl.aset3
  (let ((m (make-array '(3 4 5) :initial-element 0)))
    (setf (aref m 2 3 4) 111)
    (eql 111 (aref m 2 3 4)))
  t)

(deftest ccl.format-goto-error
    (handler-case
	(format nil "This is an error ~*~a")
      (error (c)
	(handler-case (progn
			(ccl::report-condition c (make-broadcast-stream))
			:win)
	  (error (cc) :error))))
  :win)

;;; see http://clozure.com/pipermail/openmcl-devel/2011-July/012944.html
(deftest ccl.mul-strength-reduce-botch
  (flet ((foo ()
	   (let ((a 1))
	     (* 144115188075855873 a -1)))
	 (bar ()
	   (let ((a 1))
	     (* 33554433 a -1))))
    (values
     (= (foo) -144115188075855873)
     (= (bar) -33554433)))
  t t)

(deftest ccl.r15134
    (flet ((foo (a)
	     (declare (optimize safety)
		      (type (signed-byte 8) a))
	     a))
      (= (foo -41) -41))
  t)

(deftest ccl.arm-sbit-1
    (flet ((foo (a)
	     (sbit a 234)))
      (= 0 (foo #*1010010110010111101001001011000001010110101111001101001010110110001101000101010110000010101110011110100111001001011111000111100010010010101100111001001110111001001011001100010110001101101100011011001000001001101101001101111110101011000)))
  t)

(deftest ccl.arm-sbit-2
    (flet ((foo (a)
	     (sbit a 2)))
      (= 0 (foo #*1001)))
  t)

(deftest ccl.arm-char-constant
    (flet ((foo ()
	     #\LATIN_CAPITAL_LETTER_A_WITH_MACRON))
      (char= (foo) #\LATIN_CAPITAL_LETTER_A_WITH_MACRON))
  t)

(deftest ccl.%ilogxor2
    (let ((b (make-array 1 :element-type '(unsigned-byte 8)))
	  (m (make-array 1 :element-type 'fixnum :initial-element 3)))
      (setf (aref b 0) (logxor (aref m 0) (aref m 0)))
      (= (aref b 0) 0))
  t)

(deftest ccl.one-arg-float
    (flet ((foo (x)
	     (declare (type double-float x))
	     (float x)))
      (typep (foo 1d0) 'double-float))
  t)

(deftest ccl.bug#978
         (let ((*default-pathname-defaults* #P"/default/for/lisp"))
           (string= "foo.bar" (ccl:native-translated-namestring #P"foo.bar")))
  t)

(deftest ccl.bug#1070.a
    (progn
      (close (open "temp.dat" :direction :output :if-exists :supersede))
      (and (probe-file "temp.dat")
	   (not (let ((*default-pathname-defaults* #P"/no/such/place/"))
		  (probe-file "temp.dat")))))
 t)

(deftest ccl.bug#1070.b
    (progn
      (close (open "temp.dat" :direction :output :if-exists :supersede))
      (when (probe-file "temp") (delete-file "temp"))
      (let ((*default-pathname-defaults* #P".dat"))
	(with-open-file (f "temp") f t)))
 t)

;;; Windows doesn't allow a literal #\* in directory or file names
#-windows
(deftest ccl.bug#1068.a
    (let* ((name "a\\*x")
	   (name/ "a\\*x/")
	   (name/* "a\\*x/*.*")
	   (file "a\\*x/temp.dat"))
      (when (probe-file name)
	(if (ccl:directoryp name) (ccl:delete-directory name/) (delete-file name)))
      (ensure-directories-exist name/)
      ;; create a new file
      (close (open file :direction :output :if-exists :error))
      ;; supersede an old file
      (close (open file :direction :output :if-exists :supersede))
      (length (directory "a\\*x/*.*")))
  1)

(deftest ccl.bug#1068.b
    (pathname-match-p (make-pathname :name "foo;bar") (make-pathname :name "foo;bar"))
  t)

(deftest ccl.bug#1068.c
    (equal (namestring "a.b.c") "a.b.c")
  t)

(deftest ccl.bug#1103
    (string-equal :a :ba :start2 1)
  t)

(deftest ccl.bug#1115
    (mapcar (lambda (x)
              (ignore-errors (not (null (ccl::require-type x '(unsigned-byte 64))))))
            (list (ash 1 64) (ash 1 63) (ash 1 31) (ash 1 32) -1 1 4177526783))
  (nil t t t nil t t))

(deftest ccl.bug#1245
    (let ((h (make-hash-table :test 'equalp)))
      (setf (gethash #(#\a) h) t)
      (gethash "a" h))
  t t)

(deftest ccl.bug#563
    (= (length (format nil "~8,2e" 0.010009956)) 8)
  t)

(deftest ccl.bug#1186
    (let ((actual
	   (loop for d in '(1 2 3 4 5 6)
		 collect
		 (format nil "~,ve ~,ve" d 1.2345678e-10 d 1.2345678e+10)))
	  (desired
	   '("1.2E-10 1.2E+10"
	     "1.23E-10 1.23E+10"
	     "1.235E-10 1.235E+10"
	     "1.2346E-10 1.2346E+10"
	     "1.23457E-10 1.23457E+10"
	     "1.234568E-10 1.234568E+10")))
      (mapcar 'string-equal actual desired))
  (t t t t t t))

(deftest ccl.bug#1330
    (string= (format nil "~:(a ~~) b~)") "A ~) B")
  t)

(deftest ccl.bug#1335
    (flet ((grad (hash x y z)
	     (declare (type fixnum hash)
		      (type double-float x y z))
	     (let* ((h (logand hash 15))
		    (u (if (< h 8) x y))
		    (v (cond ((< h 4)
			      y)
			     ((or (= h 12) (= h 14))
			      x)
			     (t z))))
	       (the
		double-float
		(+
		 (if (zerop (logand h 1)) u (- u))
		 (if (zerop (logand h 2)) v (- v)))))))
      (grad 226 0.14000000000000012D0 0.0D0 0.0D0))
  0.14000000000000012D0)

(deftest ccl.bug#1278
    (and (not (null (code-char #xfffe)))
	 (not (null (code-char #xffff))))
  t)

(deftest ccl.bug#1203
    (let ((p (make-pathname :directory "x")))
      (equalp (pathname-directory p) '(:absolute "x")))
  t)

(deftest ccl.bug#1388
    (minusp (coerce (- (/ (1+ (expt 2 278)) (expt 2 265))) 'short-float))
  t)

(deftest ccl.bug#1398
    (let ((a (make-array 2 :element-type '(complex double-float))))
      (setf (aref a 0) #c(1d0 0d0)
	    (aref a 1) #c(1d0 0d0))
      (= (aref a 0) (aref a 1)))
  t)

(deftest ccl.bug#1400
    (loop with (a b) = '(1) repeat 1 collect (list a b))
  ((1 nil)))

(deftest ccl.bug#1403
  (loop for nbits from (1+ (integer-length most-positive-fixnum)) to 80
     for bound = (ash 1 nbits)
     nconc (loop repeat 100 as num = (random bound)
              unless (eql num (read-from-string (princ-to-string num))) collect num))
  nil)

(deftest ccl.issue#74
    (flet ((junk (c)
	     (block b1
	       (if (and c nil)
		 (return-from b1
		   (ash (values 0 (list 1))
			(min 87 (case 0 (t c)))))
		 0))))
      (junk 0))
  0)

(deftest ccl.issue#23
    (let ((a (make-array 4 :element-type '(complex double-float)))
	  (b (make-array 4 :element-type '(complex double-float))))
      (dotimes (i 4)
	(setf (aref b i) (complex (* 1.0d0 i) (* 2.0d0 i))))
      (replace a b)
      (equalp a b))
  t)

(defun test-complex-keys-hash-table (x1 x2)
  (let ((ht1 (make-hash-table :test 'eql))
        (ht2 (make-hash-table :test 'eql))
        (val :foo)
        k1 v1 k2 v2)
    (setf (gethash x1 ht1) val
          (gethash x2 ht2) val)
    (maphash (lambda (k v) (setf k1 k v1 v)) ht1)
    (maphash (lambda (k v) (setf k2 k v2 v)) ht2)
    (values
     (equalp ht1 ht2)
     (eql k1 k2)
     ;;(eq k1 k2)
     (eql v1 v2))))

(deftest ccl.issue#134
    (let ((csf-keys-ht1 (make-hash-table :test 'eql)) ;complex-single-float
          (csf-keys-ht2 (make-hash-table :test 'eql))
          (cdf-keys-ht1 (make-hash-table :test 'eql)) ;complex-double-float
          (cdf-keys-ht2 (make-hash-table :test 'eql))
          (csf1 #c(1f0 -2f0))
          (csf2 #c(1f0 -2f0))
          (cdf1 #c(1d0 -2d0))
          (cdf2 #c(1d0 -2d0))
          (val :foo)
          k1 v1 k2 v2 k3 v3 k4 v4)
      (setf (gethash csf1 csf-keys-ht1) val
            (gethash csf2 csf-keys-ht2) val
            (gethash cdf1 cdf-keys-ht1) val
            (gethash cdf2 cdf-keys-ht2) val)
      (maphash (lambda (k v) (setf k1 k v1 v)) csf-keys-ht1)
      (maphash (lambda (k v) (setf k2 k v2 v)) csf-keys-ht2)
      (maphash (lambda (k v) (setf k3 k v3 v)) cdf-keys-ht1)
      (maphash (lambda (k v) (setf k4 k v4 v)) cdf-keys-ht2)
               (values (equalp csf-keys-ht1 csf-keys-ht2)
                       (eql k1 k2)
                       (eql v1 v2)
                       ;;
                       (equalp cdf-keys-ht1 cdf-keys-ht2)
                       (eql k3 k4)
                       (eql v3 v4)))
  t t t t t t)

(deftest ccl.issue#167
    (values
     (= (/ #C(-751132490354605/1925220047711698 30102855149/57025656074))
        #C(-587824275525576799626201439150548126508540663569005/649184300447915346652175104735572636950908622715613 -795332524938176444532866668598800193038885551652913/649184300447915346652175104735572636950908622715613)
        )
     (= (* 27642600875762413724933214567114845097636269322/124861921458285773590870637249488964684495255 1/2)
        13821300437881206862466607283557422548818134661/124861921458285773590870637249488964684495255))
  t t)

(deftest ccl.issue#176
    (values (= (+ 9223372036854775807/9223372036854775808 -9223372036854775808/9223372036854775807)
               -18446744073709551615/85070591730234615856620279821087277056))
  t)

(deftest cccl.issue#314
    (not (not (pprint-dispatch t nil)))
  t)
         
(deftest ccl.issue#336
    (values (= (ccl::truncate-no-rem 635171/100000 1/60 nil) 381))
  t)

(defun issue#446-arr-fieldi (i ar)
  (declare (optimize (speed 3)))
  (aref (the (simple-array (signed-byte 64) (10))
             ar)
        i))

(defun issue#446-update-arr-fieldi (i v ar)
  (declare (optimize (speed 3)))
  (progn (setf (aref ar i) v)
         ar))

(deftest ccl.issue#446
    (let ((ar (make-array 10 :element-type '(signed-byte 63) :initial-element 0)))
      (issue#446-update-arr-fieldi 0 #x-7FFFFFFE47AFEF96 ar)
      (values (= #x-7FFFFFFE47AFEF96 (issue#446-arr-fieldi 0 ar))))
  t)


(defun issue#473-aset (v a n)
  (declare (optimize (speed 3) (safety 0))
           (type (simple-array (signed-byte 64)) a)
           (type fixnum n))
  (setf (aref a n) v))

(deftest ccl.issue#473
    (values (signals-error (issue#473-aset -1 (make-array 10 :element-type '(signed-byte 64) :initial-element 0) 0)
                           error))
  nil)

;;; When calling random with a float as the limit, it was possible to
;;; get a value equal to the limit.  The value should always be less
;;; than the limit.
(deftest ccl.issue#342
    (let ((state (make-random-state #.(CCL::INITIALIZE-MRG31K3P-STATE
                                       267351351 1658092716 1369862252
                                       257820909 1071609802 1939985399))))
      (< (random 57.0f0 state) 57.0f0))
  t)

;;; The typep compiler macro was botching it when an array has a fill pointer
(deftest ccl.issue#135
    (flet ((no-compiler-macro (x)
             (declare (notinline typep))
             (typep x '(bit-vector 1)))
           (yes-compiler-macro (x)
             (typep x '(bit-vector 1))))
      (let ((a (make-array '(1) :element-type 'bit :fill-pointer 0)))
        (values
         (eq (no-compiler-macro a) t)
         (eq (yes-compiler-macro a) (no-compiler-macro a)))))
  t t)

;;; Incorrect acode rewriting.  While compiling the inner function
;;; FOO, we don't see that X is ultimately setq'ed outside the inner
;;; function, and therefore assumed that it was a fixnum.
(deftest ccl.issue#171
    (let ((x 0))
      (labels ((foo () (1+ x)))
        (let* ((v1 (foo))
               (v2 (setq x pi))
               (v3 (foo))
               (v4 (1+ x)))
          (values (= v1 1)
                  (= v2 pi)
                  (= v3 (1+ pi))
                  (= v4 (1+ pi))))))
  t t t t)

;;; acode-rewrite-ash wanted to use (%nx1-operator fixnum-ash) here
;;; but it can't (on x86 anyway, the shift count is masked to 6 bits)
(deftest ccl.issue#130
    (flet ((foo (p1 p2)
             (declare (optimize (safety 0))
                      (type (eql -1583694141057) p1)
                      (type (eql -78) p2))
             (ash p1 p2)))
      (foo -1583694141057 -78))
  -1)


;;; bad register targeting with 2D double-float arrays
(deftest ccl.issue#335
  (let ((a (make-array '(2 2) :element-type 'double-float))
        (b (make-array '(2 2) :element-type 'double-float)))
    (flet ((init (a b)
             (dotimes (i 4)
               (setf
                ;; 1 2 3 4
                (row-major-aref a i) (float (+ 1 i) 0d0)
                ;; 5 6 7 8
                (row-major-aref b i) (float (+ 5 i) 0d0))))
           (f1 (a b)
             (declare (type (array double-float (* *)) a b))
             (declare (optimize (speed 3) (safety 0)))
             (incf (aref a 0 0) (aref b 0 0)))
           (f1-simple (a b)
             (declare (type (simple-array double-float (* *)) a b))
             (declare (optimize (speed 3) (safety 0)))
             (incf (aref a 0 0) (aref b 0 0)))
           (f2 (a b)
             (declare (type (array double-float (* *)) a b))
             (declare (optimize (speed 3) (safety 0)))
             (loop for j from 0 to 0 do
               (loop for k from 0 to 0 do
                 (setf (aref a 0 j)
                       (aref b k j))))))
      (values (progn (init a b)
                     (f1 a b)
                     (eql 6.0d0 (aref a 0 0)))
              (progn (init a b)
                     (f1-simple a b)
                     (eql 6.0d0 (aref a 0 0)))
              (handler-case (progn (init a b)
                                   (f2 a b)
                                   (eql (aref a 0 0) (aref b 0 0)))
                (ccl::invalid-memory-access () :invalid-memory-access)))))
  t t t)

(deftest ccl.bitvector-reader
  (let ((failures '())
        (test-cases '(("#* foo" t #* " foo")
                      ("#0* foo" t #* " foo")
                      ("#*101 foo" t #*101 " foo")
                      ("#5*101 foo" t #*10111 " foo")
                      ("#5*100 foo" t #*10000 " foo")
                      ("#10* foo" t :ERROR " foo")
                      ("#3*1111 foo" t :ERROR " foo")
                      ("#*|hello there| foo" t :ERROR " foo")
                      ("#*|101| foo" t :ERROR " foo")
                      ("#*\\101 foo" t :ERROR " foo")
                      ("#*" t #* NIL)
                      ("#10*1" t #*1111111111 NIL)
                      ("#*111 foo" nil #*111 "foo"))))
    (dolist (wanted test-cases)
      (let* ((s (car wanted))
             (p (cadr wanted))
             (got (list* s p
                         (with-input-from-string (s s)
                           (list
                            (handler-case
                                (funcall (if p
                                           'read-preserving-whitespace
                                           'read)
                                         s)
                              (error ()
                                :error))
                            (read-line s nil nil))))))
        (unless (equalp got wanted)
          (push (format nil "~&~@<Test ~S / ~S: got ~S, wanted ~S~:@>~%"
                        (car wanted) (cadr wanted) (cddr got) (cddr wanted))
                failures))))
    (values (null failures) failures))
  t nil)

(deftest ccl.constidx-csf-vector
    (eval '(let ((a (make-array 4 :element-type '(complex single-float))))
            (setf (aref a 0) #c(1.0f0 2.0f0))
            (aref a 0)))
  #c(1.0f0 2.0f0))

;;; GitHub issue #664
(deftest ccl.issue#664
    (eval '(let* ((d (make-array 5 :initial-contents '(1 2 3 4 5)))
                  (a (make-array 3 :displaced-to d :displaced-index-offset 1))
                  (f (make-array 5 :element-type 'fixnum
                                   :initial-contents '(1 2 3 4 5)))
                  (b (make-array 3 :element-type 'fixnum :displaced-to f
                                   :displaced-index-offset 1)))
            (setf (aref a 0) -1 (aref b 0) -1)
            (list (coerce a 'list) (coerce d 'list)
                  (coerce b 'list) (coerce f 'list))))
  ((-1 3 4) (1 -1 3 4 5) (-1 3 4) (1 -1 3 4 5)))

;;; GitHub issue #530
(deftest sharpsign-dot.values.multiple
  (let ((*read-eval* t))
    (read-from-string "#.(values 1 2 3)"))
  1 16)
(deftest sharpsign-dot.values.none
  (let ((*read-eval* t))
    (read-from-string "#.(values) 12"))
  12 13)

;;; Check the complex-float +/-/* operations in such a way that the
;;; specialized vinsns are exercised.  The inputs are selected such that
;;; results are exact for both plain and fused-multiply (as used on arm64)
;;; implementations.
(deftest ccl.complex-double-float-add
    (funcall (test-compile '(lambda (a b)
                             (declare (type (complex double-float) a b)
                                      (optimize (speed 3) (safety 0)))
                             (+ a b)))
             #c(1.5d0 2.25d0) #c(3.0d0 -0.5d0))
  #c(4.5d0 1.75d0))

(deftest ccl.complex-double-float-subtract
    (funcall (test-compile '(lambda (a b)
                             (declare (type (complex double-float) a b)
                                      (optimize (speed 3) (safety 0)))
                             (- a b)))
             #c(1.5d0 2.25d0) #c(3.0d0 -0.5d0))
  #c(-1.5d0 2.75d0))

(deftest ccl.complex-double-float-multiply
    (let ((f (test-compile '(lambda (a b)
                             (declare (type (complex double-float) a b)
                                      (optimize (speed 3) (safety 0)))
                             (* a b)))))
      (list (funcall f #c(1.0d0 2.0d0) #c(3.0d0 4.0d0))
            (funcall f #c(0.0d0 1.0d0) #c(0.0d0 1.0d0))))
  (#c(-5.0d0 10.0d0) #c(-1.0d0 0.0d0)))

(deftest ccl.complex-single-float-add
    (funcall (test-compile '(lambda (a b)
                             (declare (type (complex single-float) a b)
                                      (optimize (speed 3) (safety 0)))
                             (+ a b)))
             #c(1.5f0 2.25f0) #c(3.0f0 -0.5f0))
  #c(4.5f0 1.75f0))

(deftest ccl.complex-single-float-subtract
    (funcall (test-compile '(lambda (a b)
                             (declare (type (complex single-float) a b)
                                      (optimize (speed 3) (safety 0)))
                             (- a b)))
             #c(1.5f0 2.25f0) #c(3.0f0 -0.5f0))
  #c(-1.5f0 2.75f0))

(deftest ccl.complex-single-float-multiply
    (let ((f (test-compile '(lambda (a b)
                             (declare (type (complex single-float) a b)
                                      (optimize (speed 3) (safety 0)))
                             (* a b)))))
      (list (funcall f #c(1.0f0 2.0f0) #c(3.0f0 4.0f0))
            (funcall f #c(0.0f0 1.0f0) #c(0.0f0 1.0f0))))
  (#c(-5.0f0 10.0f0) #c(-1.0f0 0.0f0)))

;;; The by loop keyword value is supposed to be a positive number.
;;; We only catch constant by values.
;;; See https://github.com/Clozure/ccl/issues/300
(deftest ccl.loop-by.1
  (signals-error
   (loop for i below 10 for j by 0 collect (list i j))
   program-error)
  t)

(deftest ccl.loop-by.2
  (signals-error
   (loop for i below 10 for j by -1 collect (list i j))
   program-error)
  t)

;;; The 2-d/3-d aref/aset open-coders can compute the row-major index
;;; at compile time when the subscripts are constants and the declared
;;; dimensions are known.  That must not lose a displaced array's
;;; offset.  See https://github.com/Clozure/ccl/issues/547 and
;;; https://github.com/Clozure/ccl/pull/648
(defun ccl.constidx-displaced-arrays ()
  (let* ((base (make-array 40 :element-type '(unsigned-byte 8)))
         (d2 (make-array '(2 3) :element-type '(unsigned-byte 8)
                                :displaced-to base :displaced-index-offset 5))
         (d3 (make-array '(2 3 4) :element-type '(unsigned-byte 8)
                                  :displaced-to base :displaced-index-offset 5)))
    (dotimes (i 40) (setf (aref base i) i))
    (values base d2 d3)))

(deftest ccl.constidx-displaced-aref
    (multiple-value-bind (base d2 d3) (ccl.constidx-displaced-arrays)
      (declare (ignore base))
      (loop for safety in '(0 1)
            collect (funcall (test-compile
                              `(lambda (a)
                                 (declare (optimize (speed 3) (safety ,safety))
                                          (type (array (unsigned-byte 8) (2 3)) a))
                                 (aref a 1 2)))
                             d2)
            collect (funcall (test-compile
                              `(lambda (a)
                                 (declare (optimize (speed 3) (safety ,safety))
                                          (type (array (unsigned-byte 8) (2 3 4)) a))
                                 (aref a 1 2 3)))
                             d3)))
  (10 28 10 28))

(deftest ccl.constidx-displaced-aset
    (loop for safety in '(0 1)
          collect (multiple-value-bind (base d2) (ccl.constidx-displaced-arrays)
                    (funcall (test-compile
                              `(lambda (a)
                                 (declare (optimize (speed 3) (safety ,safety))
                                          (type (array (unsigned-byte 8) (2 3)) a))
                                 (setf (aref a 1 2) 99)))
                             d2)
                    (position 99 base))
          collect (multiple-value-bind (base d2 d3) (ccl.constidx-displaced-arrays)
                    (declare (ignore d2))
                    (funcall (test-compile
                              `(lambda (a)
                                 (declare (optimize (speed 3) (safety ,safety))
                                          (type (array (unsigned-byte 8) (2 3 4)) a))
                                 (setf (aref a 1 2 3) 99)))
                             d3)
                    (position 99 base)))
  (10 28 10 28))

;;; A partially-specified third dimension used to make the compiler
;;; signal an error on arm64 and 32-bit ARM.
(deftest ccl.constidx-aref3-unknown-dim2
    (funcall (test-compile
              '(lambda (a)
                (declare (optimize (speed 3) (safety 0))
                         (type (simple-array t (2 3 *)) a))
                (aref a 0 0 0)))
             (make-array '(2 3 4) :initial-element 7))
  7)

;;; Declared dimensions must not remove the bounds check on constant
;;; subscripts unless we're compiling at safety 0.
(deftest ccl.constidx-bounds-check
    (flet ((out-of-bounds-p (type form dims)
             (handler-case
                 (progn
                   (funcall (test-compile `(lambda (a)
                                             (declare (optimize (safety 1))
                                                      (type ,type a))
                                             ,form))
                            (make-array dims :initial-element 0))
                   nil)
               (error () t))))
      (list (out-of-bounds-p '(simple-array t (3 3)) '(aref a 2 2) '(2 2))
            (out-of-bounds-p '(simple-array t (3 3 3)) '(aref a 2 2 2) '(2 2 2))))
  (t t))

;;; When the value of a 2-d/3-d aref is ignored, the array and
;;; subscript forms are still evaluated, but only once.
(deftest ccl.ignored-aref-subscripts
    (list (funcall (test-compile
                    '(lambda (a)
                      (declare (type (simple-array t (4 4)) a))
                      (let ((n 0))
                        (aref a (incf n) 0)
                        n)))
                   (make-array '(4 4)))
          (funcall (test-compile
                    '(lambda (a)
                      (declare (type (simple-array t (4 4 4)) a))
                      (let ((n 0))
                        (aref a (incf n) 0 0)
                        n)))
                   (make-array '(4 4 4))))
  (1 1))

;;; A LET, or a lambda applied to arguments, that binds an unboxed value
;;; must leave the nfp depth as it found it.  Otherwise a value that an
;;; enclosing form saved on the nfp is reloaded from the wrong slot, and
;;; these returned 2000.0 (on x86-64 for the LET, and on ARM32 and arm64
;;; for the lambda).
(deftest ccl.let-rebinds-nfp-depth
    (funcall (test-compile
              '(lambda ()
                 (+ 255e0 (the single-float
                               (let ((foo (the single-float (+ 1000e0 (random 1))))
                                     (bar 0))
                                 (declare (ignore bar))
                                 foo))))))
  1255.0)

;;; The lambda needs a non-required parameter, or it's turned into a LET.
(deftest ccl.lambda-bind-rebinds-nfp-depth
    (funcall (test-compile
              '(lambda ()
                 (+ (the single-float (+ 255e0 (random 1)))
                    (the single-float ((lambda (foo &optional (bar 0))
                                         (declare (ignore bar))
                                         foo)
                                       (the single-float (+ 1000e0 (random 1)))))))))
  1255.0)

;;; FILE-POSITION on an input stream whose elements are wider than an
;;; octet must count elements, not octets, after the buffer refills.
;;; It used to jump back (to 65, for (UNSIGNED-BYTE 32)) after the
;;; first refill.  (ccl#181)  32-bit lisps can't open an
;;; (UNSIGNED-BYTE 64) stream (ccl#246).
(deftest ccl.file-position-wide-elements
    (loop for size in '(8 16 32 #+64-bit-target 64)
          for type = `(unsigned-byte ,size)
          for n = 20000
          nconc (progn
                  (with-open-file (out "temp.dat" :direction :output
                                       :if-exists :supersede
                                       :element-type type)
                    (dotimes (i n)
                      (write-byte (ldb (byte size 0) i) out)))
                  (with-open-file (in "temp.dat" :element-type type)
                    (loop for i below n
                          for pos = (file-position in)
                          for byte = (read-byte in)
                          unless (and (eql pos i)
                                      (eql byte (ldb (byte size 0) i)))
                            return (list (list size i pos byte))))))
  nil)

;;; A simple-vector of 520 elements is 4176 bytes.  On arm64, a fixed-size
;;; allocation over 4095 bytes moved allocptr with two immediate subs, and
;;; the alloc trap decodes only the last one, so a trap sized the object
;;; from its low 12 bits.  The GC then found a corrupt header and the lisp
;;; went into the kernel debugger.  Each vector is checked when it is made
;;; and again 63 allocations later.
(deftest ccl.large-fixed-vector-allocation
    (let ((make (test-compile
                 `(lambda (x) (vector ,@(loop repeat 520 collect '(car x))))))
          (ring (make-array 64 :initial-element nil)))
      (flet ((ok (v tag)
               (and (simple-vector-p v)
                    (= (length v) 520)
                    (every (lambda (e) (eql e tag)) v))))
        (dotimes (i 20000)
          (let ((v (funcall make (list i)))
                (old (svref ring (mod (1+ i) 64))))
            (unless (ok v i)
              (return (list :new i)))
            (setf (svref ring (mod i 64)) (cons i v))
            (when (and old (not (ok (cdr old) (car old))))
              (return (list :old (car old) :at i)))
            (when (zerop (mod i 5000))
              (ccl:gc))))))
  nil)

;;; DELETE :from-end on a vector with a fill pointer read index -1 when
;;; nothing was deleted and the range started at 0.
(deftest ccl.issue#661
    (flet ((del (item contents &rest args)
             (let ((v (make-array (+ (length contents) 2)
                                  :fill-pointer (length contents)
                                  :initial-contents (append contents '(9 9)))))
               (coerce (apply #'delete item v :from-end t args) 'list))))
      (values (del 1 '(0 0 0 0 0))
              (del 1 '())
              (del 1 '(0 2 3) :count 1)
              (del 1 '(0 2 3) :end 0)
              (del 1 '(0 1 2 1 3) :count 1)
              (del 1 '(1 0 1))))
  (0 0 0 0 0) nil (0 2 3) (0 2 3) (0 1 2 3) (0))

;;; GitHub issue #665
(deftest ccl.issue#665
    (list (substitute-if-not 1 'consp '(1 2) :key nil)
          (substitute-if 1 'consp '(1 2) :key nil)
          (substitute 1 'consp '(1 2) :key nil)
          (substitute 1 2 #(1 2) :key nil)
          (nsubstitute-if-not 1 'consp (list 1 2) :key nil)
          (nsubstitute-if 1 'consp (list 1 2) :key nil)
          (nsubstitute 1 'consp (list 1 2) :key nil)
          (coerce (nsubstitute 1 2 (vector 1 2) :key nil) 'list)
          (rassoc 1 '((a . 1)) :key nil))
  ((1 1) (1 2) (1 2) #(1 1) (1 1) (1 2) (1 2) (1 1) (a . 1)))

(deftest ccl.issue#665-2
    (funcall (test-compile
              '(lambda (k)
                (list (remove-if-not 'zerop '(0 1 0) :key nil)
                      (remove-if 'zerop '(0 1 0) :key k)
                      (find 2 '(0 1 2) :key k)
                      (find 2 #(0 1 2) :key k)
                      (find-if 'plusp '(0 1 2) :key k)
                      (position 2 '(0 1 2) :key k)
                      (position 2 #(0 1 2) :key k)
                      (position-if 'plusp '(0 1 2) :key k))))
             nil)
  ((0 0) (1) 2 2 1 2 2 1))

;;; The compiler macros for FIND, POSITION, and REMOVE-IF open-code
;;; some calls as loops.  The argument forms must still be evaluated
;;; exactly once, left to right, and a NIL :KEY means no key.  The old
;;; expansions put the :KEY and predicate forms (and POSITION's vector
;;; form) inside the loop, and funcalled a NIL key.

;;; The :KEY form is evaluated once, not once per element.
(deftest ccl.sequence-transform.1
    (let* ((calls 0)
           (f (test-compile
               '(lambda (l k) (find 'c (the list l) :key (funcall k))))))
      (values (funcall f '((a) (b) (c) (d))
                       (lambda () (incf calls) #'car))
              calls))
  (c) 1)

;;; The predicate form is evaluated once, not once per element.
(deftest ccl.sequence-transform.2
    (let ((f (test-compile
              '(lambda (preds l)
                (values (remove-if (pop preds) (the list l))
                        (length preds))))))
      (funcall f (list #'evenp #'oddp #'oddp #'oddp) '(1 2 3 4)))
  (1 3) 3)

;;; POSITION's vector form is evaluated once, not once per element.
(deftest ccl.sequence-transform.3
    (let ((f (test-compile
              '(lambda (vs)
                (values (position 3 (the simple-vector (pop vs)))
                        (length vs))))))
      (funcall f (list (vector 0 1 2 3) (vector 9 9 9 9) (vector 9 9 9 9)
                       (vector 9 9 9 9) (vector 9 9 9 9))))
  3 4)

;;; The :KEY form is evaluated even when the sequence is empty.
(deftest ccl.sequence-transform.4
    (let* ((calls 0)
           (f (test-compile
               '(lambda (l k) (find 'x (the list l) :key (funcall k))))))
      (values (funcall f '() (lambda () (incf calls) #'car))
              calls))
  nil 1)

;;; A :KEY that is NIL at run time means no key.
(deftest ccl.sequence-transform.5
    (let ((f (test-compile
              '(lambda (l &key key) (position 2 (the list l) :key key)))))
      (values (funcall f '(1 2 3))
              (funcall f '(1 2 3) :key #'1+)))
  1 0)

;;; A literal :KEY NIL means no key (GitHub issue #665).
(deftest ccl.sequence-transform.6
    (funcall (test-compile
              '(lambda () (remove-if-not 'zerop '(0 0 0) :key nil))))
  (0 0 0))

;;; FILL and MAKE-ARRAY :INITIAL-ELEMENT on sub-word specialized
;;; vectors replicate the element across a machine word.  On ARM and
;;; arm64, the sign bits of a negative element leaked into the other
;;; elements of the word: filling a (signed-byte 16) vector with -2
;;; gave #(-2 -1 -1 -1 -2 -1 -1 -1).  (GitHub issue #676)
(defparameter *issue-676-cases*
  '(((signed-byte 8) -128 -2 -1 0 1 127)
    ((unsigned-byte 8) 0 1 #x80 #xff)
    ((signed-byte 16) -32768 -11286 -1 0 1 32767)
    ((unsigned-byte 16) 0 1 #x8000 #xffff)
    ((signed-byte 32) #x-80000000 -11286 -1 0 1 #x7fffffff)
    ((unsigned-byte 32) 0 1 #x80000000 #xffffffff)
    ((signed-byte 64) -11286 -1 0 1)
    (fixnum -11286 -1 0 1)
    (bit 0 1)))

(defun issue-676-failures (make)
  (let ((failures ()))
    (dolist (case *issue-676-cases* (nreverse failures))
      (destructuring-bind (type &rest values) case
        (dolist (value values)
          (dolist (n '(1 2 3 7 8 9 15 16 17 65))
            (let ((v (funcall make n type value)))
              (unless (every (lambda (x) (eql x value)) v)
                (push (list type value n) failures)))))))))

(deftest ccl.issue#676.fill
    (issue-676-failures (lambda (n type value)
                          (fill (make-array n :element-type type) value)))
  nil)

(deftest ccl.issue#676.initial-element
    (issue-676-failures (lambda (n type value)
                          (make-array n :element-type type
                                        :initial-element value)))
  nil)

;;; On arm64, LOGAND with a constant 0 that the compiler learned
;;; about through a LET binding (rather than a literal, which is
;;; folded earlier) took the clear-a-bit-run path, which only
;;; cleared the tag bits and so returned the other argument
;;; unchanged.  (GitHub issue #677)
(deftest ccl.issue#677.stassats
    (funcall (test-compile '(lambda ()
                             (let ((w 0)
                                   (v 0))
                               (logand v (lognot w))))))
  0)

(deftest ccl.issue#677
    (let ((f1 (test-compile '(lambda (x) (let ((z 0)) (logand x z)))))
          (f2 (test-compile '(lambda (x) (let ((z 0)) (logand z x))))))
      (loop for x in (list 0 1 -1 12345 most-positive-fixnum
                           most-negative-fixnum (expt 2 70))
            collect (list (funcall f1 x) (funcall f2 x))))
  ((0 0) (0 0) (0 0) (0 0) (0 0) (0 0) (0 0)))

;;; Inline LOGAND with a constant fixnum mask picks its code by the
;;; shape of the mask: a run of ones at the bottom (2^k-1), a run of
;;; ones at the top (-2^k), some other encodable bit pattern, or one
;;; that has to be loaded into a register.  Try all of these, with the
;;; constant on either side, against fixnums and bignums.
(defun logand-constant-mask-failures ()
  (let ((masks (append (loop for k from 0 below (integer-length
                                                 most-positive-fixnum)
                             collect (1- (ash 1 k))
                             collect (- (ash 1 k)))
                       (list most-positive-fixnum most-negative-fixnum
                             5 -3 #x5555 -12345 #xff00)))
        (xs (list 0 1 -1 7 -8 12345 -12345
                  most-positive-fixnum most-negative-fixnum
                  (expt 2 70) (- (expt 2 70))))
        (failures ()))
    (dolist (m masks (nreverse failures))
      (let ((f1 (test-compile `(lambda (x) (let ((m ,m)) (logand x m)))))
            (f2 (test-compile `(lambda (x) (let ((m ,m)) (logand m x))))))
        (dolist (x xs)
          (let ((want (logand x m)))
            (unless (and (eql (funcall f1 x) want)
                         (eql (funcall f2 x) want))
              (push (list m x) failures))))))))

(deftest ccl.issue#677.masks
    (logand-constant-mask-failures)
  nil)

;;; When a lambda's required parameter was bound to a lexical
;;; variable that a later argument SETQs, the compiler replaced the
;;; parameter with the variable and so saw the new value.  It decided
;;; that the variable hadn't been assigned only after it had already
;;; processed all the arguments.  (GitHub issue #678)
(deftest ccl.issue#678.stassats
    (funcall (test-compile '(lambda (in15 in16)
                             (labels ((f0 (a1 rs3) (values a1 rs3)))
                               (declare (inline f0))
                               (f0 in16 (setq in16 in15)))))
             65534 1)
  1 65534)

(deftest ccl.issue#678
    (funcall (test-compile '(lambda (x y)
                             ((lambda (a b c) (list a b c))
                              y (setq y x) y)))
             1 2)
  (2 1 1))

;;; On x86, when a LET (or other lexical binding form) used as a
;;; branch test ended in a constant, the compiler replaced the
;;; constant load with a vstack discard and a jump, but didn't
;;; update its compile-time model of the vstack.  Stack variables
;;; bound later were then accessed at the wrong frame offset.
;;; (GitHub issue #679)
(deftest ccl.issue#679.stassats
    (funcall
     (test-compile '(lambda ()
                     (labels ((f1 (a11)
                                (if (if (let (v34) t)
                                      0
                                      (multiple-value-bind (r36) (a14)))
                                  (check-type a11 integer))))
                       (f1 200)))
                   :hide-warnings t))
  nil)

(deftest ccl.issue#679
    (funcall
     (test-compile '(lambda (x f)
                     (if (if (funcall f) 0 (let ((r (funcall f))) r nil))
                       (let ((z x))
                         (when (funcall f) (setq z (list z)))
                         z))))
     1 (constantly t))
  (1))

;;; On arm64, using an unboxed float local as a branch test
;;; compared rnil with itself, so the float always looked like NIL.
;;; (GitHub issue #685)
(deftest ccl.issue#685.stassats
    (funcall
     (test-compile '(lambda (in16)
                     (let ((u12 (if in16 1.0 2.0)))
                       (if u12 128))))
     t)
  128)

(deftest ccl.issue#685
    (let ((fn (test-compile '(lambda (x)
                              (let ((d (if x 1d0 2d0)))
                                (list (if d :yes :no) (not d)))))))
      (list (funcall fn t) (funcall fn nil)))
  ((:yes nil) (:yes nil)))

;;; On arm64, storing 0.0f0 or #\Nul into a bit vector stored 0
;;; instead of signalling a type error: both are words below the
;;; fixnum 1, and the store compared the word instead of masking it.
(deftest ccl.bit-vector-store-non-bit
    (flet ((try (fn x)
             (let ((v (make-array 1 :element-type 'bit :initial-element 1)))
               (list (handler-case (progn (funcall fn v x) :stored)
                       (type-error () :type-error))
                     (sbit v 0)))))
      (let ((generic (test-compile '(lambda (v x) (setf (aref v 0) x))))
            (declared (test-compile '(lambda (v x)
                                      (declare (simple-bit-vector v))
                                      (setf (sbit v 0) x)))))
        (list (try generic 0.0f0) (try generic (code-char 0))
              (try declared 0.0f0) (try declared (code-char 0)))))
  ((:type-error 1) (:type-error 1) (:type-error 1) (:type-error 1)))

;;; scale-float with the FPU overflow trap disabled shouldn't signal overflow,
;;; should return the appropriate infinity.  (Clozure/ccl f3d4e8a3)

(defmacro ccl.with-overflow-trap (state &body body)
  `(let ((old (ccl:get-fpu-mode :overflow)))
     (unwind-protect
          (progn (ccl:set-fpu-mode :overflow ,state) ,@body)
       (ccl:set-fpu-mode :overflow old))))

(defun ccl.infinity (float-type sign)
  ;; The infinity that the hardware produces; (* x 2) of the largest float.
  (declare (notinline *))
  (ccl.with-overflow-trap nil
    (let ((big (ecase float-type
                 (double-float most-positive-double-float)
                 (single-float most-positive-single-float))))
      (* (* sign big) 2))))

(deftest ccl.scale-float.overflow-masked
    (ccl.with-overflow-trap nil
      (let ((+d (ccl.infinity 'double-float 1)) (-d (ccl.infinity 'double-float -1))
            (+s (ccl.infinity 'single-float 1)) (-s (ccl.infinity 'single-float -1)))
        (list (eql +d (scale-float 1d0 5000))
              (eql -d (scale-float -1d0 5000))
              (eql +d (scale-float 1d300 100))
              (eql +s (scale-float 1f0 500))
              (eql -s (scale-float -2f0 500))
              (eql +s (scale-float 1f30 100))
              ;; an infinity stays as it is
              (eql +d (scale-float +d 10))
              (eql -s (scale-float -s 10)))))
  (t t t t t t t t))

(deftest ccl.scale-float.overflow-trapped
    (ccl.with-overflow-trap t
      (list (handler-case (scale-float 1d0 5000) (floating-point-overflow () :overflow))
            (handler-case (scale-float 1f0 500) (floating-point-overflow () :overflow))
            (scale-float 1d0 10)))
  (:overflow :overflow 1024d0))

;;; A byte order mark written before the first character of a UTF-32 or UTF-16
;;; stream must be the same BOM that writing a string produces.
;;; (Clozure/ccl e6f3bd2e)
(deftest ccl.byte-order-mark.write-char-first
    (flet ((first-bytes-written (external-format writer count)
             (let ((path "temp.dat"))
               (unwind-protect
                    (progn
                      (with-open-file (f path :direction :output :if-exists :supersede
                                         :external-format external-format)
                        (funcall writer f))
                      (with-open-file (f path :element-type '(unsigned-byte 8))
                        (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
                          (read-sequence bytes f)
                          (coerce bytes 'list))))
                 (ignore-errors (delete-file path))))))
      (loop for (format size) in '((:utf-32 4) (:utf-16 2))
            collect (equal (first-bytes-written format (lambda (s) (write-char #\a s)) size)
                           (first-bytes-written format (lambda (s) (write-string "a" s)) size))))
  (t t))

;;; *lisp-system-pointer-functions* is a list of functions, with no duplicates.
;;; (Clozure/ccl e6f3bd2e)
(deftest ccl.lisp-system-pointer-functions.are-functions
    (let ((l ccl::*lisp-system-pointer-functions*))
      (and (every #'functionp l)
           (= (length l) (length (remove-duplicates l)))))
  t)

;;; The lisp kernel's printer (used by the kernel debugger) prints 64-bit
;;; bignums correctly.  (Clozure/ccl a766aa6a, 7de6e4dd)
#+x8664-target
(deftest ccl.kernel-printer.bignums
    (let ((printer (ccl::foreign-symbol-address "print_lisp_object")))
      (when printer
        (loop for n in (list (ash 1 60) (+ (ash 1 62) #x123456789) (- (ash 1 63) 5)
                             (- -1 (ash 1 60)) (- (ash 1 62)) (- (ash 1 63))
                             (ash 1 63) (+ (ash 1 63) #x0102030405060708) (1- (ash 1 64)))
          for text = (ccl::%get-cstring
                      (ccl::ff-call printer :unsigned-doubleword (ldb (byte 64 0) (ccl::%address-of n)) :address))
          unless (equal text (prin1-to-string n))
          collect (list n text))))
  nil)

;;; RECORD-LENGTH accepts a field reference, including one through nested
;;; records, and returns the size of the field's type.  (Clozure/ccl b4a7254b)
(deftest ccl.record-length.field-refs
    (list (= (ccl::record-length :sockaddr_in.sin_addr) (ccl::record-length :in_addr))
          (= (ccl::record-length :tm.tm_sec) (ccl::record-length :int))
          ;; nested records
          #-(or windows-target solaris-target) (= (ccl::record-length :sockaddr_in.sin_addr.s_addr) 4)
          ;; library/sockets.lisp uses this one
          #-windows-target
          (= (ccl::record-length :sockaddr_un.sun_path)
             (let ((field-type (nth-value 1 (ccl::get-field-offset :sockaddr_un.sun_path))))
               (eval `(ccl::record-length ,field-type)))))
  (t t  #-(or windows-target solaris-target) t #-windows-target t))

;;; A callback gets a 16-byte record when only one integer argument
;;; register is left.  On arm64 (AAPCS64 rule C.11) the caller puts the
;;; whole record on the stack and leaves x7 unused, so the callback must
;;; read the record, and every argument after it, from the stack.
(ccl:def-foreign-type nil
    (:struct :ccl-test-pair16
      (:lo (:unsigned 64))
      (:hi (:unsigned 64))))

(defvar *ccl-test-pair16-args* nil)

(ccl:defcallback ccl-test-pair16-callback
    (:signed-doubleword a0 :signed-doubleword a1 :signed-doubleword a2
     :signed-doubleword a3 :signed-doubleword a4 :signed-doubleword a5
     :signed-doubleword a6 (:struct :ccl-test-pair16) p
     :signed-doubleword a7 :void)
  (setq *ccl-test-pair16-args*
        (list a0 a1 a2 a3 a4 a5 a6
              (ccl:pref p :ccl-test-pair16.lo)
              (ccl:pref p :ccl-test-pair16.hi)
              a7)))

(deftest ccl.callback.record-arg-after-seven-integers
    (ccl:rlet ((p :ccl-test-pair16 :lo #x1111111111111111 :hi #x2222222222222222))
      (setq *ccl-test-pair16-args* nil)
      (ccl:ff-call ccl-test-pair16-callback
                   :signed-doubleword 1 :signed-doubleword 2 :signed-doubleword 3
                   :signed-doubleword 4 :signed-doubleword 5 :signed-doubleword 6
                   :signed-doubleword 7 (:struct :ccl-test-pair16) p
                   :signed-doubleword 8 :void)
      *ccl-test-pair16-args*)
  (1 2 3 4 5 6 7 #x1111111111111111 #x2222222222222222 8))

;;; A callback gets nine double-floats and then an integer.  On arm64
;;; the ninth double goes on the stack and the integer goes in x0, so
;;; the callback must read the ninth double from the stack.
(defvar *ccl-test-nine-doubles-args* nil)

(ccl:defcallback ccl-test-nine-doubles-callback
    (:double-float d0 :double-float d1 :double-float d2 :double-float d3
     :double-float d4 :double-float d5 :double-float d6 :double-float d7
     :double-float d8 :signed-doubleword i :void)
  (setq *ccl-test-nine-doubles-args* (list d0 d1 d2 d3 d4 d5 d6 d7 d8 i)))

(deftest ccl.callback.integer-after-nine-doubles
    (progn
      (setq *ccl-test-nine-doubles-args* nil)
      (ccl:ff-call ccl-test-nine-doubles-callback
                   :double-float 1d0 :double-float 2d0 :double-float 3d0
                   :double-float 4d0 :double-float 5d0 :double-float 6d0
                   :double-float 7d0 :double-float 8d0 :double-float 9d0
                   :signed-doubleword 10 :void)
      *ccl-test-nine-doubles-args*)
  (1d0 2d0 3d0 4d0 5d0 6d0 7d0 8d0 9d0 10))

;;; AREF and (SETF AREF) of 2D and 3D simple arrays of complex floats compile
;;; in safe code, and passing the wrong kind of array signals a TYPE-ERROR that
;;; names the declared type. (Clozure/ccl 5f0c99cc)
(deftest ccl.aref.complex-float-2d-3d
    (loop for element-type in '((complex single-float) (complex double-float))
          for value in '(#c(1f0 2f0) #c(1d0 2d0))
          nconc (loop for rank in '(2 3)
                      for indices = (make-list rank :initial-element 1)
                      for type = `(simple-array ,element-type ,(make-list rank :initial-element '*))
                      for reader = (compile nil `(lambda (a)
                                                   (declare (optimize (safety 1)) (type ,type a))
                                                   (aref a ,@indices)))
                      for writer = (compile nil `(lambda (a v)
                                                   (declare (optimize (safety 1)) (type ,type a))
                                                   (setf (aref a ,@indices) v)))
                      for array = (make-array (make-list rank :initial-element 2)
                                              :element-type element-type)
                      do (funcall writer array value)
                      collect (and (eql (funcall reader array) value)
                                   (eql (apply #'aref array indices) value)
                                   (handler-case (progn (funcall reader (make-array (make-list rank :initial-element 2)))
                                                        :no-error)
                                     (type-error (c) (equal (type-error-expected-type c) type))))))
  (t t t t))

;;; Redefining a constant whose old and new values are different NaNs should obey
;;; *cerror-on-constant-redefinition*. (Clozure/ccl be9883b3)
(deftest ccl.define-constant.nan
    (let ((nan1 (ccl::double-float-from-bits #x7ff80000 0))
          (nan2 (ccl::double-float-from-bits #xfff80000 0))
          (sym1 (gensym))
          (sym2 (gensym)))
      (ccl::define-constant sym1 nan1)
      (ccl::define-constant sym2 nan1)
      (list
       ;; nil: redefines it without an error.
       (let ((ccl::*cerror-on-constant-redefinition* nil))
         (handler-case
             (progn (ccl::define-constant sym1 nan2)
                    (eq (symbol-value sym1) nan2))
           (error (c) (type-of c))))
       ;; true: signals a continuable error, and continuing redefines it.
       (let ((ccl::*cerror-on-constant-redefinition* t)
             (continued nil))
         (block cerror
           (handler-bind ((error (lambda (c)
                                   (let ((redefine
                                          (find-if (lambda (r)
                                                     (and (eq (restart-name r) 'continue)
                                                          (search (format nil "Redefine ~S to have new value" sym2)
                                                                  (princ-to-string r))))
                                                   (compute-restarts c))))
                                     (if redefine
                                       (progn (setq continued t) (invoke-restart redefine))
                                       (return-from cerror (type-of c)))))))
             (ccl::define-constant sym2 nan2)
             (if continued
               (eq (symbol-value sym2) nan2)
               :no-error))))))
  (t t))

;;; With static space above the dynamic heap, the EGC did not forward the
;;; data of a tenured population that had once been empty, and the data
;;; then pointed into free space.  A child lisp asks for relocated static
;;; space.  Where static space is not above the heap (the port does not
;;; relocate it, or puts it below the heap), the child prints :SKIP and
;;; the test passes, so it fails only where the defect can occur.  The
;;; result depends on where objects land, so the child tries 100
;;; populations in compiled code.
(deftest ccl.population-data-forwarded-with-static-space-above-heap
    (let* ((forms "(unless (> (ccl::%address-of nil)
                              (ccl::%address-of (cons nil nil)))
                     (prin1 :skip)
                     (quit 0))
                   (egc t)
                   (defvar *junk* nil)
                   (defun egc-once ()
                     (let ((n (ccl::%get-gc-count)))
                       (loop while (= n (ccl::%get-gc-count))
                             do (setq *junk* (make-list 100)))))
                   (defun trial (n)
                     (let ((keep (make-string 8))
                           (pops (loop repeat n collect (make-population))))
                       (gc)
                       (egc-once)
                       (setq *junk* (make-list 1000))
                       (setq *junk* nil)
                       (dolist (p pops)
                         (setf (population-contents p) (list keep)))
                       (egc-once)
                       (egc-once)
                       (gc)
                       (count-if-not (lambda (p)
                                       (equal (population-contents p)
                                              (list keep)))
                                     pops)))
                   (prin1 (if (loop repeat 5 always (zerop (trial 20)))
                            :ok
                            :bad))
                   (quit 0)")
           (file "temp-population.lsp")
           (stdin "temp-stdin.dat")
           (p (progn
                (with-open-file (s file :direction :output
                                        :if-exists :supersede)
                  (write-string forms s))
                (close (open stdin :direction :output :if-exists :supersede))
                (ccl:run-program (ccl::kernel-path)
                                 (list "-I" ccl::*heap-image-name* "-n" "-b"
                                       "-Q" "-l" (namestring (truename file)))
                                 :wait nil :input stdin :output :stream
                                 :error nil
                                 :env '(("CCL_FORCE_STATIC_RELOC" . "1"))))))
      (loop repeat 600
            while (eq (ccl:external-process-status p) :running)
            do (sleep 0.1))
      (when (eq (ccl:external-process-status p) :running)
        (ccl:signal-external-process p 9))
      (let ((result (ignore-errors
                     (read (ccl:external-process-output-stream p) nil :none))))
        (ignore-errors (delete-file stdin))
        (ignore-errors (delete-file file))
        (if (member result '(:ok :skip))
          t
          (list result (multiple-value-list (ccl:external-process-status p))))))
  t)
