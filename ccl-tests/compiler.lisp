;;;-*-Mode: LISP; Package: CL-TEST -*-
;;;
;;; CCL-specific compiler tests: open-coded operations, type checks, and
;;; constant operands at the edges of what an instruction can encode.
;;; When an operation has both constant and variable forms, compile both
;;; and check them against each other and against the expected value.
;;;
;;; Like tests.lisp, this is loaded after ansi-tests/ccl.lsp, and the
;;; tests run with the current directory set to ansi-tests/.

(in-package :cl-test)

;;; Like ccl.aref.complex-float-2d-3d in ansi-tests/ccl.lsp, but the object
;;; isn't an array of the right rank at all: the check fails before it ever
;;; looks at the array's flags.
(deftest ccl.aref.simple-array-wrong-object
    (loop for rank in '(2 3)
          for type = `(simple-array double-float
                                    ,(make-list rank :initial-element '*))
          for reader = (compile
                        nil
                        `(lambda (a)
                           (declare (optimize (safety 1)) (type ,type a))
                           (aref a ,@(make-list rank :initial-element 0))))
          nconc (loop for object in (list 3 nil "abc" (make-array 3)
                                          (make-array
                                           (make-list (- 5 rank)
                                                      :initial-element 2)
                                           :element-type 'double-float))
                      collect (handler-case (progn
                                              (funcall reader object)
                                              :no-error)
                                (type-error (c)
                                  (and (eql (type-error-datum c) object)
                                       (equal (type-error-expected-type c)
                                              type))))))
  (t t t t t t t t t t))

;;; Closures over many values.  The captured values are stored at
;;; constant offsets in the new closure, and the higher ones may be
;;; beyond what a short immediate offset can reach.
(defun wide-closure-vars (n)
  (loop for i below n collect (intern (format nil "V~d" i) :cl-test)))

;;; Create heap closures over N values and read every captured value back,
;;; with no arguments and with enough arguments that some are on the stack.
(deftest ccl.closure.wide
    (loop for n in '(31 32 33 40 100)
          for vars = (wide-closure-vars n)
          for maker = (compile nil `(lambda (base)
                                      (let ,(loop for v in vars
                                                  for i from 0
                                                  collect `(,v (+ base ,i)))
                                        (values (lambda () (list ,@vars))
                                                (lambda (a b c d e)
                                                  (list* a b c d e
                                                         (list ,@vars)))))))
          for expected = (loop for i below n collect (+ 100 i))
          unless (multiple-value-bind (g h) (funcall maker 100)
                   (and (equal (funcall g) expected)
                        (equal (funcall h 1 2 3 4 5)
                               (list* 1 2 3 4 5 expected))))
            collect n)
  nil)

;;; Captured variables that are assigned live in value cells; the cells for
;;; the high slots must be stored, shared, and readable too.
(deftest ccl.closure.wide-setq
    (loop for n in '(33 100)
          for vars = (wide-closure-vars n)
          for last-var = (car (last vars))
          for maker = (compile nil `(lambda (base)
                                      (let ,(loop for v in vars
                                                  for i from 0
                                                  collect `(,v (+ base ,i)))
                                        (values (lambda (x)
                                                  (setq ,last-var x
                                                        ,(first vars) x))
                                                (lambda () (list ,@vars))))))
          unless (multiple-value-bind (setter getter) (funcall maker 0)
                   (funcall setter :new)
                   (equal (funcall getter)
                          (append (list :new)
                                  (loop for i from 1 below (1- n) collect i)
                                  (list :new))))
            collect n)
  nil)

;;; LOOP recognizes its keywords by name, but the simple type specs
;;; FIXNUM, FLOAT and T (as in "for x float in ...") were recognized by
;;; identity, so a package that shadows FLOAT could not use them.  And
;;; a package's own type COMPLEX was not seen as COMPLEX when SUM or
;;; MAXIMIZE chose the initial value, which was NIL.
(deftest ccl.loop.simple-type-spec-shadowed
    (let* ((name "CCL-TEST-LOOP-SHADOWED")
           (package (progn
                      (when (find-package name) (delete-package name))
                      (make-package name :use '("COMMON-LISP"))))
           (failures '()))
      (unwind-protect
           (progn
             (shadow '("FLOAT" "FIXNUM" "COMPLEX") package)
             (flet ((sym (s) (find-symbol s package))
                    (try (case-name form expected)
                      (unless (equal expected
                                     (handler-case (eval form)
                                       (error () :error)))
                        (push case-name failures))))
               (try :float
                    `(loop for x in '(1.0 2.0) sum x ,(sym "FLOAT"))
                    3.0)
               (try :fixnum
                    `(loop for x in '(1 2) sum x ,(sym "FIXNUM"))
                    3)
               (try :destructuring
                    `(loop for (a b) ,(sym "FIXNUM") in '((1 2) (3 4))
                           sum (+ a b))
                    10)
               (try :t
                    `(loop for x in '(1 2) collect x t)
                    '(1 2))
               ;; The user's own types are not simple type specs.
               (eval `(deftype ,(sym "COMPLEX") () 'cl:complex))
               (try :of-type-complex
                    `(loop for x in '(1 2.5) sum x of-type ,(sym "COMPLEX"))
                    3.5)))
        (delete-package package))
      (nreverse failures))
  nil)

;;; %get-bit and %set-bit take a signed bit offset from the pointer, and
;;; bit 0 is the least significant bit of the byte at the pointer.  The
;;; compiler open-codes constant and variable offsets and values
;;; differently, so try each combination, at small offsets of both signs
;;; and at byte offsets on either side of +/-4095, the largest immediate
;;; offset some backends can encode.
(defparameter *bit-test-offsets*
  (append (loop for i from -16 below 16 collect i)
          (loop for byte in '(4095 4096 5000 -4095 -4096 -5001)
                collect (* 8 byte)
                collect (+ 7 (* 8 byte)))))

;;; The tests use a buffer of 16K bytes, and offsets relative to the
;;; middle of it, initialized to this pattern.
(defun bit-test-byte (i)
  (logand #xff (* 37 (1+ i))))

(defun call-with-bit-test-buffer (fn)
  (ccl::%stack-block ((p 16384))
    (dotimes (i 16384)
      (setf (ccl::%get-unsigned-byte p i) (bit-test-byte i)))
    (funcall fn p (ccl::%inc-ptr p 8192))))

;;; Set the bit at OFF to the opposite of VAL, call SETTER, and check
;;; that it returned VAL, set the bit to VAL, and changed nothing else
;;; in the bytes around it.
(defun bit-test-set-ok (p off val setter)
  (let* ((target (+ 8192 (ash off -3)))
         (bit (logand off 7)))
    (loop for i from (- target 8) to (+ target 8)
          do (setf (ccl::%get-unsigned-byte p i) (bit-test-byte i)))
    (setf (ccl::%get-unsigned-byte p target)
          (dpb (- 1 val) (byte 1 bit) (bit-test-byte target)))
    (and (eql (funcall setter) val)
         (loop for i from (- target 8) to (+ target 8)
               always (eql (ccl::%get-unsigned-byte p i)
                           (if (eql i target)
                             (dpb val (byte 1 bit) (bit-test-byte i))
                             (bit-test-byte i)))))))

(deftest ccl.%get-bit
    (let ((variable (compile nil '(lambda (p off) (ccl::%get-bit p off)))))
      (call-with-bit-test-buffer
       (lambda (p q)
         (declare (ignore p))
         (loop for off in *bit-test-offsets*
               for expected = (ldb (byte 1 (logand off 7))
                                   (bit-test-byte (+ 8192 (ash off -3))))
               for constant = (compile nil `(lambda (p) (ccl::%get-bit p ,off)))
               unless (and (eql (funcall constant q) expected)
                           (eql (funcall variable q off) expected))
                 collect off))))
  nil)

(deftest ccl.%set-bit
    (let ((var-var (compile nil '(lambda (p off v)
                                  (setf (ccl::%get-bit p off) v))))
          (var-const (list (compile nil '(lambda (p off)
                                          (setf (ccl::%get-bit p off) 0)))
                           (compile nil '(lambda (p off)
                                          (setf (ccl::%get-bit p off) 1))))))
      (call-with-bit-test-buffer
       (lambda (p q)
         (loop for off in *bit-test-offsets*
               for const-var = (compile nil `(lambda (p v)
                                               (setf (ccl::%get-bit p ,off) v)))
               nconc
               (loop for val in '(0 1)
                     for const-const = (compile nil `(lambda (p)
                                                       (setf (ccl::%get-bit p ,off) ,val)))
                     nconc
                     (loop for (kind . setter)
                             in (list (cons :const-const (lambda () (funcall const-const q)))
                                      (cons :const-var (lambda () (funcall const-var q val)))
                                      (cons :var-const (lambda () (funcall (nth val var-const) q off)))
                                      (cons :var-var (lambda () (funcall var-var q off val))))
                           unless (bit-test-set-ok p off val setter)
                             collect (list kind off val)))))))
  nil)

;;; SBIT and (SETF SBIT) at constant indices (#755).  A backend accesses
;;; bits at small constant indices with an immediate offset, and at
;;; larger ones by computing the offset of the containing word at
;;; compile time; try indices on both sides of where each backend
;;; switches, with the index loaded into a register (safety 1) and not
;;; (safety 0), and compare against a variable index.
(defparameter *sbit-test-indices*
  (append (loop for i from 0 below 34 collect i)
          (loop for i from 32760 below 32800 collect i)
          (loop for i in '(130975 130976 130977 131103 131104 131105
                           262143 262144 1048479 1048480 1048481)
                collect i)))

(defun sbit-test-vector ()
  (let ((v (make-array 1048576 :element-type 'bit)))
    (dotimes (i (length v) v)
      (setf (sbit v i) (logand 1 (logcount (* 37 (1+ i))))))))

(deftest ccl.sbit.constant-index
    (let ((v (sbit-test-vector)))
      (loop for k in *sbit-test-indices*
            nconc
            (loop for safety in '(0 1)
                  for reader = (compile nil `(lambda (v)
                                               (declare (simple-bit-vector v)
                                                        (optimize (speed 3) (safety ,safety)))
                                               (sbit v ,k)))
                  nconc
                  (loop for val in '(0 1)
                        do (setf (sbit v k) val)
                        unless (eql (funcall reader v) val)
                          collect (list :read k safety val)))))
  nil)

(deftest ccl.setf-sbit.constant-index
    (let* ((v (sbit-test-vector))
           (expected (copy-seq v)))
      (loop for k in *sbit-test-indices*
            nconc
            (loop for safety in '(0 1)
                  nconc
                  (loop for val in '(0 1)
                        for const = (compile nil `(lambda (v)
                                                    (declare (simple-bit-vector v)
                                                             (optimize (speed 3) (safety ,safety)))
                                                    (setf (sbit v ,k) ,val)))
                        for var = (compile nil `(lambda (v x)
                                                  (declare (simple-bit-vector v) (bit x)
                                                           (optimize (speed 3) (safety ,safety)))
                                                  (setf (sbit v ,k) x)))
                        nconc
                        (loop for (kind . setter)
                                in (list (cons :const (lambda () (funcall const v)))
                                         (cons :var (lambda () (funcall var v val))))
                              do (setf (sbit v k) (- 1 val)
                                       (sbit expected k) val)
                              unless (and (eql (funcall setter) val)
                                          (equal v expected))
                                collect (list kind k safety val)
                              do (replace v expected))))))
  nil)

;;; Float arithmetic whose value is not used must compile; the backends used to
;;; fail with "bad regspec: NIL".  (GitHub issue #777)
(deftest ccl.issue#777
    (loop for (type . forms) in '(((complex single-float) (+ x y) (- x y) (* x y))
                                  ((complex double-float) (+ x y) (- x y) (* x y))
                                  (single-float (- x))
                                  (double-float (- x)))
          append (loop for form in forms
                       collect (funcall (compile nil `(lambda (x y)
                                                        (declare (type ,type x y)
                                                                 (ignorable y))
                                                        ,form
                                                        1))
                                        (coerce 1 type) (coerce 2 type))))
  (1 1 1 1 1 1 1 1))

;;; On x86, the inner subtraction could be given the same register for its
;;; result and its second operand, and so return zero.
(deftest ccl.complex-single-float-subtract-nested
    (funcall (compile nil '(lambda (a b c)
                            (declare (type (complex single-float) a b c))
                            (- a (- b c))))
             #c(1.0 2.0) #c(10.0 20.0) #c(300.0 500.0))
  #c(291.0 482.0))

;;; At SAFETY 3 a typed form checks its value.  A value that fails the
;;; check signals a TYPE-ERROR that names it.  On x86 and arm64 a
;;; constant of the type gets no check, and a type that has a
;;; one-argument predicate is checked by a call to it, so neither kind
;;; of form refers to TYPEP.  arm64 called TYPEP for both.
(defun typed-form-check-failures ()
  (let* ((failures nil))
    (flet ((compiled (body)
             (compile nil `(lambda (x)
                             (declare (optimize (safety 3)) (ignorable x))
                             ,body)))
           (refers-to-typep (fn)
             #+(or x86-target arm64-target)
             (ccl::lfunloop for imm in fn thereis (eq imm 'typep))
             #-(or x86-target arm64-target)
             (progn fn nil)))
      (dolist (entry '(((the simple-string "abc") nil "abc")
                       ((the keyword :a) nil :a)
                       ((find x "-01") #\0 #\0)))
        (destructuring-bind (body arg value) entry
          (let* ((fn (compiled body)))
            (when (refers-to-typep fn)
              (push (list :typep body) failures))
            (unless (equal (funcall fn arg) value)
              (push (list :value body) failures)))))
      (dolist (entry '((keyword :a foo) (bit 1 2) (sequence (1) 7)))
        (destructuring-bind (type good bad) entry
          (let* ((fn (compiled `(the ,type x))))
            (when (refers-to-typep fn)
              (push (list :typep type) failures))
            (unless (eql (funcall fn good) good)
              (push (list :value type) failures))
            (unless (handler-case (progn (funcall fn bad) nil)
                      (type-error (c)
                        (and (eql (type-error-datum c) bad)
                             (eq (type-error-expected-type c) type))))
              (push (list :error type) failures))))))
    failures))

(deftest ccl.typed-form-check
    (typed-form-check-failures)
  nil)
