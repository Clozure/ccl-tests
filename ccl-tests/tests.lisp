;;;-*-Mode: LISP; Package: CL-TEST -*-
;;;
;;; CCL-specific tests.  New tests go here, in compiler.lisp for
;;; compiler tests, or in float.lisp for floating-point tests; the older
;;; ones are still in ansi-tests/ccl.lsp, which is loaded first, so its
;;; helpers (such as TEST-COMPILE and TEST-SOURCE-FILE) are available
;;; here.
;;;
;;; The tests run with the current directory set to ansi-tests/, so a
;;; relative file name in a test names a file there.

(in-package :cl-test)

(deftest ccl.issue#544.stassats
    (values (array-element-type (make-array 0 :element-type 'base-char))
            (upgraded-array-element-type 'base-char))
  character
  character)

;;; UPGRADED-ARRAY-ELEMENT-TYPE and ARRAY-ELEMENT-TYPE got their answers
;;; from separate tables, which disagreed about strings (BASE-CHAR vs
;;; CHARACTER).  They should name the same type specifier.
(deftest ccl.issue#544
    (loop for type in '(base-char character standard-char bit (unsigned-byte 8)
                        (signed-byte 8) (unsigned-byte 16) (signed-byte 16)
                        (unsigned-byte 32) (signed-byte 32) fixnum
                        #+64-bit-target (unsigned-byte 64)
                        #+64-bit-target (signed-byte 64)
                        single-float double-float
                        (complex single-float) (complex double-float) t)
          unless (equal (array-element-type (make-array 0 :element-type type))
                        (upgraded-array-element-type type))
            collect type)
  nil)

;;; TRUNCATE by a ratio whose numerator is 1 returned a temporary bignum
;;; from the stack, so FLOOR, CEILING, ROUND, MOD and REM gave a bogus
;;; object or a wrong value.
(deftest ccl.issue#733
    (let* ((tiny (/ (expt 2 70)))
           (q (* 3 (expt 2 68))))
      (loop for (name got want)
              in (list (list 'truncate
                             (multiple-value-list (truncate 3/4 tiny))
                             (list q 0))
                       (list 'floor
                             (multiple-value-list (floor 3/4 tiny))
                             (list q 0))
                       (list 'ceiling
                             (multiple-value-list (ceiling 3/4 tiny))
                             (list q 0))
                       (list 'round
                             (multiple-value-list (round 3/4 tiny))
                             (list q 0))
                       (list 'mod (mod 3/4 tiny) 0)
                       (list 'rem (rem 3/4 tiny) 0))
            unless (equal got want)
              collect name))
  nil)

;;; The same bug, for a bignum dividend (or MOST-NEGATIVE-FIXNUM, which is
;;; handled as one).  A dangling quotient still has the right value until
;;; something reuses its stack, so do every division before checking any
;;; of them: each one lands where the previous one's temporary was.
(deftest ccl.issue#733.bignum
    (let* ((cases (list (list (expt 2 100) 10)
                        (list (- (expt 3 70)) 7)
                        (list (1+ (expt 2 64)) 3)
                        (list most-negative-fixnum (expt 2 70))
                        (list (- (expt 5 60)) 1000)
                        (list (expt 11 40) 13)))
           (quotients (loop for (x d) in cases
                            collect (truncate x (/ d)))))
      (loop for (x d) in cases
            for got in quotients
            unless (eql got (* x d))
              collect x))
  nil)

;;; PRINC doubled a backslash in a symbol name when *PRINT-CASE* was not
;;; the readtable case.
(deftest ccl.issue#751
    (flet ((pr (sym case)
             (let ((*print-escape* nil)
                   (*print-readably* nil)
                   (*print-case* case))
               (princ-to-string sym))))
      (list (pr '|A\\b| :upcase)
            (pr '|A\\b| :downcase)
            (pr '|a\\b| :downcase)
            (pr '|A\\B| :capitalize)
            (pr '|a\\b| :capitalize)
            (let ((*package* (symbol-package '|A\\b|)))
              (prin1-to-string '|A\\b|))))
  ("A\\b" "a\\b" "a\\b" "A\\B" "a\\b" "|A\\\\b|"))

;;; The reproducers from Trac ticket:1301.  Before b3bcf8e5f5, the
;;; unescaped case doubled the backslash and ran off the end of its
;;; buffer; after it, the unescaped case printed two backslashes.
(deftest ccl.issue#751.ticket#1301
    (let ((string (string '|\\; \".1|)))
      (flet ((pr (escape)
               (with-output-to-string (s)
                 (ccl::write-perverted-string string s (length string)
                                              :downcase escape))))
        (list (pr #\") (pr nil))))
  ("\"\\\\; \\\".1\"" "\\; \".1"))

;;; (MEMBER #c(1 2)) also held other complex numbers.
(deftest ccl.issue#749
    (list (typep #c(1 1) '(member #c(1 2)))
          (typep #c(1 1) '(eql #c(1 2)))
          (typep #c(2 1) '(member #c(1 2)))
          (typep #c(1.0 1.0) '(member #c(1.0 2.0)))
          (typep #c(1 2) '(member #c(1 2)))
          (typep #c(1 1) '(and (member #c(1 1)) (not (member #c(1 2)))))
          (multiple-value-list (subtypep '(member #c(1 1)) '(member #c(1 2))))
          (funcall (compile nil '(lambda (x)
                                  (declare (type (and (member #c(1 1))
                                                      (not (member #c(1 2))))
                                                 x))
                                  (if (eql x #c(1 1)) 'yes 'no)))
                   #c(1 1)))
  (nil nil nil nil t t (nil t) yes))

;;; A callback whose arguments do not all fit in registers reads the rest
;;; from its caller's stack.  Darwin/arm64 packs stack arguments at their
;;; natural size (4 bytes for a single-float, 1 for a char), but callbacks
;;; read each one from an 8-byte slot, so they got the wrong values.
(defvar *issue#735-args* nil)

(ccl:defcallback issue#735-singles
    (:single-float f0 :single-float f1 :single-float f2 :single-float f3
     :single-float f4 :single-float f5 :single-float f6 :single-float f7
     :single-float f8 :single-float f9 :single-float f10 :single-float f11
     :void)
  (setq *issue#735-args* (list f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11)))

(deftest ccl.issue#735.singles
    (progn
      (setq *issue#735-args* nil)
      (ccl:ff-call issue#735-singles
                   :single-float 1f0 :single-float 2f0 :single-float 3f0
                   :single-float 4f0 :single-float 5f0 :single-float 6f0
                   :single-float 7f0 :single-float 8f0 :single-float 9f0
                   :single-float 10f0 :single-float 11f0 :single-float 12f0
                   :void)
      *issue#735-args*)
  (1f0 2f0 3f0 4f0 5f0 6f0 7f0 8f0 9f0 10f0 11f0 12f0))

;;; Eight integers fill the integer argument registers, so everything after
;;; them goes on the stack, in arguments of several sizes.
(ccl:defcallback issue#735-mixed
    (:signed-fullword a0 :signed-fullword a1 :signed-fullword a2
     :signed-fullword a3 :signed-fullword a4 :signed-fullword a5
     :signed-fullword a6 :signed-fullword a7
     :signed-byte c :signed-halfword s :signed-fullword i
     :signed-doubleword ll :signed-byte c2 :unsigned-halfword us
     :void)
  (setq *issue#735-args* (list a0 a1 a2 a3 a4 a5 a6 a7 c s i ll c2 us)))

(deftest ccl.issue#735.mixed
    (progn
      (setq *issue#735-args* nil)
      (ccl:ff-call issue#735-mixed
                   :signed-fullword 1 :signed-fullword 2 :signed-fullword 3
                   :signed-fullword 4 :signed-fullword 5 :signed-fullword 6
                   :signed-fullword 7 :signed-fullword 8
                   :signed-byte -9 :signed-halfword -1000
                   :signed-fullword 100000 :signed-doubleword -10000000000
                   :signed-byte 11 :unsigned-halfword 65000
                   :void)
      *issue#735-args*)
  (1 2 3 4 5 6 7 8 -9 -1000 100000 -10000000000 11 65000))

;;; Parsing a type that combined a MEMBER type with (SATISFIES P) called
;;; P on the members and kept the answers in the parsed type, which is
;;; cached.  After P was redefined, TYPEP, UPGRADED-ARRAY-ELEMENT-TYPE
;;; and compiled code still followed the old P.  Each test parses its
;;; type while the old P is defined, then redefines P.  The types are in
;;; variables so that TYPEP looks them up at run time.

(defparameter *issue#754-type* '(and (or null bit) (satisfies issue#754-p1)))

(deftest ccl.issue#754
    (progn
      (setf (fdefinition 'issue#754-p1) #'integerp)
      (typep nil *issue#754-type*)
      (setf (fdefinition 'issue#754-p1)
            (lambda (x) (or (null x) (integerp x))))
      (values (typep nil *issue#754-type*)
              (upgraded-array-element-type *issue#754-type*)))
  t
  t)

;;; The same, for a union: (OR NULL (SATISFIES P)) was parsed as
;;; (SATISFIES P) when P accepted NIL.
(defparameter *issue#754-union-type* '(or null (satisfies issue#754-p2)))

(deftest ccl.issue#754.union
    (progn
      (setf (fdefinition 'issue#754-p2)
            (lambda (x) (or (null x) (integerp x))))
      (typep nil *issue#754-union-type*)
      (setf (fdefinition 'issue#754-p2) #'integerp)
      (typep nil *issue#754-union-type*))
  t)

;;; Code compiled while the old P was defined made a bit vector, which
;;; can't hold NIL.
(deftest ccl.issue#754.compiled
    (progn
      (setf (fdefinition 'issue#754-p3) #'integerp)
      (let ((make (test-compile
                   '(lambda ()
                     (make-array 4 :element-type
                                 '(and (or null bit) (satisfies issue#754-p3))
                                 :initial-element 1)))))
        (setf (fdefinition 'issue#754-p3)
              (lambda (x) (or (null x) (integerp x))))
        (let ((a (funcall make)))
          (setf (aref a 0) nil)
          (aref a 0))))
  nil)

;;; The fix must not keep run-time type checks from calling P.
(defun issue#754-p4 (x) (eq x :ok))

(deftest ccl.issue#754.require-type
    (values (funcall 'ccl:require-type :ok '(satisfies issue#754-p4))
            (handler-case (funcall 'ccl:require-type :bad
                                   '(satisfies issue#754-p4))
              (type-error () :type-error)))
  :ok
  :type-error)

(defclass issue#754-class ()
  ((slot :initarg :slot :type (satisfies issue#754-p4))))

(deftest ccl.issue#754.slot-type
    (values (slot-value (make-instance 'issue#754-class :slot :ok) 'slot)
            (handler-case (progn (make-instance 'issue#754-class :slot :bad)
                                 :no-error)
              (error () :error)))
  :ok
  :error)

;;; CL functions can't be redefined, so parsing still calls them.
;;; (Numeric members become ranges before this, so use symbols.)
(deftest ccl.issue#754.cl-predicate
    (subtypep '(and (member :a :b foo) (satisfies keywordp)) '(member :a :b))
  t
  t)

;;; Without calling P, SUBTYPEP can't tell whether this is a subtype, so
;;; it mustn't say for sure that it isn't.  It did, because it compared
;;; the intersections' parts instead of what they denote.
(defun issue#754-p5 (x) (keywordp x))

(deftest ccl.issue#754.subtypep
    (multiple-value-bind (subtypep certain)
        (subtypep '(and (member :a :b foo) (satisfies issue#754-p5))
                  '(member :a :b))
      (or subtypep (not certain)))
  t)

;;; On darwinarm64 a single-float HFA that does not fit in the
;;; remaining v registers goes on the stack at 4-byte alignment and its
;;; own size, not in 8-byte slots as in AAPCS64.  The callback here
;;; takes the same bytes as separate single-floats, which Darwin also
;;; packs at 4 bytes each: p, the HFA's members and z land at stack
;;; offsets 0, 4, 8, ... in both cases.
#+darwinarm64-target
(progn
(ccl:def-foreign-type nil
    (:struct :ccl-test-float3
      (:a :float)
      (:b :float)
      (:c :float)))

(defvar *ccl-test-stacked-float-args* nil)

(ccl:defcallback ccl-test-stacked-floats-callback
    (:single-float f0 :single-float f1 :single-float f2 :single-float f3
     :single-float f4 :single-float f5 :single-float f6 :single-float f7
     :single-float p :single-float a :single-float b :single-float c
     :single-float z :void)
  (setq *ccl-test-stacked-float-args*
        (list f0 f1 f2 f3 f4 f5 f6 f7 p a b c z)))

;;; Eight floats fill s0-s7, then p, the HFA and z go on the stack.
(deftest ccl.ff-call.stacked-float-hfa
    (ccl:rlet ((h :ccl-test-float3 :a 31f0 :b 32f0 :c 33f0))
      (setq *ccl-test-stacked-float-args* nil)
      (ccl:ff-call ccl-test-stacked-floats-callback
                   :single-float 1f0 :single-float 2f0 :single-float 3f0
                   :single-float 4f0 :single-float 5f0 :single-float 6f0
                   :single-float 7f0 :single-float 8f0
                   :single-float 9f0 (:struct :ccl-test-float3) h
                   :single-float 10f0 :void)
      *ccl-test-stacked-float-args*)
  (1f0 2f0 3f0 4f0 5f0 6f0 7f0 8f0 9f0 31f0 32f0 33f0 10f0))

;;; Six floats leave two v registers, too few for the three-member HFA,
;;; so it goes on the stack, s6 and s7 are left unused (AAPCS64 C.3),
;;; and z follows the HFA on the stack.  The callback names s6 and s7
;;; as g6 and g7 and ignores them.
(defvar *ccl-test-stacked-float-args-2* nil)

(ccl:defcallback ccl-test-stacked-floats-callback-2
    (:single-float f0 :single-float f1 :single-float f2 :single-float f3
     :single-float f4 :single-float f5 :single-float g6 :single-float g7
     :single-float a :single-float b :single-float c :single-float z :void)
  (declare (ignore g6 g7))
  (setq *ccl-test-stacked-float-args-2* (list f0 f1 f2 f3 f4 f5 a b c z)))

(deftest ccl.ff-call.stacked-float-hfa-wastes-v-registers
    (ccl:rlet ((h :ccl-test-float3 :a 31f0 :b 32f0 :c 33f0))
      (setq *ccl-test-stacked-float-args-2* nil)
      (ccl:ff-call ccl-test-stacked-floats-callback-2
                   :single-float 1f0 :single-float 2f0 :single-float 3f0
                   :single-float 4f0 :single-float 5f0 :single-float 6f0
                   (:struct :ccl-test-float3) h
                   :single-float 10f0 :void)
      *ccl-test-stacked-float-args-2*)
  (1f0 2f0 3f0 4f0 5f0 6f0 31f0 32f0 33f0 10f0))
)

;;; A local inline function was replaced by a global inline function of
;;; the same name.
(declaim (inline issue-750-foo))
(defun issue-750-foo (x) (cons 'global x))

(deftest ccl.issue#750
    (list (funcall (compile nil '(lambda (x)
                                  (flet ((issue-750-foo (y) (cons 'local y)))
                                    (declare (inline issue-750-foo))
                                    (issue-750-foo x))))
                   1)
          (funcall (compile nil '(lambda (x)
                                  (labels ((issue-750-foo (y) (cons 'local y)))
                                    (declare (inline issue-750-foo))
                                    (issue-750-foo (issue-750-foo x)))))
                   1)
          (funcall (compile nil '(lambda (x) (issue-750-foo x))) 1))
  ((local . 1) (local local . 1) (global . 1)))

;;; CLASS-PROTOTYPE of a structure class signalled an error.
(defstruct issue-640-a x y)
(defstruct (issue-640-b (:include issue-640-a)) (z 3) (w 'a :type symbol))

(deftest ccl.issue#640
    (loop for name in '(issue-640-a issue-640-b)
          for class = (find-class name)
          for proto = (ccl:class-prototype class)
          collect (list (typep proto name)
                        (eq (class-of proto) class)
                        (eq proto (ccl:class-prototype class))))
  ((t t t) (t t t)))

;;; Redefining a structure discards its old prototype.
(defstruct issue-640-c a)

(deftest ccl.issue#640.redefine
    (let ((old (ccl:class-prototype (find-class 'issue-640-c))))
      (handler-bind ((warning #'muffle-warning))
        (eval '(defstruct issue-640-c a b c)))
      (let ((new (ccl:class-prototype (find-class 'issue-640-c))))
        (list (eq old new)
              (typep new 'issue-640-c)
              (slot-value new (quote c)))))
  (nil t nil))

;;; A simple ivector is never an array header, but on every port except
;;; PPC64 some simple ivector typecodes are less than subtag-vectorH.
;;; TYPEP used to take such a vector for a header and read its element
;;; type from the header's flags cell, which is really the vector's data.
;;; Store the SIMPLE-VECTOR typecode where the flags would be and see if
;;; TYPEP is fooled.  The vectors are long enough that the flags cell is
;;; inside their data.  (A constant type in a TYPEP call is compiled
;;; inline, so call %TYPEP to use the type system.)
(deftest ccl.typep.simple-ivector-is-not-header
    (let ((fake-flags (dpb (ccl::typecode #())
                           target::arrayH.flags-cell-subtag-byte 0)))
      (loop for type in '(bit (unsigned-byte 8) (signed-byte 8)
                          (unsigned-byte 16) (signed-byte 16)
                          (unsigned-byte 32) (signed-byte 32) fixnum
                          single-float double-float (complex single-float)
                          (complex double-float) character)
            for v = (make-array 512 :element-type type)
            do (setf (ccl::%svref v target::arrayH.flags-cell) fake-flags)
            when (ccl::%typep v 'simple-vector)
              collect type))
  nil)

;;; Compiled AREF of a non-simple vector follows the displaced-to array
;;; when the vector's "displaced to an array header" flag is set.
;;; ADJUST-ARRAY must set that flag when it displaces the vector to an
;;; adjustable array, and clear it when it displaces it to a simple one.
;;; It used to leave the flag alone, and took a simple vector whose
;;; typecode is less than subtag-vectorH for a header.  Which typecodes
;;; those are depends on the port: (complex double-float) is one on the
;;; 64-bit ports and (unsigned-byte 8) on the 32-bit ones.
(deftest ccl.adjust-array.displaced-to-header-flag
    (loop for type in '((complex double-float) (unsigned-byte 8))
          for first-element = (compile nil `(lambda (v)
                                              (declare (type (vector ,type) v))
                                              (aref v 0)))
          for adjustable = (make-array 4 :element-type type :adjustable t
                                         :initial-contents
                                         (mapcar (lambda (x) (coerce x type))
                                                 '(0 1 2 3)))
          for simple = (make-array 4 :element-type type
                                     :initial-contents
                                     (mapcar (lambda (x) (coerce x type))
                                             '(10 11 12 13)))
          for v = (make-array 2 :element-type type :adjustable t
                                :displaced-to simple)
          collect (progn
                    (adjust-array v 2 :displaced-to adjustable
                                      :displaced-index-offset 1)
                    (= (funcall first-element v) 1))
          collect (progn
                    (adjust-array v 2 :displaced-to simple
                                      :displaced-index-offset 2)
                    (= (funcall first-element v) 12)))
  (t t t t))

;;; WITH-POINTER-TO-IVECTOR and MAKE-HEAP-IVECTOR give a pointer to the
;;; first element.  Some vectors have a pad word before their first
;;; element so that the elements are 8- or 16-byte aligned, and
;;; %VECT-DATA-TO-MACPTR used to return the address of the pad.
;;; (complex double-float) is padded on every port, (complex
;;; single-float) on the 32-bit ones.  (Reported in PR #737.)
(deftest ccl.with-pointer-to-ivector.padded-vectors
    (list (let ((v (make-array 2 :element-type '(complex double-float)
                                 :initial-contents '(#c(1d0 2d0) #c(3d0 4d0)))))
            (ccl:with-pointer-to-ivector (p v)
              (loop for offset from 0 below 32 by 8
                    collect (ccl:%get-double-float p offset))))
          (let ((v (make-array 2 :element-type '(complex single-float)
                                 :initial-contents '(#c(1f0 2f0) #c(3f0 4f0)))))
            (ccl:with-pointer-to-ivector (p v)
              (loop for offset from 0 below 16 by 4
                    collect (ccl:%get-single-float p offset)))))
  ((1d0 2d0 3d0 4d0) (1f0 2f0 3f0 4f0)))

(deftest ccl.make-heap-ivector.complex-double-float
    (multiple-value-bind (v p)
        (ccl:make-heap-ivector 1 '(complex double-float))
      (unwind-protect
           (progn
             (setf (aref v 0) #c(1d0 2d0))
             (list (ccl:%get-double-float p 0) (ccl:%get-double-float p 8)))
        (ccl:dispose-heap-ivector v)))
  (1d0 2d0))

;;; WITH-POINTER-TO-IVECTOR wants a simple vector.  A boxed DOUBLE-FLOAT
;;; or COMPLEX is an ivector too, but it should be treated as immutable,
;;; so don't hand out a pointer to its data.
(deftest ccl.with-pointer-to-ivector.rejects-scalars
    (loop for x in (list 1d0 #c(1d0 2d0) #c(1f0 2f0))
          collect (handler-case (ccl:with-pointer-to-ivector (p x)
                                  (and p :no-error))
                    (type-error () :type-error)))
  (:type-error :type-error :type-error))

;;; On x8632, compiled AREF of a (complex single-float) vector with a
;;; constant index scaled the index by the word size (4) instead of the
;;; element size (8), and so read the wrong element.
(deftest ccl.aref.complex-single-float-constant-index
    (let ((v (make-array 3 :element-type '(complex single-float)
                           :initial-contents
                           '(#c(1f0 2f0) #c(3f0 4f0) #c(5f0 6f0)))))
      (funcall (compile nil '(lambda (v)
                               (declare (type (simple-array
                                               (complex single-float) (3))
                                              v))
                               (list (aref v 0) (aref v 1) (aref v 2))))
               v))
  (#c(1f0 2f0) #c(3f0 4f0) #c(5f0 6f0)))

;;; On x86-64, the typecode of a function is its lisptag, which is the
;;; same as one of the ivector header tags, so IVECTORP took functions
;;; for ivectors.  The string checks that IVECTORP still says yes.
(deftest ccl.ivectorp.function
    (list (ccl::ivectorp #'car) (ccl::ivectorp "ab"))
  (nil t))

;;; The GC marks the header words of a weak hash vector strongly.  The
;;; loop that did that ran one word too far and also marked the first
;;; key, so that entry of a weak-on-key table never went away.  Add keys
;;; until one of them is in the first slot, in a thread that then exits so
;;; that no stack refers to it, and check that a full GC removes it.  Each
;;; weak GC method has its own copy of that loop.  The table is lock-free
;;; because a locked table caches the last key strongly.  (Issue #768.)
(deftest ccl.weak-key-hash-table.first-key-collected
    (flet ((first-key-p (h)
             ;; 14 is $nhash.vector_overhead, the index of the first key.
             (consp (ccl::uvref (ccl::nhash.vector h) 14))))
      (let ((old-method (ccl:weak-gc-method)))
        (unwind-protect
             (loop for method in '(:traditional :non-circular)
                   collect
                   (let ((h (make-hash-table :test 'eq :weak :key
                                             :lock-free t)))
                     (setf (ccl:weak-gc-method) method)
                     (list (ccl:join-process
                            (ccl:process-run-function
                             "fill weak-key table"
                             (lambda ()
                               (loop repeat 10000
                                     do (setf (gethash (list nil) h) t)
                                     thereis (first-key-p h)))))
                           (progn
                             (ccl:gc)
                             (first-key-p h)))))
          (setf (ccl:weak-gc-method) old-method))))
  ((t nil) (t nil)))

;;; The same check when the table is reachable only through a list too
;;; deep for the recursive marker, so that the GC's pointer-reversal path
;;; marks it.  That path had its own copy of the off-by-one in #768.
(defvar *weak-key-deep-chain* nil)

(deftest ccl.weak-key-hash-table.first-key-collected-deep
    (flet ((table ()
             (let ((c *weak-key-deep-chain*))
               (loop while (consp (car c)) do (setq c (car c)))
               (car c)))
           (first-key-p (h)
             (consp (ccl::uvref (ccl::nhash.vector h) 14))))
      (let ((old-method (ccl:weak-gc-method)))
        (unwind-protect
             (loop for method in '(:traditional :non-circular)
                   collect
                   (progn
                     (setq *weak-key-deep-chain*
                           (let ((c (list (make-hash-table :test 'eq :weak :key
                                                           :lock-free t))))
                             (dotimes (i 100000 c) (setq c (list c)))))
                     (setf (ccl:weak-gc-method) method)
                     (list (ccl:join-process
                            (ccl:process-run-function
                             "fill weak-key table"
                             (lambda ()
                               (let ((h (table)))
                                 (loop repeat 10000
                                       do (setf (gethash (list nil) h) t)
                                       thereis (first-key-p h))))))
                           (progn
                             (ccl:gc)
                             (first-key-p (table))))))
          (setq *weak-key-deep-chain* nil)
          (setf (ccl:weak-gc-method) old-method))))
  ((t nil) (t nil)))

;;; EXPORT of NIL exports no symbols.  (Issue #228.)
(deftest ccl.issue#228
    (let ((p (make-package (symbol-name (gensym "ISSUE-228")) :use nil)))
      (unwind-protect
           (handler-case (export nil p)
             (error () :error))
        (delete-package p)))
  t)

;;; The EQUALP hash of a string used only its first 11 characters and
;;; its length, so these two collided.  (Issue #772.)
(deftest ccl.issue#772
    (= (ccl::%%equalphash "ABCDEFGHIJKLMNOPQRSTUVWXYZ0")
       (ccl::%%equalphash "ABCDEFGHIJKLMNOPQRSTUVWXYZ1"))
  nil)

;;; A string and a general vector holding the same characters are
;;; EQUALP, so they must hash alike.  Strings and general vectors of
;;; characters are hashed by separate code, and each key below takes
;;; one path through it.
(deftest ccl.issue#772.equalp-keys
    (let* ((s "abcdefghijklmnopqrstuvwxyz0123")
           (n (length s))
           (padded (concatenate 'string "xyz" (string-upcase s) "xyz"))
           (keys (list
                  ;; case is ignored
                  (string-upcase s)
                  ;; a string whose data starts at an offset
                  (make-array n :element-type 'character
                                :displaced-to padded
                                :displaced-index-offset 3)
                  ;; a general vector of characters
                  (coerce s 'simple-vector)
                  ;; one whose data starts at an offset
                  (make-array n :displaced-to (coerce padded 'simple-vector)
                                :displaced-index-offset 3)))
           (h (make-hash-table :test 'equalp)))
      (setf (gethash s h) :found)
      (loop for k in keys
            unless (and (equalp k s)
                        (eql (ccl::%%equalphash k) (ccl::%%equalphash s))
                        (eq (gethash k h) :found))
              collect k))
  nil)

;;; An empty vector of any element type is EQUALP to "".
(deftest ccl.issue#772.empty
    (let ((h (make-hash-table :test 'equalp)))
      (setf (gethash "" h) :found)
      (gethash #* h))
  :found t)

;;; A string inside a key is hashed by way of %%equalphash-aux, not
;;; %%equalphash, and must still hash like a vector of its characters.
(deftest ccl.issue#772.nested
    (let ((h (make-hash-table :test 'equalp)))
      (setf (gethash (list 1 "abcdefghijklmnopqrstuvwxyz") h) :found)
      (gethash (list 1 (coerce "ABCDEFGHIJKLMNOPQRSTUVWXYZ" 'simple-vector))
               h))
  :found t)

;;; ARGLIST kept the arglist DEFMACRO recorded for a name after the name
;;; stopped being that macro, and preferred it to the other sources.
(deftest ccl.arglist.macro-then-function
    (let ((name (make-symbol "M")))
      (eval `(defmacro ,name (x y) (list 'list x y)))
      (handler-bind ((warning #'muffle-warning))
        (eval `(defun ,name (p q r) (list p q r))))
      (multiple-value-list (ccl:arglist name)))
  ((p q r) :analysis))

;;; DEFINE-COMPILER-MACRO dropped its docstring.
(deftest ccl.define-compiler-macro.docstring
    (let ((name (make-symbol "CM")))
      (eval `(define-compiler-macro ,name (a) "Doc." a))
      (documentation name 'compiler-macro))
  "Doc.")

;;; The long form of DEFSETF left its docstring in the expansion as a
;;; form that nothing used.
(deftest ccl.defsetf.long-form-docstring
    (let ((name (make-symbol "ACC")))
      (eval `(defsetf ,name (x) (v) "Doc." (list 'setf (list 'car x) v)))
      (values (documentation name 'setf)
              (eval `(let ((x (list 1))) (setf (,name x) 2) x))))
  "Doc." (2))

;;; When the GC deletes a pair from a weak-on-value table that is not
;;; lock-free, it stores NIL as the value.  If that happened after GETHASH
;;; had found the key but before it loaded the value, GETHASH returned NIL
;;; and T.  (GitHub issue #778)
;;;
;;; The table's test function runs between those two steps, so it can do a
;;; GC at just the right time.  The value of key 1 is garbage by then.
;;; Adding key 2 is necessary because the table holds on to the value that
;;; was added last.  The test is a named function because MAKE-HASH-TABLE
;;; wants a name.
(defvar *gc-in-hash-table-test* nil)

(defun eql-then-gc (a b)
  (when (eql a b)
    (when *gc-in-hash-table-test* (ccl:gc))
    t))

(deftest ccl.weak-value-reaped-during-gethash
    (let ((h (make-hash-table :test 'eql-then-gc :hash-function 'sxhash
                              :weak :value :lock-free nil)))
      (setf (gethash 1 h) (list 1)
            (gethash 2 h) 2)
      (let ((*gc-in-hash-table-test* t))
        (gethash 1 h :default)))
  :default nil)

;;; A foreign thread that enters lisp through a callback has no process
;;; until %foreign-thread-initialize has made one, and it can wait on a
;;; lock, or spin on one, before then.  (Issue #769.)
(deftest ccl.no-process.with-process-whostate
    (let ((ccl:*current-process* nil))
      (ccl::with-process-whostate ("Test") :done))
  :done)

(deftest ccl.no-process.process-allow-schedule
    (let ((ccl:*current-process* nil))
      (ccl:process-allow-schedule)
      :done)
  :done)

;;; At EOF, a break loop in a thread with no process called
;;; exit-interactive-process on nil, and that error started another break
;;; loop that did the same.  This stream gives one EOF, then a form that
;;; leaves the loop.
(defclass no-process-eof-stream (ccl:fundamental-character-input-stream)
  ((eofs :initform 1 :accessor no-process-eofs)
   (source :initform (make-string-input-stream "(throw :no-process-eof :left) ")
           :reader no-process-source)))

(defmethod ccl:stream-read-char ((s no-process-eof-stream))
  (if (plusp (no-process-eofs s))
    (progn (decf (no-process-eofs s)) :eof)
    (read-char (no-process-source s) nil :eof)))

(defmethod ccl:stream-unread-char ((s no-process-eof-stream) c)
  (unread-char c (no-process-source s)))

(defmethod ccl:stream-listen ((s no-process-eof-stream))
  (listen (no-process-source s)))

(deftest ccl.no-process.break-loop-eof
    (catch :no-process-eof
      (let ((ccl:*current-process* nil))
        (ccl::read-loop :input-stream (make-instance 'no-process-eof-stream)
                        :output-stream (make-broadcast-stream)
                        :break-level 1)))
  :left)
