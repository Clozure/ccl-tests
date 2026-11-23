;;;-*-Mode: LISP; Package: CL-TEST -*-
;;;
;;; CCL-specific tests.  New tests go here, or in compiler.lisp for
;;; compiler tests; the older ones are still in ansi-tests/ccl.lsp,
;;; which is loaded first, so its helpers (such as TEST-COMPILE and
;;; TEST-SOURCE-FILE) are available here.
;;;
;;; The tests run with the current directory set to ansi-tests/, so a
;;; relative file name in a test names a file there.

(in-package :cl-test)

;;; The ASIN and ACOS branch cuts to the right of 1 are continuous with
;;; quadrant IV, so for a real X > 1 the imaginary part of (asin x) is
;;; negative and that of (acos x) is positive; to the left of -1 the cuts
;;; are continuous with quadrant II, so (asin x) has a positive and (acos x)
;;; a negative imaginary part.  Above 2^54 or so, ASIN and ACOS took
;;; the sign from the (zero) imaginary part of the argument instead.
(defun asin-acos-large-failures ()
  (let ((failures nil))
    (dolist (x (list 2d0 -2d0 1d10 -1d10 1d16 1.9d16 2d16 1d17 -1d17 1d100
                     1d300 -1d300 1.5d308 2f0 -2f0 1f10 1f18 1f19 -1f19 1f30
                     -1f30 3f38 (expt 10 30) (- (expt 10 30))))
      (let* ((a (asin x))
             (c (acos x))
             (sign (if (plusp x) 1 -1))
             (half-pi (float (/ pi 2) (if (typep x 'single-float) 1f0 1d0))))
        ;; asin: imaginary part has the sign opposite to that of x.
        (unless (and (= (signum (imagpart a)) (- sign))
                     (< (abs (- (abs (realpart a)) half-pi)) 1d-4))
          (push (list :asin x a) failures))
        ;; acos: imaginary part has the sign of x, real part is 0 or pi.
        (unless (and (= (signum (imagpart c)) sign)
                     (< (abs (- (realpart c) (if (plusp x) 0 pi))) 1d-4))
          (push (list :acos x c) failures))
        ;; The magnitude is log(2|x|) either way.
        (when (< 1000 (abs x) 1d300)
          (let ((expected (log (* 2 (abs (float x 1d0))))))
            (when (> (abs (- (abs (imagpart a)) expected)) 1d-3)
              (push (list :magnitude x a) failures))))))
    ;; No -0.0 real part for ACOS of a large positive argument.
    (dolist (x '(1d300 1f30))
      (unless (eql (realpart (acos x)) (float 0 x))
        (push (list :acos-real-part x) failures)))
    (nreverse failures)))

(deftest ccl.asin-acos-large-real
    (asin-acos-large-failures)
  nil)

;;; Complex arguments, and real arguments that don't take the large
;;; argument path, are the same as before.
(deftest ccl.asin-acos-large-complex
    (let ((z1 (complex 1d300 1d0)) (z2 (complex 1d300 -1d0))
          (z3 (complex -1d300 1d0)) (z4 (complex -1d300 -1d0)))
      (list (signum (imagpart (asin z1))) (signum (imagpart (asin z2)))
            (signum (imagpart (asin z3))) (signum (imagpart (asin z4)))
            (signum (imagpart (acos z1))) (signum (imagpart (acos z2)))
            (signum (imagpart (acos z3))) (signum (imagpart (acos z4)))))
  (1d0 -1d0 1d0 -1d0 -1d0 1d0 -1d0 1d0))

(deftest ccl.asin-acos-small-real
    (loop for (x asin-imag acos-imag)
            in '((2d0 -1.3169578969248166d0 1.3169578969248166d0)
                 (-2d0 1.3169578969248166d0 -1.3169578969248166d0)
                 (1d10 -23.7189981105004d0 23.7189981105004d0))
          for a = (asin x)
          for c = (acos x)
          unless (and (< (abs (- (imagpart a) asin-imag)) 1d-9)
                      (< (abs (- (imagpart c) acos-imag)) 1d-9))
            collect x)
  nil)

(deftest ccl.issue#544.stassats
    (values (array-element-type (make-array 0 :element-type 'base-char))
            (upgraded-array-element-type 'base-char))
  character
  character)

;;; SCALE-FLOAT of a denormal by a positive scale returned garbage (0.0,
;;; an infinity, or a wrong number) when the scale was too big for the
;;; scale factor to be a float, and by a very negative scale too; it lost
;;; the sign of a zero that came from underflow; and it signaled a
;;; type error for a scale that is not a fixnum.  Each result is compared
;;; with the one computed from the rational value of the float.
(defun scale-float-expected (x n)
  ;; The expected result as a rational, :ZERO, :OVERFLOW (an infinity if
  ;; the trap is masked, else an error), or X itself when it is a zero.
  (let* ((double (typep x 'double-float))
         (digits (if double 53 24))
         (emin (if double -1074 -149))
         (limit (expt 2 (if double 1024 128)))
         (r (* (abs (rational x)) (expt 2 (max -5000 (min 5000 n))))))
    (if (zerop r)
        :zero
        (let* ((e (- (integer-length (numerator r)) (integer-length (denominator r)))))
          (loop while (>= r (expt 2 e)) do (incf e))
          (loop while (< r (expt 2 (1- e))) do (decf e))
          (let* ((lsb (max (- e digits) emin))
                 (v (* (round (* r (expt 2 (- lsb)))) (expt 2 lsb))))
            (cond ((>= v limit) :overflow)
                  ((zerop v) :zero)
                  (t v)))))))

(defun scale-float-failures ()
  (let* ((mode (ccl:get-fpu-mode))
         (failures nil)
         (xs (list least-positive-single-float
                   (* 12345 least-positive-single-float)
                   (* 8388607 least-positive-single-float)
                   least-positive-normalized-single-float
                   1f0 1.5f0 most-positive-single-float
                   least-positive-double-float
                   (* 123456789 least-positive-double-float)
                   least-positive-normalized-double-float
                   1d0 1.5d0 most-positive-double-float))
         (ns (list (- (expt 2 100)) -5000 -3000 -1200 -1075 -1074 -300 -200 -150
                   -149 -127 -126 -125 -24 -1 0 1 24 125 126 127 128 129 140
                   149 150 300 1023 1024 1074 1075 1100 3000 5000 (expt 2 60)
                   (expt 2 100))))
    (unwind-protect
         (dolist (masked '(nil t) (nreverse failures))
           (ccl:set-fpu-mode :overflow (not masked))
           (dolist (x xs)
             (dolist (sign '(1 -1))
               (dolist (n ns)
                 (let* ((x (* sign x))
                        (want (scale-float-expected x n))
                        (got (handler-case (scale-float x n)
                               (floating-point-overflow () :overflow)
                               (error () :error)))
                        (ok (case want
                              (:zero (and (floatp got) (zerop got)
                                          (eql (minusp (float-sign got)) (minusp sign))))
                              (:overflow (if masked
                                             (and (floatp got)
                                                  (> (abs got) (if (typep x 'double-float)
                                                                   most-positive-double-float
                                                                   most-positive-single-float))
                                                  (eql (minusp got) (minusp sign)))
                                             (eq got :overflow)))
                              (t (and (floatp got)
                                      (eql (ignore-errors (rational got))
                                           (* sign want)))))))
                   (unless ok
                     (push (list masked x n got) failures)))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.scale-float
    (scale-float-failures)
  nil)

;;; SCALE-FLOAT treated an infinity or a NaN as a normal number with a
;;; big exponent.  Scaling an infinity down gave a finite number or zero,
;;; scaling one by 0 signaled an overflow, and a NaN scaled down came
;;; back finite.  The argument should come back unchanged, whether or not
;;; the overflow trap is enabled.  A NaN never compares equal, so the
;;; test compares bits.
(defun scale-float-inf-nan-failures ()
  (flet ((bits (x)
           (etypecase x
             (double-float (multiple-value-list (ccl::double-float-bits x)))
             (single-float (ccl::single-float-bits x)))))
    (let ((mode (ccl:get-fpu-mode))
          (failures nil)
          (xs (list (ccl::double-float-from-bits #x7ff00000 0)
                    (ccl::double-float-from-bits #xfff00000 0)
                    (ccl::double-float-from-bits #x7ff80000 0)
                    (ccl::host-single-float-from-unsigned-byte-32 #x7f800000)
                    (ccl::host-single-float-from-unsigned-byte-32 #xff800000)
                    (ccl::host-single-float-from-unsigned-byte-32 #x7fc00000)))
          (ns (list 0 100 -100 5000 -5000 (expt 2 100) (- (expt 2 100)))))
      (unwind-protect
           (dolist (masked '(nil t) (nreverse failures))
             (ccl:set-fpu-mode :overflow (not masked))
             (dolist (x xs)
               (dolist (n ns)
                 (let ((got (handler-case (scale-float x n)
                              (floating-point-overflow () :overflow)
                              (error () :error))))
                   (unless (and (floatp got) (equal (bits got) (bits x)))
                     (push (list masked (bits x) n got) failures))))))
        (apply #'ccl:set-fpu-mode mode)))))

(deftest ccl.scale-float.inf-nan
    (scale-float-inf-nan-failures)
  nil)

;;; (FLOAT ratio 1f0) and (FLOAT ratio 1d0) should return the float
;;; nearest to the ratio, ties to even.  They rounded the numerator and
;;; the denominator to the format before dividing, and rounded a large
;;; quotient to an integer before converting it.  Each test below takes
;;; one family of ratios aimed at one such mistake, and compares each
;;; ratio and its negation with the nearest float computed with
;;; integers.

;;; The rational value of the float of DIGITS bits nearest to R, ties to
;;; even, for an R in the range of normal floats.
(defun float-ratio-nearest (r digits)
  (let* ((a (abs r))
         (e (- (integer-length (numerator a)) (integer-length (denominator a)))))
    (loop while (>= a (expt 2 e)) do (incf e))
    (loop while (< a (expt 2 (1- e))) do (decf e))
    (let ((scale (expt 2 (- digits e))))
      (* (signum r) (/ (round (* a scale)) scale)))))

;;; The ratios among RATIOS, and their negations, that (FLOAT r ONE)
;;; does not convert to the nearest float of DIGITS bits.
(defun float-ratio-failures (one digits ratios)
  (loop for r in ratios
        nconc (loop for x in (list r (- r))
                    unless (= (rational (float x one))
                              (float-ratio-nearest x digits))
                      collect x)))

;;; The case that was reported.
(deftest ccl.float-ratio-rounding.reported
    (float 6069/26411177 1f0)
  2.2978908e-4)

;;; A numerator and a denominator wider than the significand, which are
;;; not exact in the format.  Rounding each of them and then the
;;; quotient got about a quarter of these wrong.
(deftest ccl.float-ratio-rounding.wide-parts
    (append (float-ratio-failures 1f0 24
                                  (loop for i from 1 to 200
                                        collect (/ (+ (expt 2 24) i)
                                                   (expt 3 17))))
            (float-ratio-failures 1d0 53
                                  (loop for i from 1 to 200
                                        collect (/ (+ (expt 2 60) i)
                                                   (expt 3 37)))))
  nil)

;;; Quotients near 2^70, each 1/3 above the halfway point between a
;;; float with an even significand and the next float up, so that the
;;; upper one is nearest.  Rounding to an integer first lands exactly
;;; on the halfway point, and the tie then goes to the even one, which
;;; is wrong for all of these.
(defun float-ratio-above-ties (digits)
  (let ((ulp (expt 2 (- 71 digits))))
    (loop for m below 100
          collect (+ (expt 2 70) (* 2 m ulp) (/ ulp 2) 1/3))))

(deftest ccl.float-ratio-rounding.above-ties
    (append (float-ratio-failures 1f0 24 (float-ratio-above-ties 24))
            (float-ratio-failures 1d0 53 (float-ratio-above-ties 53)))
  nil)

;;; Ratios within a few units of a power of two over a power of two.
;;; Rounding such a quotient can carry it into the next binade, as with
;;; (2^61-1)/(2^60+1), whose nearest double is 2.0d0; a conversion that
;;; doesn't allow for the carry gets 1.0d0.  The negations include
;;; numerators that are negative powers of two, whose INTEGER-LENGTH is
;;; one less than that of their absolute value.
(defun float-ratio-near-powers-of-two ()
  (loop for (a b) in '((31 30) (40 40) (61 60) (80 80) (120 50) (50 120))
        nconc (loop for k from -2 to 2
                    nconc (loop for j from -2 to 2
                                collect (/ (+ (expt 2 a) k)
                                           (+ (expt 2 b) j))))))

(deftest ccl.float-ratio-rounding.boundary
    (append (float-ratio-failures 1f0 24 (float-ratio-near-powers-of-two))
            (float-ratio-failures 1d0 53 (float-ratio-near-powers-of-two)))
  nil)

;;; (FLOAT-SIGN X Y) took the sign of Y from MINUSP, which is false for
;;; -0.0, so it got the sign wrong when Y was a negative zero:
;;; (FLOAT-SIGN -1.0 -0.0) returned 0.0, and (FLOAT-SIGN 1.0 -0.0)
;;; returned -0.0.  The result should have the sign of X, and the
;;; format and magnitude of Y.  -0.0 and 0.0 are EQUALP, so the test
;;; compares signs with one-argument FLOAT-SIGN.
(defparameter *float-sign-args*
  '(1.0 -1.0 0.0 -0.0 2.5 -2.5 1d0 -1d0 0d0 -0d0 2.5d0 -2.5d0))

(deftest ccl.float-sign.negative-zero
    (loop for x in *float-sign-args*
          nconc (loop for y in *float-sign-args*
                      for r = (float-sign x y)
                      unless (and (= (float-sign r) (float-sign x))
                                  (= (abs r) (abs y))
                                  (eql (float-digits r) (float-digits y)))
                        collect (list x y r)))
  nil)

;;; Converting an integer just below 2^1024 to a double-float, or just
;;; below 2^128 to a single-float, rounds up to 2^1024 or 2^128, which
;;; is too big.  FLOAT returned an infinity without signaling an overflow
;;; (it did signal one for the integer 2^1024 itself).  The integers that
;;; round up are the ones at or above 2^1024 - 2^970 and 2^128 - 2^103;
;;; those just below must still convert.
(defun float-bignum-overflow-failures ()
  (let ((mode (ccl:get-fpu-mode))
        (failures nil))
    (unwind-protect
         (progn
           (ccl:set-fpu-mode :overflow t)
           (loop for (one digits emax) in '((1d0 53 1024) (1f0 24 128))
                 do (let ((limit (- (expt 2 emax) (expt 2 (- emax digits 1))))
                          (largest (- (expt 2 emax) (expt 2 (- emax digits)))))
                      (dolist (delta (list 0 1 2 100 (expt 2 (- emax digits 2))))
                        (progn
                          (dolist (sign '(1 -1))
                            (dolist (n (list (- limit delta) (+ limit delta)))
                              (let* ((n (* sign n))
                                     (overflow (>= (abs n) limit))
                                     (got (handler-case (float n one)
                                            (floating-point-overflow () :overflow))))
                                (unless (if overflow
                                            (eq got :overflow)
                                            (eql got (* sign (float largest one))))
                                  (push (list (type-of one) n got) failures))))))))))
      (apply #'ccl:set-fpu-mode mode))
    (nreverse failures)))

(deftest ccl.float-bignum-overflow
    (float-bignum-overflow-failures)
  nil)

;;; A ratio whose quotient rounds up to 2^1024 or 2^128 must signal an
;;; overflow too.  Ratios are converted by different code.
(deftest ccl.float-bignum-overflow.ratio
    (flet ((try (x one)
             (handler-case (float x one)
               (floating-point-overflow () :overflow))))
      (list (try (- (expt 2 1024) (/ (expt 2 970) 3)) 1d0)
            (try (- (expt 2 128) (/ (expt 2 103) 3)) 1f0)))
  (:overflow :overflow))

;;; With the overflow trap masked, FLOAT of a bignum or a ratio that is
;;; too big signaled FLOATING-POINT-OVERFLOW anyway.  It should return an
;;; infinity of the same sign, as SCALE-FLOAT does, and still signal with
;;; the trap enabled.
(defun float-overflow-trap-failures ()
  (let ((mode (ccl:get-fpu-mode))
        (failures nil))
    (unwind-protect
         (dolist (masked '(nil t) (nreverse failures))
           (ccl:set-fpu-mode :overflow (not masked))
           (loop for (one digits emax inf)
                   in (list (list 1d0 53 1024
                                  ccl::double-float-positive-infinity)
                            (list 1f0 24 128
                                  ccl::single-float-positive-infinity))
                 do (dolist (x (list (- (expt 2 emax)
                                        (expt 2 (- emax digits 1)))
                                     (expt 2 emax)
                                     (expt 2 5000)
                                     (- (expt 2 emax)
                                        (/ (expt 2 (- emax digits 1)) 3))
                                     (/ (expt 2 (+ emax 100)) 3)))
                      (dolist (sign '(1 -1))
                        (let* ((x (* sign x))
                               (got (handler-case (float x one)
                                      (floating-point-overflow () :overflow)
                                      (error () :error))))
                          (unless (if masked
                                      (eql got (* sign inf))
                                      (eq got :overflow))
                            (push (list masked (type-of one) x got)
                                  failures)))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.float-overflow-trap
    (float-overflow-trap-failures)
  nil)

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

;;; An infinity is greater (or less) than every integer and ratio, however
;;; large.  BIGNUM-DFLOAT-COMPARE took an infinity for 2^1024, so a bignum
;;; above that compared greater than it, and the compares of a single-float
;;; infinity with a ratio, or with a fixnum that a single-float can't hold,
;;; signaled an error.
(defvar *infinity-compare-one* 1)

(defun infinity-compare-failures ()
  (let* ((mode (ccl:get-fpu-mode)))
    (unwind-protect
         (let* ((failures nil)
                (big (expt 10 400)))
           (ccl:set-fpu-mode :overflow nil)
           (dolist (type '(double-float single-float) failures)
             (let* ((huge (if (eq type 'double-float)
                              most-positive-double-float
                              most-positive-single-float))
                    (inf (* huge (+ 1 *infinity-compare-one*))))
               (dolist (sign '(1 -1))
                 (let ((x (* sign inf)))
                   (dolist (yname '(0 1 -1 most-positive-fixnum most-negative-fixnum
                                    2^64 -2^64 10^400 -10^400 1/3 -1/3
                                    10^400/3 -10^400/3 1/10^400 -1/10^400))
                     ;; The infinity is greater than Y if its sign is +.
                     (let* ((y (ecase yname
                                 ((0 1 -1 1/3 -1/3) yname)
                                 (most-positive-fixnum most-positive-fixnum)
                                 (most-negative-fixnum most-negative-fixnum)
                                 (2^64 (expt 2 64)) (-2^64 (- (expt 2 64)))
                                 (10^400 big) (-10^400 (- big))
                                 (10^400/3 (/ big 3)) (-10^400/3 (- (/ big 3)))
                                 (1/10^400 (/ 1 big)) (-1/10^400 (- (/ 1 big)))))
                            (got (ignore-errors
                                 (list (< x y) (> x y) (<= x y) (>= x y)
                                       (= x y) (/= x y)
                                       (< y x) (> y x) (<= y x) (>= y x)
                                       (= y x) (/= y x)
                                       (eql x (max x y)) (eql x (min x y)))))
                           (want (if (eql sign 1)
                                     '(nil t nil t nil t t nil t nil nil t t nil)
                                     '(t nil t nil nil t nil t nil t nil t nil t))))
                       (unless (equal (mapcar (lambda (v) (and v t)) got) want)
                         (push (list type sign yname) failures)))))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.infinity-rational-compare
    (infinity-compare-failures)
  nil)

;;; A NaN is unordered with every integer and ratio, so = is false, /= is
;;; true, and < and > are false, with the NaN on either side.  The compares
;;; of a NaN with a bignum or a ratio, and with a fixnum that a float can't
;;; hold, answered from the RATIONAL or the exponent of the NaN, or (for a
;;; single-float) signaled an error.  The invalid operation trap is masked,
;;; since CCL signals it for a NaN.  (= and /= of a NaN with a float are in
;;; ccl.nan-equality.)
(defvar *nan-rational-compare-zero* 0)

;;; T or NIL, or :ERROR if the call signals an error.
(defun nan-rational-compare-value (fn &rest args)
  (handler-case (and (apply fn args) t)
    (error () :error)))

;;; Y, or a short description of it if it is long.
(defun nan-rational-compare-label (y)
  (if (> (+ (integer-length (numerator y)) (integer-length (denominator y))) 64)
      (list :big (signum y) (integer-length (numerator y)) (integer-length (denominator y)))
      y))

(defun nan-rational-compare-failures ()
  (let* ((mode (ccl:get-fpu-mode)))
    (unwind-protect
         (let* ((failures nil))
           (ccl:set-fpu-mode :invalid nil)
           (dolist (type '(double-float single-float) failures)
             (let* ((one (if (eq type 'double-float) 1d0 1f0))
                    (zero (float *nan-rational-compare-zero* one))
                    (nan (/ zero zero)))
               ;; (- nan) is a NaN with the opposite sign bit.
               (dolist (n (list nan (- nan)))
                 (dolist (y (list 0 1 -1 most-positive-fixnum most-negative-fixnum
                                  (expt 2 64) (- (expt 2 64))
                                  (expt 10 400) (- (expt 10 400))
                                  1/3 -1/3 (/ (expt 10 30) 3) (/ (expt 10 400))))
                   (dolist (op '(= /= < >))
                     (let ((want (eq op '/=)))
                       (unless (and (eq want (nan-rational-compare-value op n y))
                                    (eq want (nan-rational-compare-value op y n)))
                         (push (list type op (if (eq n nan) :nan :-nan) (nan-rational-compare-label y))
                               failures)))))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.nan-rational-compare
    (nan-rational-compare-failures)
  nil)

;;; Float and rational compares that don't involve an infinity or a NaN
;;; are the same as before.
(deftest ccl.float-rational-compare
    (loop for (x y order)
            in `((1d0 ,(expt 10 400) <) (1d300 ,(expt 10 400) <)
                 (-1d300 ,(- (expt 10 400)) >) (1d300 ,(expt 10 300) >)
                 (1d0 1/3 >) (-1d0 -1/3 <) (0.5d0 1/2 =) (0.25f0 1/4 =)
                 (1f0 1/3 >) (1f30 ,(expt 10 31) <)
                 (1d0 ,most-positive-fixnum <) (1f0 ,most-positive-fixnum <)
                 (1f10 ,(1- (expt 10 10)) >) (1d20 ,(expt 10 20) =)
                 (0d0 0 =) (-0d0 0 =) (0f0 1/3 <))
          unless (let ((fn (ecase order (< #'<) (> #'>) (= #'=))))
                   (and (funcall fn x y)
                        (funcall (ecase order (< #'>) (> #'<) (= #'=)) y x)
                        (not (funcall (ecase order (< #'>=) (> #'<=) (= #'/=)) x y))))
            collect (list x y order))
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

;;; SIGNUM of a negative zero returned a positive zero.  For a zero,
;;; SIGNUM returns its argument, so the sign of a float zero is kept.
(deftest ccl.signum.negative-zero
    (loop for x in (list -0.0f0 -0.0d0 0.0f0 0.0d0)
          unless (eql (signum x) x)
            collect x)
  nil)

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

;;; A NaN is unordered with every number, so <, <=, >, >= and = must
;;; answer false when one argument is a NaN.  Against a rational, the
;;; generic functions got this wrong: the helpers that compare an
;;; integer with a float took a NaN for a number on one side, a ratio
;;; was compared with (RATIONAL nan), and RATIONAL signaled an error
;;; for a single-float NaN.  1, 2^70 and 1/2 take the fixnum, bignum
;;; and ratio paths, and each order of the arguments has its own code.
;;; The single-float NaN covers the single-float helpers and RATIONAL.
;;; The invalid trap is off so that the test does not depend on whether
;;; a compare with a NaN traps.
(defun nan-rational-compare-failures ()
  (let ((mode (ccl:get-fpu-mode))
        (failures nil))
    (unwind-protect
         (progn
           (ccl:set-fpu-mode :invalid nil)
           (dolist (nan (list (ccl::double-float-from-bits #x7ff80000 0)
                              (ccl::host-single-float-from-unsigned-byte-32
                               #x7fc00000))
                        (nreverse failures))
             (dolist (r (list 1 (expt 2 70) 1/2))
               (dolist (op '(< <= > >= =))
                 (dolist (args (list (list nan r) (list r nan)))
                   (when (handler-case (apply op args)
                           (error () :error))
                     (push (cons op args) failures)))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.nan-compare.rational
    (nan-rational-compare-failures)
  nil)

;;; IEEE 754 makes <, <=, > and >= with a NaN operand an invalid
;;; operation, which signals when the invalid trap is enabled (the
;;; default); = and /= are quiet.  When the other argument is
;;; rational, the generic functions detect the NaN in software, so
;;; they have to signal for themselves.  The fixnum case goes through
;;; the helpers that compare an integer with a float, and the ratio
;;; case through the ratio clauses.  The = and /= cases check that
;;; equality stays quiet.
(defun nan-rational-compare-signals ()
  (let ((mode (ccl:get-fpu-mode))
        (nan (ccl::double-float-from-bits #x7ff80000 0)))
    (unwind-protect
         (progn
           (ccl:set-fpu-mode :invalid t)
           (loop for (op x y) in (list (list '< nan 1)
                                       (list '>= 1/2 nan)
                                       (list '= nan 1)
                                       (list '/= nan 1/2))
                 collect (handler-case (funcall op x y)
                           (floating-point-invalid-operation ()
                             :invalid))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.nan-compare.rational.invalid
    (nan-rational-compare-signals)
  (:invalid :invalid nil t))

;;; Compiled = and /= on two floats must be quiet and must find a NaN
;;; unequal to everything, itself included.  On x86 the inline compare
;;; used comisd/comiss, whose unordered result sets ZF just as equal
;;; does, so (= nan nan) was true, /= was false, and both signaled
;;; invalid.  Each function returns the result as a value and also
;;; branches on it, since those take different paths in the compiler.
;;; The 1d0/1f0 cases check that equal floats are still equal.  The
;;; invalid trap is on, so a signal shows up as :invalid.
(defun nan-float-equal-results ()
  (let ((mode (ccl:get-fpu-mode))
        (dnan (ccl::double-float-from-bits #x7ff80000 0))
        (snan (ccl::host-single-float-from-unsigned-byte-32 #x7fc00000))
        (d (compile nil '(lambda (x y)
                          (declare (double-float x y))
                          (list (= x y) (/= x y)
                                (if (= x y) 1 0) (if (/= x y) 1 0)))))
        (s (compile nil '(lambda (x y)
                          (declare (single-float x y))
                          (list (= x y) (/= x y)
                                (if (= x y) 1 0) (if (/= x y) 1 0))))))
    (unwind-protect
         (progn
           (ccl:set-fpu-mode :invalid t)
           (handler-case
               (list (funcall d dnan dnan) (funcall d dnan 1d0)
                     (funcall d 1d0 1d0)
                     (funcall s snan snan) (funcall s snan 1f0)
                     (funcall s 1f0 1f0))
             (floating-point-invalid-operation () :invalid)))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.nan-compare.float-equal
    (nan-float-equal-results)
  ((nil t 0 1) (nil t 0 1) (t nil 1 0)
   (nil t 0 1) (nil t 0 1) (t nil 1 0)))
