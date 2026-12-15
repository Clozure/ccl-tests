;;;-*-Mode: LISP; Package: CL-TEST -*-
;;;
;;; CCL-specific floating-point tests: float arithmetic, conversion and
;;; compares, including infinities and NaNs.
;;;
;;; Like tests.lisp, this is loaded after ansi-tests/ccl.lsp, and the
;;; tests run with the current directory set to ansi-tests/.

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

;;; For a real X with -1 <= x < 1, (acosh x) is i times (acos x).  It
;;; was computed by multiplying a complex ACOS result with a +0.0
;;; imaginary part by i, so its real part was -0.0, even for a rational
;;; argument.  One double, one single and two rational arguments.
(deftest ccl.acosh-real-in-domain-of-acos
    (loop for x in '(0.5d0 -0.5f0 0 -1)
          for r = (acosh x)
          for a = (acos x)
          unless (and (eql (realpart r) (float 0 a))
                      (eql (imagpart r) a))
            collect (list x r))
  nil)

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

;;; SIGNUM of a negative zero returned a positive zero.  For a zero,
;;; SIGNUM returns its argument, so the sign of a float zero is kept.
(deftest ccl.signum.negative-zero
    (loop for x in (list -0.0f0 -0.0d0 0.0f0 0.0d0)
          unless (eql (signum x) x)
            collect x)
  nil)

;;; A NaN is unordered with every number, so <, <=, > and >= are all
;;; false when either argument is one, and (not (< x y)) is true.  Each
;;; compare is compiled generic, open-coded for each float type, under
;;; NOT, and with three arguments, and is called with the NaN on each
;;; side.  = and /= are not tested here (Clozure/ccl#440).
(defvar *nan-compare-zero* 0)

(defun nan-compare-failures ()
  (let* ((mode (ccl:get-fpu-mode)))
    (unwind-protect
         (let* ((failures nil))
           (ccl:set-fpu-mode :invalid nil :division-by-zero nil)
           (dolist (type '(double-float single-float t) failures)
             (let* ((one (if (eq type 'double-float) 1d0 1f0))
                    (nan (/ (float *nan-compare-zero* one)
                            (float *nan-compare-zero* one))))
               (dolist (op '(< <= > >=))
                 (dolist (shape '(:plain :not :three))
                   (let* ((fn (compile nil
                                       `(lambda (x y)
                                          (declare (type ,type x y)
                                                   (optimize (speed 3) (safety 0)))
                                          ,(ecase shape
                                             (:plain `(,op x y))
                                             (:not `(not (,op x y)))
                                             (:three `(,op x y y))))))
                          (want (eq shape :not)))
                     (dolist (args (list (list nan one) (list one nan)))
                       (unless (eq want (and (apply fn args) t))
                         (push (list type shape op
                                     (if (eq nan (first args)) :nan-first :nan-second))
                               failures)))))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.nan-compare
    (nan-compare-failures)
  nil)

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

;;; A NaN is unordered with every number, so = is false and /= is true when
;;; either argument is one, and ZEROP, MINUSP and PLUSP of a NaN are false.
;;; Each is called generic and open-coded, with the NaN on either side.  The
;;; invalid operation trap is masked, since CCL signals it for a NaN.  (The
;;; compares of a NaN with an integer or a ratio are in
;;; ccl.nan-compare.rational, and those with <, <=, > and >= in
;;; ccl.nan-compare.)
(defvar *nan-equality-zero* 0)

;;; T or NIL, or :ERROR if the call signals an error.
(defun nan-equality-value (fn &rest args)
  (handler-case (and (apply fn args) t)
    (error () :error)))

(defun nan-equality-failures ()
  (let* ((mode (ccl:get-fpu-mode)))
    (unwind-protect
         (let* ((failures nil))
           (ccl:set-fpu-mode :invalid nil)
           (dolist (type '(double-float single-float) failures)
             (let* ((one (if (eq type 'double-float) 1d0 1f0))
                    (zero (float *nan-equality-zero* one))
                    (nan (/ zero zero))
                    (other (list nan (- nan) one (- one) zero
                                 (if (eq type 'double-float) 1f0 1d0))))
               ;; (- nan) is a NaN with the opposite sign bit.
               (dolist (n (list nan (- nan)))
                 (dolist (y other)
                   (dolist (op '(= /=))
                     (let ((want (eq op '/=)))
                       (unless (and (eq want (nan-equality-value op n y))
                                    (eq want (nan-equality-value op y n)))
                         (push (list type op :generic n y) failures))))))
               (dolist (op '(= /=))
                 (let* ((fn (compile nil
                                     `(lambda (x y)
                                        (declare (type ,type x y)
                                                 (optimize (speed 3) (safety 0)))
                                        (,op x y))))
                        (self (compile nil
                                       `(lambda (x)
                                          (declare (type ,type x)
                                                   (optimize (speed 3) (safety 0)))
                                          (,op x x))))
                        (want (eq op '/=)))
                   (dolist (args (list (list nan one) (list one nan) (list nan nan)))
                     (unless (eq want (apply #'nan-equality-value fn args))
                       (push (list type op :open-coded) failures)))
                   (unless (eq want (nan-equality-value self nan))
                     (push (list type op :same-argument) failures))))
               (dolist (n (list nan (- nan)))
                 (when (or (nan-equality-value #'zerop n) (nan-equality-value #'minusp n)
                           (nan-equality-value #'plusp n))
                   (push (list type :predicate) failures))))))
      (apply #'ccl:set-fpu-mode mode))))

(deftest ccl.nan-equality
    (nan-equality-failures)
  nil)

;;; Ordinary compares of a float with zero and with a number of another
;;; type are the same as before.
(deftest ccl.float-equality
    (loop for (x y) in `((0d0 0) (-0d0 0) (0f0 0) (1d0 1) (1f0 1) (0.5d0 1/2)
                         (1d20 ,(expt 10 20)) (-1d0 -1))
          unless (and (= x y) (= y x) (not (/= x y)) (not (/= y x)))
            collect (list x y))
  nil)

(deftest ccl.float-inequality
    (loop for (x y) in `((1d0 0) (0d0 1) (1f0 2) (0.5d0 1/3) (1d0 ,(expt 10 30))
                         (1d-300 0) (-1d0 1) (1f0 1/3))
          unless (and (/= x y) (/= y x) (not (= x y)) (not (= y x)))
            collect (list x y))
  nil)

(deftest ccl.float-zerop-minusp
    (values (zerop 0d0) (zerop -0d0) (zerop 0f0) (zerop 1d-300) (zerop -1f0)
          (minusp -1d0) (minusp -0d0) (minusp 1d0) (minusp -1f-30) (minusp -0f0)
          (plusp 1d0) (plusp -0d0))
  t t t nil nil t nil nil t nil t nil)

;;; EXPT of a float to a negative integer returned the reciprocal of the
;;; positive power, which overflows when the result is a subnormal, so
;;; these signaled FLOATING-POINT-OVERFLOW (Clozure/ccl#546).
(deftest ccl.issue#546
    (values (expt 2d0 -1024)            ; the reported case
            (expt 2d0 -1074)            ; least positive double-float
            (expt 2d0 -1075)            ; rounds to zero
            (expt 2f0 -149)             ; least positive single-float
            (expt 2f0 -150))
  5.562684646268003d-309 4.9406564584124654d-324 0d0 1.4012985f-45 0f0)

;;; The fix converts the exponent to a float, after clamping one too big
;;; to convert.  A base of 1 or -1 still gives 1 or -1, and a zero result
;;; still gets its sign from the parity of the exponent.
(deftest ccl.issue#546.huge-exponent
    (values (expt 1d0 (- (expt 10 400)))
            (expt -1d0 (- 1 (expt 10 400)))
            (expt -1f0 (- 1 (expt 10 400)))
            (expt -2d0 (- -1 (expt 2 64)))
            (expt -2f0 (- -1 (expt 2 70))))
  1d0 -1d0 -1f0 -0d0 -0f0)

;;; Results that did not overflow are the same as before: (expt x -1) is
;;; still (/ x), a result too big for the format still overflows, and an
;;; exact complex base is still raised exactly.
(deftest ccl.issue#546.unchanged
    (values (eql (expt 1.8964981665016996d0 -1) (/ 1.8964981665016996d0))
            (handler-case (expt 0.5d0 -1024)
              (floating-point-overflow () :overflow))
            (handler-case (expt 0.5f0 -128)
              (floating-point-overflow () :overflow))
            (expt #c(0 1) (- -1 (expt 2 64))))
  t :overflow :overflow #c(0 -1))

;;; The same for a complex float base: b^-e overflowed, so these signaled
;;; FLOATING-POINT-OVERFLOW, or gave NaNs on arm64.  The signs of the zero
;;; parts are not specified, so compare with =.
(deftest ccl.issue#546.complex
    (values (= (expt #c(85.4 12.6) -178) 0)          ; the reported case
            (= (expt #c(85.4d0 12.6d0) -178) 0)
            (= (expt #c(2d0 0d0) -1074) least-positive-double-float)
            (= (expt #c(0d0 2d0) -1074)               ; i^-1074 is -1
               (- least-positive-double-float))
            (= (expt #c(2f0 0f0) -149) least-positive-single-float))
  t t t t t)

;;; Complex results that did not overflow are the same as before.
(deftest ccl.issue#546.complex-unchanged
    (values (eql (expt #c(3d0 4d0) -1) (/ #c(3d0 4d0)))
            (eql (expt #c(1.5d0 -0.25d0) -7)
                 (/ 1 (expt #c(1.5d0 -0.25d0) 7)))
            (eql (expt #c(0.5f0 0.5f0) -200)
                 (/ 1 (expt #c(0.5f0 0.5f0) 200))))
  t t t)
