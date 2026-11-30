;;; weak-value-hash-gc.lisp -- weak-on-value hash tables must survive
;;; many threads that add and remove entries while the GC runs.
;;;
;;; This is the weak-on-value twin of weak-key-hash-gc.lisp, in the
;;; spirit of the test case in Trac ticket:717.  Lisp makes a hash
;;; vector, then sets its weak flags (%grow-hash-table does so only after
;;; it copies the entries).  A GC in between can tenure the vector while
;;; it is not weak, and then no GC puts it on the weak list.  An EGC that
;;; still does weak processing of the vector leaves the keys of live
;;; values unmarked, and the table then holds pointers to freed memory.
;;;
;;; Eight threads add entries to two weak-on-value tables, one lock-free
;;; and one locked.  Each key and value is a fresh item with the same
;;; tag; the table holds the only reference to the key.  Each thread
;;; keeps its last few entries alive and checks that the table still maps
;;; each kept key to its value.  Now and then it reads every entry back.
;;; A correct lisp prints the PASS line and exits 0.  A broken one prints
;;; a bad entry or an error and exits 42, or dies in the GC.
;;;
;;; Contract:  WEAK-VALUE-HASH-GC-RESULT :GCS n :VERDICT v
;;;
;;; expected-state: clean
;;;
;;; Measured 2026-11-29, 30 s runs.  With ccl 31f4c827 (EGC does weak
;;; processing of weak-on-value vectors, on top of 9c461d88): clean on
;;; darwinarm64 (6/6), darwinx8664 (4/4) and solarisx8632 (3/3).  On
;;; solarisx8664 7 of 8 runs were clean; the other died on an unhandled
;;; alloc trap, which kernels without 31f4c827 also did, so it is not
;;; this defect.
;;;
;;; Before 31f4c827 the EGC did no weak processing of these vectors, so
;;; this test runs clean there too.  What it guards against is doing
;;; that processing without 9c461d88: such a kernel failed 2 of 3 runs on
;;; darwinarm64 and 2 of 2 on solarisx8632, within seconds.  It did not
;;; fail on x86-64 (0 of 5 runs), so the test is weaker there.

(in-package :cl-user)

(defparameter *seconds* 30
  "How long the threads run.")

(defparameter *integrity* nil
  "If true, turn on the GC integrity check.")

(defvar *stop* nil)
(defvar *bad* nil)

(defun report (verdict)
  (format t "~&WEAK-VALUE-HASH-GC-RESULT :GCS ~d :VERDICT ~a~@[ :WHAT ~a~]~%"
          (ccl:gccounts) verdict *bad*)
  (finish-output))

(defvar *tables*
  (list (make-hash-table :test 'eq :weak :value :shared t
                         :lock-free :shared)
        (make-hash-table :test 'eq :weak :value :shared t
                         :lock-free nil)))

(defstruct item tag (payload (make-array 5 :initial-element 0)))

(defun make-checked-item (tag)
  (let ((i (make-item :tag tag)))
    (setf (svref (item-payload i) 0) tag)
    i))

(defun item-ok-p (x)
  (and (item-p x)
       (simple-vector-p (item-payload x))
       (eql (svref (item-payload x) 0) (item-tag x))))

(defun fail (what)
  (unless *bad* (setq *bad* what))
  (setq *stop* t))

(defun check-table (h)
  (maphash (lambda (k v)
             (unless (and (item-ok-p k)
                          (item-ok-p v)
                          (eql (item-tag k) (item-tag v)))
               (fail (format nil "bad entry ~s"
                             (ignore-errors
                              (prin1-to-string (cons k v)))))))
           h))

(defconstant +nkeep+ 16)

(defun worker (seed)
  (handler-case
      (let ((rs (make-random-state t))
            (keep (make-array +nkeep+ :initial-element nil))
            (n 0))
        (loop until *stop* do
          (dolist (h *tables*)
            (let* ((tag (+ seed (* 8 (random 100000 rs))))
                   (k (make-checked-item tag))
                   (v (make-checked-item tag))
                   (slot (mod n +nkeep+))
                   (old (svref keep slot)))
              ;; OLD's value has been alive since it was added, so
              ;; the table must still have it.
              (when old
                (destructuring-bind (oh ok . ov) old
                  (unless (eq (gethash ok oh) ov)
                    (fail (format nil "lost kept entry ~s"
                                  (ignore-errors
                                   (prin1-to-string ov)))))
                  (when (zerop (mod n 3))
                    (remhash ok oh))))
              (setf (gethash k h) v)
              ;; Keep every other new entry alive for a while; the
              ;; value of the rest dies at once.
              (setf (svref keep slot)
                    (if (oddp n) (list* h k v) nil))
              (when (zerop (mod n 1000))
                (check-table h))
              (incf n)))))
    (error (c)
      (fail (format nil "error ~a" c)))))

(when *integrity*
  (setq ccl::*gc-event-status-bits*
        (logior 4 ccl::*gc-event-status-bits*)))

(dotimes (i 1000)
  (dolist (h *tables*)
    (setf (gethash (make-checked-item i) h) (make-checked-item i))))
;; Tenure the hash vectors.
(ccl:gc)

(let ((procs (loop for i below 8
                   collect (let ((seed i))
                             (ccl:process-run-function
                              (format nil "weak-value-~d" seed)
                              (lambda () (worker seed)))))))
  (loop repeat *seconds* until *stop* do (sleep 1))
  (setq *stop* t)
  (mapc #'ccl:join-process procs)
  (dolist (h *tables*) (check-table h))
  (report (if *bad* "FAIL" "PASS"))
  (ccl:quit (if *bad* 42 0)))
