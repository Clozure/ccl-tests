;;; weak-value-egc-reap.lisp -- an EGC should delete the entries of a
;;; tenured weak-on-value hash table whose values are garbage
;;; (Trac ticket:852).
;;;
;;; The test tenures an empty weak-on-value table, adds 10000 entries
;;; whose values die at once except for 100 that it keeps, and then
;;; allocates until 100 or so EGCs have run.  It needs no threads; it
;;; lives here because it needs a process of its own, with no full GC
;;; while it runs.  PASS (exit 0) means the EGCs deleted the dead
;;; entries and kept the live ones.  NOT-REAPED or FAIL-LOST-KEPT exits
;;; 42.  A SKIP verdict (EGC off, or a full GC happened) exits 2.
;;;
;;; Contract:  WEAK-VALUE-EGC-REAP-RESULT :BEFORE n :AFTER n :EGCS n
;;;              :FULL-GCS n :VERDICT v
;;;
;;; expected-state: clean
;;;
;;; Measured 2026-11-29.  Fixed by ccl 31f4c827: :AFTER 100 or 101 on
;;; darwinarm64, darwinx8664, solarisx8632 and solarisx8664.  Without it
;;; (for example at 9c461d88), :AFTER 10000 and NOT-REAPED on each.

(in-package :cl-user)

(defconstant +n+ 10000)
(defconstant +nkeep+ 100)

(defvar *h* (make-hash-table :test 'eq :weak :value :size (* 2 +n+)))
(defvar *keep* (make-array +nkeep+))

;; Tenure the (empty) hash vector, so later EGCs see it only through
;; the memo scan.
(ccl:gc)

(dotimes (i +n+)
  (let ((v (list :v i)))
    (when (< i +nkeep+)
      (setf (svref *keep* i) v))
    (setf (gethash (list :k i) *h*) v)))

(defvar *sink* nil)

(defun make-garbage ()
  (dotimes (i 300)
    (setq *sink* (make-array 100000))))

(defun kept-entry-ok-p (v)
  "True if *H* maps the key (:K i) to V, which is (:V i)."
  (block found
    (maphash (lambda (k val)
               (when (eq val v)
                 (return-from found (equal k (list :k (second v))))))
             *h*)
    nil))

(let* ((before (hash-table-count *h*)))
  (multiple-value-bind (total0 full0) (ccl:gccounts)
    (make-garbage)
    (multiple-value-bind (total1 full1) (ccl:gccounts)
      (let* ((after (hash-table-count *h*))
             (kept-ok (every #'kept-entry-ok-p *keep*))
             (verdict (cond ((not (ccl:egc-active-p)) "SKIP-NO-EGC")
                            ((/= full0 full1) "SKIP-FULL-GC")
                            ((not kept-ok) "FAIL-LOST-KEPT")
                            ((<= after (* 2 +nkeep+)) "PASS")
                            (t "NOT-REAPED"))))
        (format t "~&WEAK-VALUE-EGC-REAP-RESULT :BEFORE ~d :AFTER ~d :EGCS ~d ~
                   :FULL-GCS ~d :VERDICT ~a~%"
                before after (- total1 total0) (- full1 full0) verdict)
        (finish-output)
        (ccl:quit (cond ((string= verdict "PASS") 0)
                         ((eql 0 (search "SKIP" verdict)) 2)
                         (t 42)))))))
