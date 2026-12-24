;;; foreign-thread-exit-gc.lisp -- the image must not stop when a foreign
;;; thread exits while another thread starts a GC.  (Issue #770.)
;;;
;;; Where the TCR is kept in thread-specific data, pthread clears that
;;; slot before the destructor that frees the TCR runs.  A suspend signal
;;; in that window found no TCR, and the handler made a new one, which
;;; waits on the lock that the GC holds while it waits for the thread.
;;;
;;; 200 rounds of 32 pthread_create threads that run a callback, with a
;;; thread that runs the GC all the time.  A correct lisp prints PASS and
;;; exits 0.  A broken one stops and ignores SIGTERM, so run-all.sh kills
;;; it with SIGKILL.
;;;
;;; It calls pthread_create, so it is skipped on Windows.  It is also
;;; skipped on linuxx8664, which keeps the TCR in thread-local storage:
;;; this window does not exist there, and a different stop, in making the
;;; TCR of a new thread during a GC, shows up in about 1 run in 20.
;;;
;;; Contract:  FOREIGN-THREAD-EXIT-GC-RESULT :ROUNDS n :VERDICT v
;;;
;;; expected-state: clean

(in-package :cl-user)

(when (or (member :windows-target *features*)
          (and (member :linux-target *features*)
               (member :x8664-target *features*)))
  (format t "~&FOREIGN-THREAD-EXIT-GC-RESULT :ROUNDS 0 :VERDICT SKIP~%")
  (finish-output)
  (ccl:quit 0))

(ccl:defcallback foreign-thread-body (:address arg :address)
  (declare (ignore arg))
  (let ((x nil)) (dotimes (i 2000) (push (make-list 10) x)) (length x))
  (ccl:%null-ptr))

(defun spawn-foreign-threads (n)
  (let ((ids (loop repeat n
                   collect (ccl:%stack-block ((tid 8))
                             (ccl:external-call "pthread_create"
                                                :address tid
                                                :address (ccl:%null-ptr)
                                                :address foreign-thread-body
                                                :address (ccl:%null-ptr)
                                                :int)
                             (ccl:%get-ptr tid)))))
    (dolist (id ids)
      (ccl:external-call "pthread_join" :address id :address (ccl:%null-ptr)
                         :int))))

(let ((rounds 0)
      (gc (ccl:process-run-function "gc"
            (lambda () (loop (ccl:gc) (sleep 0.001))))))
  (dotimes (round 200)
    (spawn-foreign-threads 32)
    (incf rounds))
  (ccl:process-kill gc)
  (format t "~&FOREIGN-THREAD-EXIT-GC-RESULT :ROUNDS ~d :VERDICT ~a~%"
          rounds (if (= rounds 200) "PASS" "FAIL"))
  (finish-output)
  (ccl:quit (if (= rounds 200) 0 1)))
