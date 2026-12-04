;;; interrupt-signal-sleep.lisp -- the process-interrupt signal sent to the
;;; whole process while the main thread sleeps.
;;;
;;; MECHANISM.  The ff-call, syscall and callback subprims store
;;; tcr->save_vsp and tcr->save_fp a few instructions before switching
;;; to foreign valence, and reload the lisp stack and frame pointers
;;; from them when the foreign call returns.  A process-interrupt
;;; signal taken between the store and the valence switch runs lisp
;;; through callback_to_lisp, which pointed those fields below its
;;; exception callback frame and left them there.  The reload then
;;; lands in the dead frame and the thread returns to garbage.  Fixed
;;; by Clozure/ccl#671: callback_to_lisp now puts the fields back.
;;;
;;; A sender thread calls kill(getpid(), SIGPWR) in a loop for *RUN-SECONDS*,
;;; so a signal can land on either thread.  No lisp code sends
;;; PROCESS-INTERRUPT, so each signal finds an empty interrupt queue.  Both
;;; threads start ff-calls all the time, the sender for kill and the main
;;; thread for its short sleeps, so now and then a signal lands in the
;;; window at the start of one.  A crash kills the process before it can
;;; print a result; run-all.sh reads the exit status and its external
;;; timeout is the last guard.
;;;
;;; Linux only.  On other platforms it prints PASS at once and exits 0.
;;;
;;; Prints one result line and quits:
;;;   INTERRUPT-SIGNAL-SLEEP-RESULT: PASS ...   exit 0
;;;   INTERRUPT-SIGNAL-SLEEP-RESULT: FAIL ...   exit 42
;;;
;;; expected-state linuxx8664: clean (fixed by 68014291, Clozure/ccl#671)
;;; expected-state linuxarm64: clean

(in-package :cl-user)

(defparameter *run-seconds* 60)
;;; SIGPWR on Linux, which is SIGNAL_FOR_PROCESS_INTERRUPT there.
(defparameter *signal* 30)

(defvar *done* nil)
(defvar *signals* 0)

(defun report (ok fmt &rest args)
  (format t "~&INTERRUPT-SIGNAL-SLEEP-RESULT: ~:[FAIL~;PASS~] ~?~%" ok fmt args)
  (finish-output)
  (if ok
    (ccl:quit 0)
    (ccl:external-call "_exit" :int 42 :void)))

#-linux-target
(report t "skipped: Linux only")

(defun sender ()
  (let ((pid (ccl:external-call "getpid" :int)))
    (loop until *done*
          do (ccl:external-call "kill" :int pid :int *signal* :int)
             (incf *signals*))))

(let ((sender (ccl:process-run-function "sender" #'sender))
      (end (+ (get-internal-real-time)
              (* *run-seconds* internal-time-units-per-second))))
  (loop while (< (get-internal-real-time) end)
        do (sleep 0.01))
  (setq *done* t)
  (unless (ccl:process-wait-with-timeout
           "join" (* 30 ccl::*ticks-per-second*)
           (lambda () (ccl::process-exhausted-p sender)))
    (report nil "the sender did not exit, ~d signals sent" *signals*))
  (report (plusp *signals*) "~d s, ~d signals sent" *run-seconds* *signals*))
