;;;; Where the time goes: each stage of the work (fetching, parsing, styles,
;;;; layout, painting, scripts...) adds the time spent in it to a counter.
;;;; Only ANSI Common Lisp here.
;;;;
;;;; The counters are exclusive: a stage entered inside another (a layout
;;;; that a script asks for) stops the clock of the outer one meanwhile, so
;;;; that the counters add up to the time that passed.  The time spent
;;;; outside any stage goes to :OTHER, the time spent waiting (for a timer,
;;;; for the network) to :IDLE.  scripts/bench-pages reads them.

(defpackage :clairn/stages
  (:nicknames :clairn.stages)
  (:use :cl)
  (:export #:with-stage #:without-stages #:+stages+ #:reset-stage-times #:stage-times
           #:*clock* #:now-ms))

(in-package :clairn/stages)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +stages+
    #(:other :fetch :decode :parse :css :style :layout :images :paint :render :script
      :idle)
    "The stages, in the order they are reported.")

  (defun stage-index (stage)
    (or (position stage +stages+) (error "unknown stage ~S" stage))))

(defvar *clock*
  (lambda () (/ (* (get-internal-real-time) 1000d0) internal-time-units-per-second))
  "A function that gives the time in ms, a double.  The platform sets one
finer than GET-INTERNAL-REAL-TIME (which may count in ms, or coarser).")

(defun now-ms ()
  "The time in ms (a double) of *CLOCK*: only differences mean anything."
  (funcall *clock*))

;;; (a vector rather than a hash table: the threads that fetch on SBCL may
;;; touch it; at worst they add to the wrong counter, see WITH-STAGE)
(defvar *times* (make-array (length +stages+) :initial-element 0d0))

(defvar *stage* 0
  "The index in +STAGES+ of the stage whose clock runs, NIL when nothing is
counted (WITHOUT-STAGES).")

(defvar *mark* 0d0
  "When the clock of *STAGE* was last read.")

(defun switch-stage (index)
  "Charge the time since the mark to the current stage and start the clock
of INDEX.  The previous stage."
  (let ((now (now-ms))
        (previous *stage*))
    (incf (svref *times* previous) (- now *mark*))
    (setf *mark* now
          *stage* index)
    previous))

(defmacro with-stage ((stage) &body body)
  "Run BODY with its time counted under STAGE (a keyword of +STAGES+).
Inside :FETCH nothing else is counted: the fetches done several at a
time (CLAIRN.PLATFORM:PMAP) would mix their stages."
  (let ((index (stage-index stage)) (outer (gensym "OUTER")))
    `(if (or (eql *stage* ,index) (eql *stage* ,(stage-index :fetch)) (null *stage*))
         (progn ,@body)
         (let ((,outer (switch-stage ,index)))
           (unwind-protect (progn ,@body)
             (switch-stage ,outer))))))

(defmacro without-stages (&body body)
  "Run BODY counting nothing: the body of a thread other than the main one
(on SBCL), whose time is not the main thread's."
  `(let ((*stage* nil))
     ,@body))

(defun reset-stage-times ()
  "Start counting again from zero."
  (fill *times* 0d0)
  (setf *mark* (now-ms)))

(defun stage-times ()
  "The time counted for each stage since RESET-STAGE-TIMES: a plist
stage -> ms (a double)."
  (when *stage* (switch-stage *stage*))
  (loop for stage across +stages+
        for ms across *times*
        append (list stage ms)))
