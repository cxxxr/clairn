;;;; The event loop of a page: timers and work that finishes later
;;;; (network requests of scripts, images).
;;;;
;;;; Everything that touches the page runs in the main flow.  Work started
;;;; with START-ASYNC runs elsewhere (a thread on SBCL, a computation on
;;;; clysm) and only its callback comes back to the main flow, through
;;;; RUN-READY.  The window calls RUN-READY on each (:tick) event; without a
;;;; window RUN-UNTIL-IDLE drives the loop.

(defpackage :clairn/loop
  (:use :cl :clairn/util)
  (:import-from :clairn/platform)
  (:export #:event-loop #:make-event-loop #:*loop* #:set-timer #:clear-timer
           #:start-async #:post-from-async #:post-task #:run-ready #:run-until-idle #:run-for #:loop-busy-p
           #:next-delay #:loop-in-flight #:loop-after-task #:event-loop-frozen
           #:add-background-loop #:remove-background-loop))

(in-package :clairn/loop)

(defstruct (timer (:constructor make-timer (id due function interval &optional weak)))
  id due function interval
  ;; true: RUN-UNTIL-IDLE does not wait for it (it runs when the loop runs
  ;; anyway: the boundaries of the iterations of an animation not drawn)
  weak)

(defstruct event-loop
  (timers '())               ; sorted by due time
  (tasks '())                ; functions to run at the next RUN-READY, oldest first
  (next-id 1)
  (in-flight 0)              ; asynchronous works not finished yet
  (after-task nil)           ; called after each task (the microtask checkpoint)
  (frozen nil))              ; true while its page is in the back/forward cache:
                             ; the work that finishes waits in TASKS

(defvar *loop* nil "The event loop of the page whose code runs.")

(defvar *background-loops* '()
  "The loops that belong to no page (those of service workers): whichever
loop runs (RUN-READY) runs their tasks and timers too, and waits for them.")

(defun add-background-loop (loop)
  (pushnew loop *background-loops*)
  (clairn/platform:schedule-tick 0))

(defun remove-background-loop (loop)
  (setf *background-loops* (remove loop *background-loops*)))

(defun loops-with (loop)
  "LOOP and the background loops."
  (if (member loop *background-loops*)
      *background-loops*
      (cons loop *background-loops*)))

(defun now () (clairn/platform:current-time-ms))

(defun set-timer (loop function delay-ms &optional interval weak)
  "Call FUNCTION in DELAY-MS; with INTERVAL (ms), again every INTERVAL.
WEAK: RUN-UNTIL-IDLE does not wait for it.  Returns the timer's id."
  (let* ((id (event-loop-next-id loop))
         (timer (make-timer id (+ (now) (max 0 delay-ms)) function interval weak)))
    (incf (event-loop-next-id loop))
    (setf (event-loop-timers loop)
          (merge 'list (event-loop-timers loop) (list timer) #'< :key #'timer-due))
    (clairn/platform:schedule-tick (max 0 delay-ms))
    id))

(defun clear-timer (loop id)
  (setf (event-loop-timers loop)
        (delete id (event-loop-timers loop) :key #'timer-id))
  nil)

(defun post-task (loop function)
  "Run FUNCTION at the next turn of the loop."
  (setf (event-loop-tasks loop) (append (event-loop-tasks loop) (list function)))
  (clairn/platform:schedule-tick 0)
  nil)

(defun run-posted (loop function)
  "Run FUNCTION, posted to the main flow, as a task of LOOP."
  (if (event-loop-frozen loop)
      ;; the page is in the back/forward cache: when it is shown again
      (setf (event-loop-tasks loop) (append (event-loop-tasks loop) (list function)))
      (let ((*loop* loop))
        (funcall function)
        (when (event-loop-after-task loop) (funcall (event-loop-after-task loop))))))

(defun start-async (loop function callback)
  "Call FUNCTION away from the main flow (it may use the network, not the
page); then CALLBACK is called with its values in the main flow."
  (incf (event-loop-in-flight loop))
  (clairn/platform:run-async
   function
   (lambda (&rest values)
     ;; (posted: RUN-READY of whatever loop is current calls this)
     (decf (event-loop-in-flight loop))
     (run-posted loop (lambda () (apply callback values)))))
  nil)

(defun post-from-async (loop function)
  "From the work of START-ASYNC, before it ends: have FUNCTION called in the
main flow as a task of LOOP (after what was posted before it)."
  (clairn/platform:post (lambda () (run-posted loop function))))

(defun run-task (loop function)
  (let ((*loop* loop))
    (funcall function)
    (when (event-loop-after-task loop) (funcall (event-loop-after-task loop)))))

(defun run-loop-work (loop start budget-ms)
  "Run the tasks and the due timers of LOOP (RUN-READY).  True when any ran."
  (let ((ran nil))
    (loop
      (let ((task (pop (event-loop-tasks loop))))
        (unless task (return))
        (setf ran t)
        (run-task loop task))
      (when (> (- (now) start) budget-ms) (return)))
    (loop
      (let ((timer (first (event-loop-timers loop))))
        (unless (and timer (<= (timer-due timer) (now))) (return))
        (pop (event-loop-timers loop))
        (when (timer-interval timer)
          (setf (timer-due timer) (+ (now) (max 4 (timer-interval timer))))
          (setf (event-loop-timers loop)
                (merge 'list (event-loop-timers loop) (list timer) #'< :key #'timer-due)))
        (setf ran t)
        (run-task loop (timer-function timer))
        ;; the tasks that the timer posted come before the next timer:
        ;; they were queued first (not the ones that they post, or a task
        ;; that posts another would keep the timers from running)
        (dotimes (i (length (event-loop-tasks loop)))
          (let ((task (pop (event-loop-tasks loop))))
            (unless task (return))
            (run-task loop task))))
      (when (> (- (now) start) budget-ms) (return)))
    ran))

(defun run-ready (loop &key (budget-ms 50))
  "Run what is ready: finished asynchronous work, posted tasks and due
timers (of LOOP and of the background loops), for at most about
BUDGET-MS.  True when anything ran."
  (let ((ran nil) (start (now)))
    (dolist (function (clairn/platform:take-posted))
      (setf ran t)
      (funcall function))
    (dolist (l (loops-with loop))
      (when (run-loop-work l start budget-ms) (setf ran t)))
    (let ((delay (next-delay loop)))
      (when delay (clairn/platform:schedule-tick delay)))
    ran))

(defun next-delay-1 (loop strong)
  (let ((timer (if strong
                   (find nil (event-loop-timers loop) :key #'timer-weak)
                   (first (event-loop-timers loop)))))
    (cond ((event-loop-tasks loop) 0)
          (timer (max 0 (- (timer-due timer) (now))))
          (t nil))))

(defun next-delay (loop &optional strong)
  "ms until the loop (or a background loop) has something to do, 0 when it
has now, NIL when it only waits for asynchronous work (or for nothing).
STRONG: of the timers that are not weak."
  (let ((best nil))
    (dolist (l (loops-with loop))
      (let ((d (next-delay-1 l strong)))
        (when (and d (or (null best) (< d best))) (setf best d))))
    best))

(defun in-flight (loop)
  "The asynchronous works of LOOP and the background loops not finished yet."
  (loop for l in (loops-with loop) sum (event-loop-in-flight l)))

(defun loop-busy-p (loop)
  "True when the loop has tasks, timers or unfinished asynchronous work
\(and the tasks and works of the background loops)."
  (or (event-loop-tasks loop) (event-loop-timers loop)
      (plusp (in-flight loop))
      (some #'event-loop-tasks *background-loops*)))

(defun run-until-idle (loop &key (max-ms 5000) (ignore-timers-after 1000) until)
  "Drive LOOP without a window until it has nothing left to do, for at
most MAX-MS.  Timers due later than IGNORE-TIMERS-AFTER ms from now (and
repeating ones, after that time), and weak ones, do not keep it running.
UNTIL: a function; once it returns true (after the tasks that were ready
ran) the loop stops."
  (let ((start (now)))
    (loop
      (run-ready loop)
      (when (and until (funcall until)) (return))
      (let ((elapsed (- (now) start))
             (delay (next-delay loop t))
             (waiting (plusp (in-flight loop))))
        (when (>= elapsed max-ms) (return))
        (cond ((and delay (<= (+ elapsed delay) ignore-timers-after))
               (clairn/platform:wait-for-posted (min delay (- max-ms elapsed))))
              (waiting
               (clairn/platform:wait-for-posted (min 50 (- max-ms elapsed))))
              (t (return)))))
    loop))

(defun run-for (loop ms &key until)
  "Drive LOOP without a window for MS ms: what is ready runs, and the
timers that become due within that time (however far ahead they are).
Returns earlier when nothing more would happen in that time: no timer is
due before its end and no asynchronous work is in flight; or once the
function UNTIL returns true."
  (let ((end (+ (now) ms)))
    (loop
      (run-ready loop)
      (when (and until (funcall until)) (return))
      (let ((left (- end (now)))
            (delay (next-delay loop))
            (waiting (plusp (in-flight loop))))
        (cond ((<= left 0) (return))
              ((and delay (<= delay left))
               (clairn/platform:wait-for-posted (min delay left)))
              (waiting (clairn/platform:wait-for-posted (min 50 left)))
              (t (return)))))
    loop))
