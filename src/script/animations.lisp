;;;; Animations for scripts: the natives under the Animation, KeyframeEffect
;;;; and getAnimations() of the prelude, and the events of the animations
;;;; (clairn/css's animation.lisp has the timing model).  Animations are
;;;; known to the scripts by their ids.

(defpackage :clairn/script/animations
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:host-flush-layout #:host-style-engine
                #:window #:window-host #:window-js #:window-start-time)
  (:import-from :clairn/script/binding #:call-helper #:dict-get #:dom-throw #:int #:jbool #:js-entry
                #:js-list #:js-object #:js-type-error #:nan-p #:nullish #:num #:str #:target
                #:unwrap-node #:with-window #:wrap)
  (:import-from :clairn/script/events #:fire-event)
  (:import-from :clairn/script/node #:invalidate)
  (:import-from :clairn/script/style #:current-style-engine #:own-style-engine)
  (:import-from :clairn/script/origin #:current-url)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/dom #:connected-p #:element #:element-p)
  (:import-from :clairn/js #:js-array-to-list #:js-number #:js-string #:property #:value-to-boolean)
  (:import-from :clairn/css)
  (:import-from :clairn/css/animation)
  (:export #:dispatch-animation-events #:window-time-origin))
(in-package :clairn/script/animations)

(defun animation-engine ()
  "The style engine that the animations of the window run in."
  (let ((host (window-host *window*)))
    (or (funcall (host-style-engine host)) (own-style-engine))))

(defun window-time-origin (window)
  "The time (ms since the epoch) that performance.now() counts from."
  (window-start-time window))

(defun anim-of (id)
  (or (clairn/css:animation-by-id (animation-engine) (int id))
      (dom-throw "InvalidStateError" "The animation is gone")))

(defun timing-keyword (value allowed default)
  (if (nullish value)
      default
      (let ((k (find (ascii-downcase (str value)) allowed :key #'ascii-downcase
                     :test #'string=)))
        (if k
            (intern (string-upcase k) :keyword)
            (js-type-error "The value '~A' is not one of ~{~A~^, ~}" (str value) allowed)))))

(defun timing-arguments (timing)
  "The keys of CLAIRN/CSS:SET-ANIMATION-TIMING for the timing dictionary
TIMING of the prelude (numbers in ms; Infinity is passed as 1e100)."
  (let ((keys '()))
    (flet ((number-of (name)
             (let ((v (dict-get timing name)))
               (unless (eq v :undefined)
                 (let ((n (num v)))
                   (when (nan-p n) (js-type-error "The ~A is not a number" name))
                   n)))))
      (let ((v (number-of "delay"))) (when v (setf (getf keys :delay) v)))
      (let ((v (number-of "endDelay"))) (when v (setf (getf keys :end-delay) v)))
      (let ((v (number-of "duration"))) (when v (setf (getf keys :duration) v)))
      (let ((v (number-of "iterations"))) (when v (setf (getf keys :iterations) v)))
      (let ((v (number-of "iterationStart"))) (when v (setf (getf keys :iteration-start) v)))
      (let ((v (dict-get timing "direction")))
        (unless (eq v :undefined)
          (setf (getf keys :direction)
                (timing-keyword v '("normal" "reverse" "alternate" "alternate-reverse")
                                :normal))))
      (let ((v (dict-get timing "pseudo")))
        (unless (eq v :undefined)
          (setf (getf keys :pseudo)
                ;; (:other: one that is never styled)
                (and (stringp v)
                     (or (cdr (assoc v '(("::before" . :before) ("::after" . :after)
                                         ("::marker" . :marker))
                                     :test #'string=))
                         :other)))))
      (let ((v (dict-get timing "fill")))
        (unless (eq v :undefined)
          (setf (getf keys :fill)
                (timing-keyword v '("none" "forwards" "backwards" "both" "auto") :auto))))
      (let ((v (dict-get timing "easing")))
        (unless (eq v :undefined)
          (setf (getf keys :easing)
                (or (clairn/css:easing-from-string (str v))
                    (js-type-error "'~A' is not a valid easing" (str v))))))
      (let ((v (dict-get timing "id")))
        (unless (nullish v) (setf (getf keys :name) (str v))))
      (let ((v (dict-get timing "composite")))
        (unless (eq v :undefined)
          (setf (getf keys :composite)
                (timing-keyword v '("replace" "add" "accumulate") :replace)))))
    keys))

(defun keyframe-arguments (frames)
  "The keyframes of the prelude, [[offset, easing, composite, name, value,
...], ...], as CLAIRN/CSS:MAKE-SCRIPT-ANIMATION takes them."
  (mapcar (lambda (frame)
            (let* ((items (js-array-to-list frame))
                   (offset (num (first items)))
                   (easing (or (clairn/css:easing-from-string (str (second items)))
                               (js-type-error "'~A' is not a valid easing"
                                              (str (second items)))))
                   (composite (let ((c (str (third items))))
                                (cond ((string= c "add") :add)
                                      ((string= c "accumulate") :accumulate)
                                      ((string= c "replace") :replace)
                                      (t nil))))
                   (decls '()) (logical '()))
              (loop for (name value) on (cdddr items) by #'cddr
                    do (let ((pairs (handler-case
                                     (let ((clairn/css:*base-url* (current-url)))
                                       (clairn/css:parse-property-value
                                        (str name)
                                        (clairn/css:component-values-from-string (str value))))
                                   (error () nil))))
                         (setf pairs (remove-if (lambda (pair) (clairn/css:pending-p (cdr pair)))
                                                pairs)
                               logical (clairn/css:note-logical-pairs (str name) pairs logical))
                         (dolist (pair pairs)
                           (setf decls (cons pair (remove (car pair) decls :key #'car))))))
              (list offset (if (eq easing :linear) nil easing) (nreverse decls) composite
                    logical)))
          (js-array-to-list frames)))

(defun restyle-animation-target (a)
  (let ((target (clairn/css:anim-target a)))
    (when (and target (element-p target))
      (invalidate :style target))))

(defun js-time (x)
  (cond ((null x) :null)
        ((>= x 1d99) (property (window-js *window*) "Infinity"))
        (t (js-number (clairn/css/animation::dfloat x)))))

(defnative "animNew" (target frames timing)
  (let* ((element (and (not (nullish target)) (unwrap-node target)))
         (a (apply #'clairn/css:make-script-animation (animation-engine)
                   (and (element-p element) element)
                   (keyframe-arguments frames)
                   (timing-arguments timing))))
    (js-number (clairn/css:anim-id a))))

(defun reregister-animation (a)
  "After a change to its effect or timing, A is looked at again in the next
frame (to be replaced, or to finish), unless it is idle or removed."
  (unless (or (eq (clairn/css:animation-play-state a) :idle)
              (eq (clairn/css:anim-replace-state a) :removed))
    (clairn/css/animation::register-anim a)))

(defnative "animSetEffect" (id target frames timing)
  (let ((a (anim-of id))
        (element (and (not (nullish target)) (unwrap-node target))))
    (restyle-animation-target a)
    (clairn/css/animation::unregister-anim a)
    (setf (clairn/css:anim-target a) (and (element-p element) element))
    (clairn/css:set-animation-frames a (keyframe-arguments frames))
    (apply #'clairn/css:set-animation-timing a (timing-arguments timing))
    (reregister-animation a)
    (restyle-animation-target a)
    :undefined))

(defnative "animSetTiming" (id timing)
  ;; (the keys that TIMING has; of a CSS animation, the style no longer sets them)
  (let ((a (anim-of id))
        (keys (timing-arguments timing)))
    (apply #'clairn/css:set-animation-timing a keys)
    (loop for key in keys by #'cddr
          do (pushnew key (clairn/css:anim-timing-overrides a)))
    (setf (clairn/css/animation::anim-cache a) nil)
    (reregister-animation a)
    (restyle-animation-target a)
    :undefined))

(defnative "animSetTimeline" (id origin)
  ;; the originTime of the animation's DocumentTimeline, or null: none
  (let ((a (anim-of id)))
    (clairn/css:animation-set-timeline a (if (nullish origin) nil (num origin)))
    (restyle-animation-target a)
    :undefined))

(defnative "animOp" (id (op :str))
  ;; play, pause, finish, cancel, reverse: null, or the name of the error
  (let* ((a (anim-of id))
         (state (clairn/css:animation-play-state a))
         (pending (clairn/css:anim-pending a))
         ;; (play() of a running animation and pause() of a paused one change
         ;; nothing: they stay as they are, not pending)
         ;; (one time for play() and the pending that follows: a pending
         ;; animation holds the time it was played at, 0 for a new one)
         (now (clairn/css/animation::anim-now a))
         (result (cond ((string= op "play")
                        (or (clairn/css:animation-play a now)
                            (unless (and (eq state :running) (not pending))
                              (clairn/css:animation-make-pending a :play now))))
                       ((string= op "pause")
                        (or (clairn/css:animation-pause a)
                            (unless (and (eq state :paused) (not pending))
                              (clairn/css:animation-make-pending a :pause))))
                       ((string= op "persist") (clairn/css:animation-persist a))
                       ((string= op "finish") (clairn/css:animation-finish a))
                       ;; (the Animation object knows it is cancelled)
                       ((string= op "cancel")
                        (clairn/css/animation::cancel-anim a :events t)
                        (clairn/css/animation::drop-queued-anim-event a :cancel))
                       ((string= op "reverse") (clairn/css:animation-reverse a))
                       (t nil))))
    (restyle-animation-target a)
    (if (eq result :invalid-state) (js-string "InvalidStateError") :null)))

(defnative "animGet" (id (field :str))
  (let ((a (anim-of id)))
    ;; (a CSS animation or transition goes with the style: it may have changed)
    (when (and (clairn/css:anim-markup a) (not (eq (clairn/css:anim-kind a) :script))
               (member field '("playState" "pending") :test #'string=))
      (funcall (host-flush-layout (window-host *window*))))
    (cond ((string= field "playState")
           (js-string (string-downcase (symbol-name (clairn/css:animation-play-state a)))))
          ((string= field "currentTime") (js-time (clairn/css:animation-current-time a)))
          ((string= field "startTime")
           (let ((start (clairn/css:anim-start-time a)))
             (js-time (and start (- start (clairn/css:anim-time-offset a))))))
          ((string= field "playbackRate") (js-number (clairn/css:anim-rate a)))
          ((string= field "name") (js-string (clairn/css:anim-name a)))
          ((string= field "relevant") (jbool (clairn/css:animation-relevant-p a)))
          ((string= field "pending") (jbool (clairn/css:anim-pending a)))
          ((string= field "replaceState")
           (js-string (string-downcase (symbol-name (clairn/css:anim-replace-state a)))))
          (t :undefined))))

(defnative "animSet" (id (field :str) value)
  (let ((a (anim-of id)))
    (cond ((string= field "currentTime")
           (if (nullish value)
               (unless (eq (clairn/css:animation-play-state a) :idle)
                 (js-type-error "currentTime cannot be set to null"))
               (clairn/css:animation-set-current-time a (num value))))
          ((string= field "startTime")
           (clairn/css:animation-set-start-time
            a (if (nullish value) nil (+ (num value) (clairn/css:anim-time-offset a)))))
          ((string= field "playbackRate") (clairn/css:animation-set-rate a (num value)))
          ((string= field "name") (setf (clairn/css:anim-name a) (str value))))
    (restyle-animation-target a)
    :undefined))

(defnative "animComputedTiming" (id)
  (let* ((a (anim-of id))
         (timing (clairn/css:animation-computed-timing a)))
    (js-object "localTime" (js-time (getf timing :local-time))
               "progress" (js-time (getf timing :progress))
               "currentIteration" (js-time (getf timing :current-iteration))
               "activeDuration" (js-time (getf timing :active-duration))
               "endTime" (js-time (getf timing :end-time)))))

(defnative "animTiming" (id)
  (let ((a (anim-of id)))
    (js-object "delay" (js-time (clairn/css:anim-delay a))
               "endDelay" (js-time (clairn/css:anim-end-delay a))
               "duration" (js-time (clairn/css:anim-duration a))
               "iterations" (js-time (clairn/css:anim-iterations a))
               "iterationStart" (js-time (clairn/css:anim-iteration-start a))
               "direction" (js-string (string-downcase (symbol-name (clairn/css:anim-direction a))))
               "fill" (js-string (string-downcase (symbol-name (clairn/css:anim-fill a))))
               "easing" (js-string (clairn/css:easing-string (clairn/css:anim-easing a))))))

(defnative "animKeyframes" (id)
  ;; (the order of the fields of Chrome: offset, easing, composite, the
  ;; properties, computedOffset)
  (let ((a (anim-of id)))
    (js-list (mapcar (lambda (frame)
                       (destructuring-bind (offset easing composite values) frame
                         (let ((o (js-object "offset" (js-number offset)
                                             "easing" (js-string easing)
                                             "composite" (js-string composite))))
                           (dolist (pair values)
                             (setf (property o (camel-case-name (car pair)))
                                   (js-string (cdr pair))))
                           (setf (property o "computedOffset") (js-number offset))
                           o)))
                     (clairn/css:animation-keyframes-for-script a)))))

(defun camel-case-name (name)
  "margin-top -> marginTop, float -> cssFloat."
  (if (string= name "float")
      "cssFloat"
      (with-output-to-string (out)
        (let ((up nil))
          (loop for c across name
                do (cond ((char= c #\-) (setf up t))
                         (up (write-char (ascii-upcase-char c) out) (setf up nil))
                         (t (write-char c out))))))))

(defnative "animCommit" (id)
  (let ((a (anim-of id)))
    (funcall (host-flush-layout (window-host *window*)))
    (js-list (loop for (name . value) in (clairn/css:animation-current-values a)
                   collect (js-list (list (js-string name) (js-string value)))))))

(defun animation-entry (a)
  (setf (clairn/css:anim-scripted a) t)
  (js-list (list (js-number (clairn/css:anim-id a))
                 (js-string (string-downcase (symbol-name (clairn/css:anim-kind a))))
                 (js-string (clairn/css:anim-name a))
                 (let ((target (clairn/css:anim-target a)))
                   (if target (wrap target) :null))
                 (js-pseudo (clairn/css:anim-pseudo a)))))

(defun js-pseudo (pseudo)
  "The pseudoElement of the keyword PSEUDO: \"::before\", ... or null."
  (if pseudo
      (js-string (concat "::" (string-downcase (symbol-name pseudo))))
      :null))

(defnative "animList" (target &optional subtree)
  ;; the relevant animations of TARGET (null: of the document): [[id, kind, name], ...]
  (let ((engine (current-style-engine)))
    (js-list (mapcar #'animation-entry
                     (if (nullish target)
                         (clairn/css:document-animations engine)
                         (clairn/css:element-animations (unwrap-node target)
                                                        (value-to-boolean subtree)))))))

(defnative "animNow" ()
  (js-number (clairn/css:timeline-time (animation-engine))))

;;; ---- the events

(defun dispatch-animation-events (window events)
  "Fire the EVENTS that CLAIRN/CSS:UPDATE-ANIMATIONS gave, in WINDOW."
  (with-window (window)
    (dolist (e events)
      (destructuring-bind (kind target type name elapsed a) e
        (cond
          ((keywordp type)
           ;; finish, cancel: for the Animation object of the scripts, if any
           (js-entry (call-helper "animationEvent" (js-number (clairn/css:anim-id a))
                                  (js-string (string-downcase (symbol-name type))))))
          ((and target (connected-p target))
           (fire-event target type
                       :iface (if (eq kind :css-transition) "TransitionEvent" "AnimationEvent")
                       :bubbles t :composed t
                       :fields (list (if (eq kind :css-transition) "propertyName" "animationName")
                                     (js-string name)
                                     "elapsedTime" (js-number (clairn/css/animation::dfloat elapsed))
                                     "pseudoElement" (let ((p (clairn/css:anim-pseudo a)))
                                                       (if p (js-pseudo p) (js-string "")))))))))))
