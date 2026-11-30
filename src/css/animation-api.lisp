;;;; The animations as scripts and the window see them: the animations
;;;; made by scripts (getKeyframes), the listing (getAnimations) and the
;;;; frames (UPDATE-ANIMATIONS).

(defpackage :clairn/css/animation-api
  (:use :cl :clairn.util)
  (:import-from :clairn.dom)
  (:import-from :clairn/css/properties #:prop #:prop-name #:prop-index #:pending #:easing-string
                #:+display+ #:*props*)
  (:import-from :clairn/css/cascade #:engine-document #:engine-animations #:engine-animations-live
                #:computed-value-string)
  (:import-from :clairn/css/animation #:+forever+ #:forever-p #:dfloat #:make-keyframe
                #:keyframe-offset #:keyframe-easing #:keyframe-logical #:keyframe-decls-for
                #:resolve-current-color #:anim-id #:anim-kind #:anim-engine #:anim-target
                #:anim-pseudo #:anim-name #:anim-position #:anim-frames #:anim-keyframe-easing
                #:anim-property #:anim-from #:anim-to #:anim-delay #:anim-end-delay
                #:anim-duration #:anim-iterations #:anim-iteration-start #:anim-direction
                #:anim-fill #:anim-easing #:anim-rate #:anim-pending #:anim-composite
                #:anim-timeline #:anim-replace-state #:anim-cache #:anim-last-phase
                #:anim-last-iteration #:anim-last-sample #:anim-finish-notified #:anim-class
                #:timeline-time #:progress-timeline-p #:new-anim #:anim-active-duration
                #:animation-effect-end #:animation-current-time #:animation-play-state
                #:anim-timing #:anim-sample-key #:all-element-anims #:element-anims
                #:unregister-anim #:*pending-animation-events* #:cancel-anim #:forget-anim
                #:discrete-index-p* #:custom-transition-text #:pseudo-element-absent-p
                #:resolve-pending #:animation-relevant-p)
  (:import-from :clairn/css/style #:pseudo-style)
  (:export #:make-script-animation #:set-animation-frames #:set-animation-timing
           #:animation-keyframes-for-script #:animation-current-values #:element-animations
           #:document-animations #:scroll-timeline-changes #:update-animations))
(in-package :clairn/css/animation-api)

;;; ---- animations made by scripts

(defun make-script-animation (engine target frames &rest timing)
  "An idle animation of TARGET (an element or NIL) with the keyframes
FRAMES, a list of (offset easing decls composite logical): LOGICAL as
NOTE-LOGICAL-PAIRS makes it.  TIMING: the keys :delay :end-delay
:duration :iterations :iteration-start :direction :fill :easing :name."
  (let ((a (new-anim engine :script target)))
    (set-animation-frames a frames)
    (apply #'set-animation-timing a timing)
    a))

(defun set-animation-frames (a frames)
  (setf (anim-frames a)
        (stable-sort (mapcar (lambda (f)
                               (let ((kf (make-keyframe (dfloat (first f)) (second f) (third f)
                                                        (fourth f))))
                                 (setf (keyframe-logical kf) (fifth f))
                                 kf))
                             frames)
                     #'< :key #'keyframe-offset)
        (anim-cache a) nil
        (anim-keyframe-easing a) :linear))

(defun set-animation-timing (a &key (delay nil delay-p) (end-delay nil end-p)
                                 (duration nil duration-p) (iterations nil iterations-p)
                                 (iteration-start nil start-p) (direction nil direction-p)
                                 (fill nil fill-p) (easing nil easing-p) (name nil name-p)
                                 (composite nil composite-p) (pseudo nil pseudo-p))
  (when delay-p (setf (anim-delay a) (dfloat delay)))
  (when end-p (setf (anim-end-delay a) (dfloat end-delay)))
  (when duration-p (setf (anim-duration a) (min +forever+ (max 0d0 (dfloat duration)))))
  (when iterations-p (setf (anim-iterations a) (min +forever+ (max 0d0 (dfloat iterations)))))
  (when start-p (setf (anim-iteration-start a) (max 0d0 (dfloat iteration-start))))
  (when direction-p (setf (anim-direction a) direction))
  (when fill-p (setf (anim-fill a) (if (eq fill :auto) :none fill)))
  (when easing-p (setf (anim-easing a) easing))
  (when name-p (setf (anim-name a) name))
  (when composite-p (setf (anim-composite a) composite (anim-cache a) nil))
  (when (and pseudo-p (not (eq pseudo (anim-pseudo a))))
    (setf (anim-pseudo a) pseudo (anim-cache a) nil))
  a)

(defun anim-target-style (a)
  "The computed style of what A animates (its element or pseudo-element)."
  (let ((target (anim-target a)))
    (and target
         (or (and (anim-pseudo a)
                  (clairn.dom:element-style target)
                  (pseudo-style (anim-engine a) target (anim-pseudo a)))
             (clairn.dom:element-style target)))))

(defun animation-keyframes-for-script (a)
  "The keyframes of A for getKeyframes(): a list of (offset easing composite
((name . text) ...)).  As Chrome, a property that the keyframes at 0 or 1
do not give takes there the value of the element without the animation: in
the keyframe at that offset, or in one added (composite replace)."
  (let* ((cache (anim-cache a))
         (base (or (car cache) (anim-target-style a)))
         (values (cdr cache))
         (default-easing (easing-string (or (anim-keyframe-easing a) :linear)))
         (names '()))
    (labels ((text (prop value)
               (if (and value base (anim-target a))
                   (let ((s (copy-seq base)))
                     (setf (svref s (prop-index prop)) value)
                     (computed-value-string s prop))
                   "")))
      ;; a transition: from its start value to its end value
      (when (and (eq (anim-kind a) :css-transition) (stringp (anim-property a)))
        (return-from animation-keyframes-for-script
          (list (list 0 "linear" "auto" (list (cons (anim-property a) (custom-transition-text a 0d0))))
                (list 1 "linear" "auto" (list (cons (anim-property a) (custom-transition-text a 1d0)))))))
      (when (eq (anim-kind a) :css-transition)
        (let ((prop (svref *props* (anim-property a))))
          (return-from animation-keyframes-for-script
            (list (list 0 "linear" "auto" (list (cons (prop-name prop) (text prop (anim-from a)))))
                  (list 1 "linear" "auto" (list (cons (prop-name prop) (text prop (anim-to a))))))))))
    (labels ((text (prop value)
               (if (and value base (anim-target a))
                   (let ((s (copy-seq base)))
                     (setf (svref s (prop-index prop)) value)
                     (computed-value-string s prop))
                   ""))
             (underlying (prop)
               (text prop (and base (resolve-current-color (prop-index prop)
                                                           (svref base (prop-index prop))
                                                           base)))))
      (let ((frames
              (loop for kf in (anim-frames a)
                    for i from 0
                    collect (list (keyframe-offset kf)
                                  (easing-string (or (keyframe-easing kf)
                                                     (anim-keyframe-easing a) :linear))
                                  "auto"
                                  (let ((computed (third (nth i values))))
                                    (mapcar (lambda (pair)
                                              (pushnew (car pair) names)
                                              (cons (car pair)
                                                    (text (car pair)
                                                          (cdr (assoc (prop-index (car pair))
                                                                      computed)))))
                                            (keyframe-decls-for kf base))))))
            (props (remove-if (lambda (prop) (discrete-index-p* (prop-index prop)))
                              (reverse names))))
        (flet ((fill-end (offset at-end)
                 (let ((frame (if at-end
                                   (find offset frames :key #'first :test #'= :from-end t)
                                   (find offset frames :key #'first :test #'=)))
                        (missing (remove-if (lambda (prop)
                                              (some (lambda (f)
                                                      (and (= (first f) offset)
                                                           (assoc prop (fourth f))))
                                                    frames))
                                            props)))
                   (when missing
                     (let ((added (mapcar (lambda (prop) (cons prop (underlying prop)))
                                          missing)))
                       (if frame
                           (setf (fourth frame) (append (fourth frame) added))
                           (let ((new (list offset default-easing "replace" added)))
                             (setf frames (if at-end
                                              (append frames (list new))
                                              (cons new frames))))))))))
          (fill-end 0d0 nil)
          (fill-end 1d0 t))
        ;; (as Chrome: each keyframe lists its properties in one order,
        ;; whichever keyframe gave them; here the order they first appear)
        (let ((order (reverse names)))
          (dolist (f frames)
            (setf (fourth f)
                  (stable-sort (copy-list (fourth f)) #'<
                               :key (lambda (pair)
                                      (or (position (car pair) order) 0))))))
        (mapcar (lambda (f)
                  (list (first f) (second f) (third f)
                        (mapcar (lambda (pair) (cons (prop-name (car pair)) (cdr pair)))
                                (fourth f))))
                frames)))))

(defun animation-current-values (a)
  "The animated values that A gives its target now: ((name . text) ...)."
  (let ((target (anim-target a)))
    (and target (anim-target-style a)
         (let ((style (anim-target-style a))
               (names '()))
           (dolist (kf (anim-frames a))
             (dolist (pair (keyframe-decls-for kf style))
               (pushnew (car pair) names)))
           (mapcar (lambda (prop) (cons (prop-name prop) (computed-value-string style prop)))
                   (nreverse names))))))

;;; ---- listing

(defun anim-order< (x y)
  "The order of getAnimations(): transitions, CSS animations, then the others."
  (flet ((rank (a) (ecase (anim-class a) (:css-transition 0) (:css-animation 1) (:script 2))))
    (let ((rx (rank x)) (ry (rank y)))
      (cond ((/= rx ry) (< rx ry))
            ((and (= rx 1) (eq (anim-target x) (anim-target y)) (eq (anim-pseudo x) (anim-pseudo y)))
             (< (anim-position x) (anim-position y)))
            (t (< (anim-id x) (anim-id y)))))))

(defun element-animations (element &optional subtree)
  "The relevant animations of ELEMENT (and of its descendants with SUBTREE)."
  (let ((result '()))
    (if subtree
        (progn
          (dolist (a (all-element-anims element)) (push a result))
          (clairn.dom:do-descendants (d element)
            (when (clairn.dom:element-p d)
              (dolist (a (all-element-anims d)) (push a result)))))
        (setf result (copy-list (element-anims element))))
    (sort-animations (remove-if-not (lambda (a)
                                      (and (animation-relevant-p a)
                                           ;; (of a pseudo-element that is there)
                                           (or (null (anim-pseudo a)) (pseudo-element-present-p a))))
                                    result)
                     element)))

(defun pseudo-element-present-p (a)
  "True when the pseudo-element that A animates is there."
  (let* ((target (anim-target a))
         (style (and target (clairn.dom:element-style target)
                     (member (anim-pseudo a) '(:before :after :marker))
                     (pseudo-style (anim-engine a) target (anim-pseudo a)))))
    (and style (not (pseudo-element-absent-p target (anim-pseudo a) style)))))

(defun sort-animations (anims root)
  "ANIMS sorted as getAnimations does (CSS animations in tree order of
their targets under ROOT)."
  (let ((order (make-hash-table :test 'eq)) (n 0))
    (when (some (lambda (a) (eq (anim-class a) :css-animation)) anims)
      (setf (gethash root order) 0)
      (clairn.dom:do-descendants (d root)
        (setf (gethash d order) (incf n))))
    (flet ((key (a)
             ;; (an element, then its ::marker, ::before and ::after)
             (+ (* 4 (gethash (anim-target a) order 0))
                (case (anim-pseudo a) (:marker 1) (:before 2) (:after 3) (t 0)))))
      (stable-sort (copy-list anims)
                   (lambda (x y)
                     (if (and (eq (anim-class x) :css-animation) (eq (anim-class y) :css-animation)
                              (not (and (eq (anim-target x) (anim-target y))
                                        (eq (anim-pseudo x) (anim-pseudo y)))))
                         (< (key x) (key y))
                         (anim-order< x y)))))))

(defun document-animations (engine)
  "The relevant animations of the document of ENGINE."
  (let ((document (engine-document engine)))
    (sort-animations (remove-if-not (lambda (a)
                                      (and (animation-relevant-p a)
                                           (let ((target (anim-target a)))
                                             (or (null target)
                                                 (eq (clairn.dom:node-root target) document)))))
                                    (engine-animations engine))
                     document)))

;;; ---- the frames

(defun anim-events (a phase iteration)
  "The events of the CSS animation or transition A whose effect went from
its last phase to PHASE: a list of (type elapsed-seconds)."
  (let* ((last (anim-last-phase a))
         (delay (anim-delay a))
         (ad (anim-active-duration a))
         (start (/ (max (min (- delay) ad) 0d0) 1000d0))
         (end (/ (max (min (- (animation-effect-end a) delay) ad) 0d0) 1000d0))
         (events '()))
    (flet ((ev (type elapsed) (push (list type elapsed) events)))
      (ecase (anim-class a)
        (:css-animation
         (case last
           ((:idle :before)
            (case phase
              (:active (ev "animationstart" start))
              (:after (ev "animationstart" start) (ev "animationend" end))))
           (:active
            (case phase
              (:before (ev "animationend" start))
              (:active
               (when (and iteration (anim-last-iteration a)
                          (/= iteration (anim-last-iteration a)) (not (forever-p iteration)))
                 (ev "animationiteration"
                     (/ (* (- iteration (anim-iteration-start a)) (anim-duration a)) 1000d0))))
              (:after (ev "animationend" end))))
           (:after
            (case phase
              (:active (ev "animationstart" end))
              (:before (ev "animationstart" end) (ev "animationend" start))))))
        (:css-transition
         (case last
           (:idle
            (case phase
              (:before (ev "transitionrun" start))
              (:active (ev "transitionrun" start) (ev "transitionstart" start))
              (:after (ev "transitionrun" start) (ev "transitionstart" start)
               (ev "transitionend" end))))
           (:before
            (case phase
              (:active (ev "transitionstart" start))
              (:after (ev "transitionstart" start) (ev "transitionend" end))))
           (:active
            (case phase
              (:after (ev "transitionend" end))
              (:before (ev "transitionend" start))))
           (:after
            (case phase
              (:active (ev "transitionstart" end))
              (:before (ev "transitionstart" end) (ev "transitionend" start))))))
        (:script nil)))
    (nreverse events)))

(defun anim-next-delay (a now live)
  "ms until A needs another frame, or NIL.  The second value is true when
it is only for the next iteration of an animation that repeats forever and
is not drawn moving (not LIVE): nothing waits for it (its
animationiteration fires when the page runs on anyway)."
  (let ((state (animation-play-state a now)))
    (when (eq (anim-timeline a) :null)
      (return-from anim-next-delay nil))
    (when (anim-pending a)
      (return-from anim-next-delay 1d0))
    ;; (a scroll progress timeline moves when its scroll container is
    ;; scrolled, not with the time: the browser looks at it then)
    (when (anim-timeline a)
      (return-from anim-next-delay nil))
    (when (and (member state '(:running :finished)) (not (zerop (anim-rate a))))
      (let* ((current (animation-current-time a now))
             (rate (anim-rate a))
             (delay (anim-delay a))
             (ad (anim-active-duration a))
             (end (animation-effect-end a))
             (phase (anim-timing a current)))
        (cond
          ((eq state :finished)
           ;; (still to tell the scripts, or the end events)
           (and (or (not (anim-finish-notified a)) (not (eq (anim-last-phase a) phase))) 16d0))
          ((and live (eq phase :active)) 16d0)
          (t
           (let ((boundaries (list (max (min delay end) 0d0) (max (min (+ delay ad) end) 0d0) end)))
             (when (and (plusp (anim-duration a)) (eq phase :active) (not (forever-p ad)))
               (let ((k (ffloor (/ (- current delay) (anim-duration a)))))
                 (push (+ delay (* (1+ k) (anim-duration a))) boundaries)
                 (push (+ delay (* k (anim-duration a))) boundaries)))
             (let ((next nil) (weak nil))
               (flet ((consider (b weak-p)
                        (when (and (if (plusp rate) (> b current) (< b current))
                                   (or (null next) (if (plusp rate) (< b next) (> b next))))
                          (setf next b weak weak-p))))
                 (dolist (b boundaries) (consider b nil))
                 (when (and (plusp (anim-duration a)) (eq phase :active) (forever-p ad))
                   (let ((k (ffloor (/ (- current delay) (anim-duration a)))))
                     (consider (+ delay (* (1+ k) (anim-duration a))) t))))
               (and next (not (forever-p next))
                    (values (max 1d0 (min 1000000d0 (/ (abs (- next current)) (abs rate))))
                            weak))))))))))

(defun scroll-timeline-changes (engine)
  "The targets of the animations of ENGINE on scroll progress timelines
whose styles were computed for another progress than the timelines have
now (after a layout, or a scroll)."
  (let ((targets '()) (now (timeline-time engine)))
    (dolist (a (engine-animations engine) targets)
      (when (and (progress-timeline-p (anim-timeline a)) (anim-target a)
                 (not (equalp (anim-sample-key a now) (anim-last-sample a))))
        (pushnew (anim-target a) targets)))))

(defun element-shown-p (element document)
  "True when ELEMENT is in DOCUMENT (through the hosts of shadow trees) and has a style."
  (let ((node element))
    (loop
      (let ((root (clairn.dom:node-root node)))
        (cond ((eq root document) (return))
              ((and (clairn.dom:document-fragment-p root) (clairn.dom:document-fragment-host root))
               (setf node (clairn.dom:document-fragment-host root)))
              (t (return-from element-shown-p nil)))))
    (let ((style (clairn.dom:element-style element)))
      (and style (not (eq (svref style +display+) :none))))))

(defun update-animations (engine)
  "Advance the animations of ENGINE to the current time.  Returns three
values: the events to fire, a list of (kind target type name elapsed-seconds
anim) where KIND is :css-animation, :css-transition or :script (TYPE then
:finish, :cancel or :remove); the elements whose animated styles changed;
the ms until it should be called again (NIL: when an animation starts);
and, when sooner, the ms until it may be called again for the next
iteration of an animation that repeats forever and is not drawn (nothing
is to wait for that: ANIM-NEXT-DELAY)."
  (let ((now (timeline-time engine))
         (live (engine-animations-live engine))
         (document (engine-document engine))
         (events '()) (changed '()) (next nil) (weak-next nil))
    (flet ((event (a type elapsed)
             (push (list (anim-kind a) (anim-target a) type (anim-name a) elapsed a) events)))
      ;; events of animations cancelled meanwhile
      (let ((pending (remove engine *pending-animation-events* :key #'first :test-not #'eq)))
        (setf *pending-animation-events*
              (remove engine *pending-animation-events* :key #'first))
        (dolist (p (reverse pending))
          (destructuring-bind (e a type elapsed) p
            (declare (ignore e))
            (event a type elapsed))))
      ;; play() and pause() of the scripts take effect
      (let ((*pending-animation-events* '()))
        (dolist (a (engine-animations engine))
          (resolve-pending a now))
        (dolist (p (reverse *pending-animation-events*))
          (event (second p) (third p) (fourth p))))
      (dolist (a (copy-list (engine-animations engine)))
        (let ((target (anim-target a)))
          (cond
            ((and (not (eq (anim-class a) :script))
                  (or (null target) (not (element-shown-p target document)))
                  ;; (one that has just ended, as a transition of display
                  ;; to none does, ends)
                  (not (and target (not (eq (anim-last-phase a) :after))
                            (eq (anim-timing a (animation-current-time a now)) :after)
                            (eq (clairn.dom:node-root target) document))))
             (cancel-anim a :events (and target (eq (clairn.dom:node-root target) document)))
             (when target (push target changed)))
            (t
             (multiple-value-bind (phase active-time iteration)
                 (anim-timing a (animation-current-time a now))
               (declare (ignore active-time))
               (dolist (e (anim-events a phase iteration))
                 (event a (first e) (second e)))
               (setf (anim-last-phase a) phase
                     (anim-last-iteration a) iteration)
               (let ((state (animation-play-state a now)))
                 (cond ((and (eq state :finished) (not (anim-finish-notified a)))
                        (setf (anim-finish-notified a) t)
                        (event a :finish 0d0))
                       ((not (eq state :finished)) (setf (anim-finish-notified a) nil))))
               (let ((key (anim-sample-key a now)))
                 (unless (equalp key (anim-last-sample a))
                   (when target (pushnew target changed))))
               (cond
                 ;; a transition that has ended is gone
                 ((and (eq (anim-class a) :css-transition) (eq phase :after))
                  (unregister-anim a)
                  (forget-anim a)
                  (when target (pushnew target changed)))
                 ;; an animation of a script that has finished without a fill
                 ((and (eq (anim-class a) :script) (anim-finish-notified a)
                       (not (animation-relevant-p a now)))
                  (unregister-anim a))
                 (t
                  (multiple-value-bind (d weak) (anim-next-delay a now live)
                    (cond ((null d))
                          (weak (setf weak-next (if weak-next (min weak-next d) d)))
                          (t (setf next (if next (min next d) d))))))))))))
      ;; animations that others have replaced
      (dolist (a (replaced-animations engine now))
        (setf (anim-replace-state a) :removed)
        (unregister-anim a)
        (pushnew (anim-target a) changed)
        (event a :remove 0d0)))
    (values (nreverse events) changed next
            (and weak-next (or (null next) (< weak-next next)) weak-next))))

(defun anim-properties (a)
  "The indices of the properties that the keyframes of A (or the transition A) set."
  (let ((indices (and (integerp (anim-property a)) (list (anim-property a))))
        (style (and (anim-target a) (anim-target-style a))))
    (dolist (kf (anim-frames a) indices)
      (dolist (pair (keyframe-decls-for kf style))
        (pushnew (prop-index (car pair)) indices)))))

(defun replaceable-p (a now)
  "True when A is an animation of a script that has finished and fills
(others after it can replace it)."
  (and (eq (anim-class a) :script)
       (not (eq (anim-replace-state a) :removed))
       (anim-target a)
       (eq (animation-play-state a now) :finished)
       (nth-value 1 (anim-timing a (animation-current-time a now)))))

(defun replaced-animations (engine now)
  "The animations of ENGINE to remove: replaceable ones whose every property
a later replaceable animation of the same element sets."
  (let ((candidates (remove-if-not (lambda (a) (replaceable-p a now))
                                   (engine-animations engine)))
        (removed '()))
    (when (rest candidates)
      (dolist (a candidates)
        (when (eq (anim-replace-state a) :active)
          (let ((later (remove-if-not (lambda (b) (and (eq (anim-target b) (anim-target a))
                                                       (eq (anim-pseudo b) (anim-pseudo a))
                                                       (> (anim-id b) (anim-id a))))
                                      candidates))
                (properties (anim-properties a)))
            (when (and later properties
                       (every (lambda (i) (some (lambda (b) (member i (anim-properties b))) later))
                              properties))
              (push a removed))))))
    (nreverse removed)))
