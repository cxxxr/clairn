;;;; Animations: CSS animations (@keyframes), CSS transitions and the
;;;; animations of the Web Animations API, with the timing model of Web
;;;; Animations that they share.
;;;;
;;;; An ANIM runs on the document timeline of its style engine (real time,
;;;; in ms from the engine's TIME-ORIGIN).  COMPUTE-ELEMENT-STYLE calls
;;;; ANIMATE-ELEMENT-STYLE for the elements that have animations or
;;;; transitions: it starts and stops the CSS animations and transitions
;;;; that the new style asks for, and puts the animated values over the
;;;; computed style (the style without them is kept under :BASE-STYLE).
;;;;
;;;; Whoever shows the page calls UPDATE-ANIMATIONS on each frame: it gives
;;;; the events to fire, the elements whose styles changed and when to call
;;;; it again.  The engine's ANIMATION-HOOK is called when an animation
;;;; starts, so that the frames start.
;;;;
;;;; Without a window (screenshots, layout comparisons) the engine is not
;;;; ANIMATIONS-LIVE: an animation is shown as it ends (a finite one with
;;;; its fill; one that repeats forever is not applied), whatever the
;;;; time.  The pictures do not depend on when they are taken; the timing,
;;;; the events and the scripts still go by the clock.
;;;;
;;;; Times are double-floats (ms); "forever" is +FOREVER+ (no infinities).

(defpackage :clairn/css/animation
  (:use :cl :clairn/util)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform)
  (:import-from :clairn/css/syntax #:ident-p #:ident-name #:ident-is #:token-percentage-p
                #:parse-component-values #:component-values-from-string #:split-on-comma
                #:split-on-ws #:stylesheet-rules #:stylesheet-url #:stylesheet-referrer
                #:stylesheet-tokens #:rule #:rule-sheet #:rule-parent #:decl-name #:decl-value
                #:decl-important #:decl-text #:style-rule-p #:style-rule-selector-tokens
                #:style-rule-selectors #:style-rule-%declarations #:at-rule-p #:at-rule-name
                #:at-rule-prelude #:at-rule-rules #:at-rule-body #:parse-rule-list
                #:style-rule-declarations #:parse-stylesheet)
  (:import-from :clairn/css/values #:make-pct #:pct-p #:pct-value #:make-calc #:calc-p #:calc-tree
                #:make-color #:color-p #:color-r #:color-g #:color-b #:color-a #:*url-referrer*
                #:+transparent+ #:*base-url* #:*em* #:*rem* #:*vw* #:*vh* #:clamp-byte #:format-px)
  (:import-from :clairn/css/properties #:prop #:prop-name #:prop-index #:*aliases* #:find-prop
                #:+custom-properties+ #:pending #:single #:parse-easing #:+display+ #:+z-index+
                #:+visibility+ #:+opacity+ #:+color+ #:+font-size+ #:+direction+ #:+writing-mode+
                #:+text-shadow+ #:+order+ #:+box-shadow+ #:+transform+ #:+content+
                #:+column-count+ #:+transition-property+ #:+transition-duration+
                #:+transition-delay+ #:+transition-timing-function+ #:+transition-behavior+
                #:+animation-name+ #:+animation-duration+ #:+animation-delay+
                #:+animation-iteration-count+ #:+animation-direction+ #:+animation-fill-mode+
                #:+animation-play-state+ #:+animation-timing-function+ #:+animation-composition+
                #:+animation-timeline+ #:+animation-range-start+ #:+animation-range-end+
                #:+content-visibility+ #:+fill-opacity+ #:+stroke-opacity+ #:+-clairn-generation+
                #:+prop-count+ #:*props* #:shorthand-longhands #:expand-declaration
                #:logical-property-name-p #:logical-longhand-name #:logical-physical-prop)
  (:import-from :clairn/css/vars #:registered-syntax #:registered-text-values #:registered-compute
                #:registered-value-text #:vars #:lookup-var #:make-element-vars)
  (:import-from :clairn/css/cascade #:entry #:index-keyframes #:engine-width #:engine-height
                #:engine-root-font-size #:engine-generation #:engine-animations
                #:engine-animation-ids #:engine-animation-hook #:engine-animations-live
                #:engine-time-origin #:engine-clock #:engine-scroll-progress
                #:engine-keyframes-cache #:*animated-custom-properties* #:*before-change-style*
                #:ensure-index #:*shadow-scope-index* #:registered-properties
                #:cascade-and-compute #:flat-tree-parent)
  (:export #:+forever+ #:forever-p #:dfloat #:apply-easing #:easing-from-string #:make-keyframe
           #:keyframe-offset #:keyframe-easing #:keyframe-logical #:note-logical-pairs
           #:keyframe-decls-for #:keyframes-rule-name #:keyframe-key-percentages
           #:keyframe-rule-percentages #:keyframe-rule-key-text #:set-keyframe-rule-key
           #:keyframes-rule-p #:keyframe-rule-p #:keyframe-rules #:parse-keyframe-rule
           #:interpolate-property #:resolve-current-color #:anim #:anim-p #:anim-id #:anim-kind
           #:anim-engine #:anim-target #:anim-pseudo #:anim-name #:anim-position #:anim-frames
           #:anim-keyframe-easing #:anim-property #:anim-from #:anim-to #:anim-delay
           #:anim-end-delay #:anim-duration #:anim-iterations #:anim-iteration-start
           #:anim-direction #:anim-fill #:anim-easing #:anim-start-time #:anim-hold-time
           #:anim-rate #:anim-pending #:anim-composite #:anim-timeline #:anim-time-offset
           #:anim-replace-state #:anim-cache #:anim-last-phase #:anim-last-iteration
           #:anim-last-sample #:anim-finish-notified #:anim-scripted #:anim-markup
           #:anim-timing-overrides #:anim-class #:timeline-time #:progress-timeline-p
           #:animation-by-id #:new-anim #:anim-active-duration #:animation-effect-end
           #:animation-current-time #:animation-play-state #:anim-timing #:anim-sample-key
           #:all-element-anims #:element-anims #:unregister-anim #:*pending-animation-events*
           #:cancel-anim #:forget-anim #:discrete-index-p* #:custom-transition-text
           #:pseudo-element-absent-p #:animated-element-p #:animate-element-style #:animation-play
           #:animation-pause #:animation-finish #:animation-make-pending #:resolve-pending
           #:animation-persist #:animation-cancel #:animation-reverse #:animation-set-rate
           #:animation-set-current-time #:animation-set-start-time #:animation-set-timeline
           #:animation-computed-timing #:animation-relevant-p))
(in-package :clairn/css/animation)

(defparameter +forever+ 1d100 "An unending time or iteration count.")

(defun forever-p (x) (>= x 1d99))

(defun dfloat (x) (coerce x 'double-float))

;;; ---- easing functions

(defun bezier-easing (x1 y1 x2 y2 x)
  "The cubic Bézier curve (0,0) (X1,Y1) (X2,Y2) (1,1) at X."
  (flet ((curve (a b u)
           (let ((v (- 1d0 u))) (+ (* 3d0 v v u a) (* 3d0 v u u b) (* u u u))))
         (slope (a b u)
           (let ((v (- 1d0 u)))
             (+ (* 3d0 v v a) (* 6d0 v u (- b a)) (* 3d0 u u (- 1d0 b))))))
    (cond
      ((< x 0d0)
       (* x (cond ((> x1 0d0) (/ y1 x1))
                  ((and (zerop y1) (> x2 0d0)) (/ y2 x2))
                  (t 0d0))))
      ((> x 1d0)
       (+ 1d0 (* (- x 1d0) (cond ((< x2 1d0) (/ (- y2 1d0) (- x2 1d0)))
                                 ((and (= y2 1d0) (< x1 1d0)) (/ (- y1 1d0) (- x1 1d0)))
                                 (t 0d0)))))
      (t
       ;; the parameter u whose x is X: Newton's method, then bisection
       (let ((u x) (found nil))
         (loop repeat 8
               do (let ((err (- (curve x1 x2 u) x)))
                    (when (< (abs err) 1d-7) (setf found t) (return))
                    (let ((d (slope x1 x2 u)))
                      (when (< (abs d) 1d-6) (return))
                      (setf u (- u (/ err d))))))
         (unless (and found (<= 0d0 u 1d0))
           (let ((lo 0d0) (hi 1d0))
             (setf u x)
             (loop repeat 60
                   do (let ((v (curve x1 x2 u)))
                        (when (< (abs (- v x)) 1d-7) (return))
                        (if (< v x) (setf lo u) (setf hi u))
                        (setf u (/ (+ lo hi) 2d0))))))
         (curve y1 y2 u))))))

(defun steps-easing (n position x before)
  (let* ((scaled (* x n))
         (step (floor scaled)))
    (when (member position '(:jump-start :jump-both)) (incf step))
    (when (and before (= scaled (ffloor scaled))) (decf step))
    (when (and (>= x 0d0) (< step 0)) (setf step 0))
    (let ((jumps (case position (:jump-both (1+ n)) (:jump-none (1- n)) (t n))))
      (when (and (<= x 1d0) (> step jumps)) (setf step jumps))
      (/ (dfloat step) jumps))))

(defun linear-points-easing (points x)
  "linear(): POINTS are (output . input-or-NIL)."
  (let ((n (length points))
         (outs (map 'vector #'car points))
         (ins (map 'vector #'cdr points)))
    ;; the inputs left out: the first 0, the last 1, the others evenly
    ;; between their neighbours; no input is below one before it
    (unless (svref ins 0) (setf (svref ins 0) 0d0))
    (unless (svref ins (1- n)) (setf (svref ins (1- n)) 1d0))
    (loop for i from 1 below n
          do (when (and (svref ins i) (< (svref ins i) (svref ins (1- i))))
               (setf (svref ins i) (svref ins (1- i)))))
    (let ((i 1))
      (loop while (< i n)
            do (if (svref ins i)
                   (incf i)
                   (let ((j i))
                     (loop while (null (svref ins j)) do (incf j))
                     (let ((a (svref ins (1- i))) (b (svref ins j)) (k (- j (1- i))))
                       (loop for m from i below j
                             do (setf (svref ins m) (+ a (* (- b a) (/ (dfloat (- m (1- i))) k))))))
                     (setf i j)))))
    (let ((seg (cond ((<= x (svref ins 0)) 0)
                     ((>= x (svref ins (1- n))) (- n 2))
                     (t (loop for i from 0 below (1- n)
                              when (<= (svref ins i) x (svref ins (1+ i))) return i
                              finally (return (- n 2)))))))
      (let ((a (svref ins seg)) (b (svref ins (1+ seg)))
            (oa (svref outs seg)) (ob (svref outs (1+ seg))))
        (if (= a b)
            (if (< x a) oa ob)
            (+ oa (* (- ob oa) (/ (- x a) (- b a)))))))))

(defun apply-easing (easing x &optional before)
  "The output of the easing function EASING (see PARSE-EASING) at X.
BEFORE: the before flag of the step functions."
  (let ((x (dfloat x)))
    (cond ((or (null easing) (eq easing :linear)) x)
          ((eq easing :ease) (bezier-easing 0.25d0 0.1d0 0.25d0 1d0 x))
          ((eq easing :ease-in) (bezier-easing 0.42d0 0d0 1d0 1d0 x))
          ((eq easing :ease-out) (bezier-easing 0d0 0d0 0.58d0 1d0 x))
          ((eq easing :ease-in-out) (bezier-easing 0.42d0 0d0 0.58d0 1d0 x))
          ((eq easing :step-start) (steps-easing 1 :jump-start x before))
          ((eq easing :step-end) (steps-easing 1 :jump-end x before))
          ((not (consp easing)) x)
          ((eq (first easing) :cubic-bezier)
           (destructuring-bind (x1 y1 x2 y2) (mapcar #'dfloat (rest easing))
             (bezier-easing x1 y1 x2 y2 x)))
          ((eq (first easing) :steps) (steps-easing (second easing) (third easing) x before))
          ((eq (first easing) :linear-points) (linear-points-easing (rest easing) x))
          (t x))))

(defun easing-from-string (string)
  "The easing function of the CSS text STRING, or NIL when it is not one."
  (let ((values (split-on-ws (component-values-from-string string))))
    (and values (null (rest values)) (parse-easing (first values)))))

;;; ---- @keyframes

(defstruct (keyframe (:constructor make-keyframe (offset easing decls &optional composite)))
  offset                     ; 0 to 1
  easing                     ; the easing to the next keyframe, NIL: the default
  decls                      ; (PROP . specified value) entries
  composite                  ; :replace :add :accumulate, NIL: that of the animation
  (vars '())                 ; custom properties: (name component-values . text)
  (logical '()))             ; (PROP . logical name): DECLS given by a logical name

(defun note-logical-pairs (name pairs logical)
  "LOGICAL (an alist (PROP . logical longhand name)) after the declaration
NAME expanded to the (PROP . value) PAIRS."
  (dolist (pair pairs logical)
    (setf logical (remove (car pair) logical :key #'car))
    (let ((longhand (and (logical-property-name-p name) (logical-longhand-name (car pair)))))
      (when longhand (push (cons (car pair) longhand) logical)))))

(defun keyframe-decls-for (kf style)
  "The (PROP . value) entries of KF for an element of the computed STYLE:
those given by logical names on the sides of its writing-mode and direction."
  (let ((logical (keyframe-logical kf)))
    (if (or (null logical) (null style)
            (and (eq (svref style +writing-mode+) :horizontal-tb)
                 (not (eq (svref style +direction+) :rtl))))
        (keyframe-decls kf)
        (let ((wm (svref style +writing-mode+)) (dir (svref style +direction+)))
          (mapcar (lambda (pair)
                    (let ((name (cdr (assoc (car pair) logical))))
                      (if name
                          (cons (or (logical-physical-prop name wm dir) (car pair)) (cdr pair))
                          pair)))
                  (keyframe-decls kf))))))

(defun keyframes-rule-name (rule)
  (let ((v (first (at-rule-prelude rule))))
    (cond ((ident-p v) (ident-name v))
          ((and (consp v) (eq (car v) :string)) (cdr v))
          (t nil))))

(defun find-keyframes-rule (engine name)
  "The last @keyframes rule called NAME (in the shadow tree being styled,
then in the document), or NIL."
  (flet ((find-in (index)
           (find-if (lambda (rule) (equal (keyframes-rule-name rule) name))
                    (index-keyframes index))))
    (or (and *shadow-scope-index* (find-in *shadow-scope-index*))
        (find-in (ensure-index engine)))))

(defun keyframe-key-percentages (values)
  "The percentages (0 to 100) of the keyframe selector of the component
VALUES (\"from, 50%\"), or NIL when it is invalid."
  (let ((result '()))
    (dolist (part (split-on-comma values) (nreverse result))
      (let ((v (single (split-on-ws part))))
        (cond ((ident-is v "from") (push 0 result))
              ((ident-is v "to") (push 100 result))
              ((and (token-percentage-p v) (<= 0 (cdr v) 100)) (push (cdr v) result))
              (t (return nil)))))))

(defun keyframe-rule-percentages (rule)
  "The percentages of the keyframe RULE (a style rule in @keyframes; they are
kept in its selector slot), or NIL when its selector is invalid."
  (let ((cached (style-rule-selectors rule)))
    (if (eq cached :unparsed)
        (setf (style-rule-selectors rule)
              (let ((range (style-rule-selector-tokens rule)))
                (and (consp range)
                     (keyframe-key-percentages
                      (parse-component-values (stylesheet-tokens (rule-sheet rule))
                                              (car range) (cdr range))))))
        cached)))

(defun keyframe-rule-key-text (rule)
  "keyText: the percentages of the keyframe RULE (\"0%, 100%\")."
  (format nil "~{~A%~^, ~}" (mapcar #'format-px (keyframe-rule-percentages rule))))

(defun set-keyframe-rule-key (rule text)
  "Give the keyframe RULE the selector TEXT; NIL when it is invalid."
  (let ((percentages (keyframe-key-percentages (component-values-from-string text))))
    (and percentages (setf (style-rule-selectors rule) percentages))))

(defun keyframes-rule-p (rule)
  (and (at-rule-p rule)
       (member (at-rule-name rule) '("keyframes" "-webkit-keyframes") :test #'string=)))

(defun keyframe-rule-p (rule)
  "True when RULE is a keyframe (a rule in @keyframes)."
  (and (style-rule-p rule) (rule-parent rule) (keyframes-rule-p (rule-parent rule))))

(defun valid-keyframe-rule-p (rule)
  (and (style-rule-p rule) (keyframe-rule-percentages rule) t))

(defun drop-important-declarations (rule)
  ;; (a keyframe ignores the declarations with !important)
  (setf (style-rule-%declarations rule)
        (remove-if #'decl-important (style-rule-declarations rule))))

(defun keyframe-rules (rule)
  "The keyframe rules of the @keyframes RULE (parsed on first use; those
with an invalid selector are dropped, as Chrome does)."
  (let ((sheet (rule-sheet rule)) (body (at-rule-body rule)))
    (when (and sheet body)
      (setf (at-rule-body rule) nil
            (at-rule-rules rule)
            (let ((rules (remove-if-not
                          #'valid-keyframe-rule-p
                          (parse-rule-list sheet (stylesheet-tokens sheet) (car body) (cdr body)
                                           rule nil))))
              (mapc #'drop-important-declarations rules)
              rules)))
    (at-rule-rules rule)))

(defun parse-keyframe-rule (text parent)
  "The keyframe rule of the CSS TEXT (\"50% { opacity: 0 }\") to be put in the
@keyframes rule PARENT, or NIL when it is not one."
  (let* ((sheet (rule-sheet parent))
         (parsed (parse-stylesheet text :url (and sheet (stylesheet-url sheet))))
         (rules (stylesheet-rules parsed)))
    (when (and rules (null (rest rules)) (valid-keyframe-rule-p (first rules)))
      (setf (rule-parent (first rules)) parent)
      (drop-important-declarations (first rules))
      (first rules))))

(defun parse-keyframes-rule (rule)
  "The keyframes of the @keyframes RULE, sorted by offset; those of the same
offset and easing are merged (the later declarations win)."
  (let ((sheet (rule-sheet rule)) (frames '()))
    (when sheet
      (dolist (r (keyframe-rules rule))
        (when (style-rule-p r)
          (let ((offsets (mapcar (lambda (p) (/ (dfloat p) 100d0))
                                 (keyframe-rule-percentages r)))
                (easing nil) (decls '()) (logical '())
                (vars '()))
            (dolist (d (style-rule-declarations r))
              (cond ((decl-important d))
                    ((string= (decl-name d) "animation-timing-function")
                     (setf easing (parse-easing (single (split-on-ws (decl-value d))))))
                    ((string-prefix-p "--" (decl-name d))
                     (setf vars (cons (list* (decl-name d) (decl-value d) (decl-text d))
                                      (remove (decl-name d) vars :key #'car :test #'string=))))
                    ((string-prefix-p "animation" (decl-name d)))
                    (t (let ((*base-url* (stylesheet-url sheet))
                             (*url-referrer* (stylesheet-referrer sheet)))
                         (let ((pairs (expand-declaration d)))
                           (setf logical (note-logical-pairs (decl-name d) pairs logical))
                           (dolist (pair pairs)
                             (setf decls (cons pair (remove (car pair) decls :key #'car)))))))))
            (dolist (o offsets)
              (let ((kf (make-keyframe o easing (reverse decls))))
                (setf (keyframe-vars kf) (reverse vars)
                      (keyframe-logical kf) logical)
                (push kf frames)))))))
    (let ((merged '()))
      (dolist (f (stable-sort (nreverse frames) #'< :key #'keyframe-offset) (nreverse merged))
        (let ((same (find-if (lambda (m) (and (= (keyframe-offset m) (keyframe-offset f))
                                              (equal (keyframe-easing m) (keyframe-easing f))))
                             merged)))
          (if same
              (progn
                (dolist (pair (keyframe-decls f))
                  (setf (keyframe-decls same)
                        (append (remove (car pair) (keyframe-decls same) :key #'car)
                                (list pair))
                        (keyframe-logical same)
                        (let ((rest (remove (car pair) (keyframe-logical same) :key #'car))
                              (entry (assoc (car pair) (keyframe-logical f))))
                          (if entry (cons entry rest) rest))))
                (dolist (entry (keyframe-vars f))
                  (setf (keyframe-vars same)
                        (append (remove (car entry) (keyframe-vars same)
                                        :key #'car :test #'string=)
                                (list entry)))))
              (let ((kf (make-keyframe (keyframe-offset f) (keyframe-easing f)
                                       (copy-list (keyframe-decls f)))))
                (setf (keyframe-vars kf) (copy-list (keyframe-vars f))
                      (keyframe-logical kf) (copy-list (keyframe-logical f)))
                (push kf merged))))))))

(defun keyframes-of (engine rule)
  (let ((cache (engine-keyframes-cache engine)))
    (multiple-value-bind (frames found) (gethash rule cache)
      (if found
          frames
          (setf (gethash rule cache) (parse-keyframes-rule rule))))))

;;; ---- interpolation of computed values

(defun lerp (a b p) (+ a (* (- b a) p)))

(defun lp-value-p (v) (or (realp v) (pct-p v) (calc-p v)))

(defun scaled-tree (v k)
  (cond ((realp v) (* (dfloat v) k))
        ((pct-p v) (make-pct (* (pct-value v) k)))
        (t (list :* (calc-tree v) k))))

(defun interpolate-lp (a b p)
  (cond ((and (realp a) (realp b))
         (if (and (integerp a) (integerp b) (or (= p 0d0) (= p 1d0)))
             (if (= p 0d0) a b)
             (dfloat (lerp a b p))))
        ((and (pct-p a) (pct-p b)) (make-pct (lerp (pct-value a) (pct-value b) p)))
        (t (make-calc (list :+ (scaled-tree a (- 1d0 p)) (scaled-tree b p))))))

(defun interpolate-color (a b p)
  "Between the colors A and B, with premultiplied alpha."
  (let* ((aa (dfloat (color-a a))) (ba (dfloat (color-a b)))
         (alpha (max 0d0 (min 1d0 (lerp aa ba p)))))
    (if (< alpha 1d-9)
        (make-color 0 0 0 0)
        (flet ((channel (x y)
                 ;; (a half rounds up, as Chrome: 178.5 -> 179)
                 (clamp-byte (floor (+ (/ (lerp (* x aa) (* y ba) p) alpha) 0.5d0)))))
          (make-color (channel (color-r a) (color-r b))
                      (channel (color-g a) (color-g b))
                      (channel (color-b a) (color-b b))
                      (if (> alpha 0.999999d0) 1 alpha))))))

(defun interpolate-values (a b p)
  "A value between the computed values A and B, or :FAIL when they do not
interpolate (keywords that differ, lists of other shapes)."
  (cond ((eql a b) a)
        ((and (lp-value-p a) (lp-value-p b)) (interpolate-lp a b p))
        ((and (color-p a) (color-p b)) (interpolate-color a b p))
        ((and (consp a) (consp b))
         (let ((x (interpolate-values (car a) (car b) p)))
           (if (eq x :fail)
               :fail
               (let ((y (interpolate-values (cdr a) (cdr b) p)))
                 (if (eq y :fail) :fail (cons x y))))))
        ((equalp a b) a)
        (t :fail)))

;;; adding values (composite add and accumulate)

(defun add-lp (a b)
  (cond ((and (realp a) (realp b)) (+ (dfloat a) (dfloat b)))
        ((and (pct-p a) (pct-p b)) (make-pct (+ (pct-value a) (pct-value b))))
        (t (make-calc (list :+ (scaled-tree a 1d0) (scaled-tree b 1d0))))))

(defun add-colors (a b)
  (flet ((channel (x y) (min 255 (+ x y))))
    (let ((alpha (min 1 (+ (color-a a) (color-a b)))))
      (make-color (channel (color-r a) (color-r b)) (channel (color-g a) (color-g b))
                  (channel (color-b a) (color-b b)) alpha))))

(defun add-angles (a b)
  (cons :deg (+ (dfloat (cdr (angle-arg a))) (dfloat (cdr (angle-arg b))))))

(defun accumulate-transforms (a b)
  "The transform lists A and B accumulated function by function (when they
have the same functions), else B after A."
  (let ((na (normalize-transform a)) (nb (normalize-transform b)))
    (if (and (= (length na) (length nb))
             (every (lambda (x y) (and (eq (first x) (first y))
                                       (= (length x) (length y))
                                       (not (eq (first x) :matrix))))
                    na nb))
        (mapcar (lambda (x y)
                  (cons (first x)
                        (mapcar (lambda (u v)
                                  (cond ((member (first x) '(:scale :scalex :scaley :scalez :scale3d))
                                         (if (and (realp u) (realp v))
                                             (- (+ (dfloat u) (dfloat v)) 1d0)
                                             v))
                                        ((or (consp u) (consp v)) (add-angles u v))
                                        ((and (lp-value-p u) (lp-value-p v)) (add-lp u v))
                                        (t v)))
                                (rest x) (rest y))))
                na nb)
        (append a b))))

(defun composite-value (index under value accumulate)
  "VALUE (of a keyframe) added to the underlying value UNDER of the property
INDEX: composite add, or accumulate when ACCUMULATE."
  (cond
    ((discrete-index-p* index) value)
    ((discrete-index-p index) value)
    ((= index +transform+)
     (cond ((not (consp under)) value)
           ((not (consp value)) under)
           (accumulate (accumulate-transforms under value))
           (t (append under value))))
    ((or (= index +box-shadow+) (= index +text-shadow+))
     (cond ((not (consp under)) value)
           ((not (consp value)) under)
           (t (append under value))))
    ((and (lp-value-p under) (lp-value-p value)) (add-lp under value))
    ((and (color-p under) (color-p value)) (add-colors under value))
    (t value)))

;;; transforms

(defun angle-arg (v)
  (if (realp v) (cons :deg (dfloat v)) v))

(defun normalize-transform (list)
  "LIST with the arguments of each function in one form: two for translate
and scale, angles as (:deg . n)."
  (if (consp list)
      (mapcar (lambda (fn)
                (let ((name (first fn)) (args (rest fn)))
                  (case name
                    (:translate (list :translate (or (first args) 0d0) (or (second args) 0d0)))
                    (:scale (list :scale (or (first args) 1) (or (second args) (first args) 1)))
                    ((:rotate :rotatez :skewx :skewy) (list name (angle-arg (or (first args) 0d0))))
                    (:skew (list :skew (angle-arg (or (first args) 0d0))
                                 (angle-arg (or (second args) 0d0))))
                    (t fn))))
              list)
      list))

(defun transform-identity (fn)
  (let ((name (first fn)))
    (case name
      ((:translate :translatex :translatey :translatez :translate3d)
       (cons name (mapcar (constantly 0d0) (rest fn))))
      ((:scale :scalex :scaley :scalez :scale3d) (cons name (mapcar (constantly 1) (rest fn))))
      ((:rotate :rotatez :rotatex :rotatey :skewx :skewy :skew)
       (cons name (mapcar (constantly (cons :deg 0d0)) (rest fn))))
      (:matrix (list :matrix 1 0 0 1 0 0))
      (t nil))))

(defun transform-list-matrix (list)
  "The matrix a b c d e f of the transform LIST (functions of the plane), as
a list; NIL when it has percentages or functions that are not known."
  (let ((a 1d0) (b 0d0) (c 0d0) (d 1d0) (e 0d0) (f 0d0))
    (labels ((len (v) (if (realp v) (dfloat v) (return-from transform-list-matrix nil)))
             (num (v) (cond ((realp v) (dfloat v))
                            ((pct-p v) (* 0.01d0 (pct-value v)))
                            (t (return-from transform-list-matrix nil))))
             (angle (v) (cond ((and (consp v) (eq (car v) :deg)) (* (dfloat (cdr v)) (/ pi 180d0)))
                              ((realp v) (* (dfloat v) (/ pi 180d0)))
                              (t (return-from transform-list-matrix nil))))
             (mul (a2 b2 c2 d2 e2 f2)
               (psetf a (+ (* a a2) (* c b2))
                      b (+ (* b a2) (* d b2))
                      c (+ (* a c2) (* c d2))
                      d (+ (* b c2) (* d d2))
                      e (+ (* a e2) (* c f2) e)
                      f (+ (* b e2) (* d f2) f))))
      (dolist (fn (if (consp list) list '()))
        (let ((args (rest fn)))
          (case (first fn)
            ((:translate :translate3d)
             (mul 1d0 0d0 0d0 1d0 (len (or (first args) 0d0)) (len (or (second args) 0d0))))
            (:translatex (mul 1d0 0d0 0d0 1d0 (len (first args)) 0d0))
            (:translatey (mul 1d0 0d0 0d0 1d0 0d0 (len (first args))))
            ((:translatez :rotatex :rotatey :scalez :perspective))
            ((:scale :scale3d)
             (let ((sx (num (first args))))
               (mul sx 0d0 0d0 (if (second args) (num (second args)) sx) 0d0 0d0)))
            (:scalex (mul (num (first args)) 0d0 0d0 1d0 0d0 0d0))
            (:scaley (mul 1d0 0d0 0d0 (num (first args)) 0d0 0d0))
            ((:rotate :rotatez)
             (let ((r (angle (first args))))
               (mul (cos r) (sin r) (- (sin r)) (cos r) 0d0 0d0)))
            (:skewx (mul 1d0 0d0 (tan (angle (first args))) 1d0 0d0 0d0))
            (:skewy (mul 1d0 (tan (angle (first args))) 0d0 1d0 0d0 0d0))
            (:skew (mul 1d0 (if (second args) (tan (angle (second args))) 0d0)
                        (tan (angle (first args))) 1d0 0d0 0d0))
            (:matrix
             (if (and (= (length args) 6) (every #'realp args))
                 (apply #'mul (mapcar #'dfloat args))
                 (return-from transform-list-matrix nil)))
            (t (return-from transform-list-matrix nil))))))
    (list a b c d e f)))

(defun decompose-matrix (m)
  "The 2D matrix M decomposed as CSS Transforms does: (tx ty sx sy angle m11 m12 m21 m22)."
  (destructuring-bind (a b c d e f) m
    (let ((r0x a) (r0y b) (r1x c) (r1y d)
           (sx (sqrt (+ (* a a) (* b b))))
           (sy (sqrt (+ (* c c) (* d d)))))
      (when (minusp (- (* a d) (* b c)))
        (if (< a d) (setf sx (- sx)) (setf sy (- sy))))
      (unless (zerop sx) (setf r0x (/ r0x sx) r0y (/ r0y sx)))
      (unless (zerop sy) (setf r1x (/ r1x sy) r1y (/ r1y sy)))
      (let ((angle (atan r0y r0x)))
        (unless (zerop angle)
          (let ((sn (- r0y)) (cs r0x) (m11 r0x) (m12 r0y) (m21 r1x) (m22 r1y))
            (setf r0x (+ (* cs m11) (* sn m21))
                  r0y (+ (* cs m12) (* sn m22))
                  r1x (- (* cs m21) (* sn m11))
                  r1y (- (* cs m22) (* sn m12)))))
        (list e f sx sy (* angle (/ 180d0 pi)) r0x r0y r1x r1y)))))

(defun recompose-matrix (parts)
  (destructuring-bind (tx ty sx sy angle m11 m12 m21 m22) parts
    (let* ((r (* angle (/ pi 180d0)))
           (cs (cos r)) (sn (sin r))
           ;; translate, then rotate, then the rest, then scale
           (a (+ (* cs m11) (* (- sn) m12)))
           (b (+ (* sn m11) (* cs m12)))
           (c (+ (* cs m21) (* (- sn) m22)))
           (d (+ (* sn m21) (* cs m22))))
      (list (* a sx) (* b sx) (* c sy) (* d sy) tx ty))))

(defun interpolate-matrices (ma mb p)
  (let ((da (decompose-matrix ma)) (db (decompose-matrix mb)))
    ;; a flip on both axes is a rotation by 180 degrees
    (when (or (and (minusp (third da)) (minusp (fourth db)))
              (and (minusp (fourth da)) (minusp (third db))))
      (setf (third da) (- (third da)) (fourth da) (- (fourth da))
            (fifth da) (if (minusp (fifth da)) (+ (fifth da) 180d0) (- (fifth da) 180d0))))
    ;; the shorter way round
    (when (zerop (fifth da)) (setf (fifth da) 360d0))
    (when (zerop (fifth db)) (setf (fifth db) 360d0))
    (when (> (abs (- (fifth da) (fifth db))) 180d0)
      (if (> (fifth da) (fifth db))
          (decf (fifth da) 360d0)
          (decf (fifth db) 360d0)))
    (recompose-matrix (mapcar (lambda (x y) (lerp x y p)) da db))))

(defun interpolate-transform (a b p)
  (let ((a (normalize-transform a)) (b (normalize-transform b)))
    (when (and (eq a :none) (consp b)) (setf a (mapcar #'transform-identity b)))
    (when (and (eq b :none) (consp a)) (setf b (mapcar #'transform-identity a)))
    (cond ((equalp a b) a)
          ((not (and (consp a) (consp b) (notany #'null a) (notany #'null b))) :fail)
          ((and (= (length a) (length b))
                (every (lambda (x y) (eq (first x) (first y))) a b)
                (let ((v (interpolate-values a b p)))
                  (and (not (eq v :fail)) v))))
          (t (let ((ma (transform-list-matrix a)) (mb (transform-list-matrix b)))
               (if (and ma mb)
                   (list (cons :matrix (interpolate-matrices ma mb p)))
                   :fail))))))

(defun interpolate-shadows (a b p)
  (flet ((none-like (list)
           (mapcar (lambda (s) (list (first s) 0d0 0d0 0d0 0d0 +transparent+)) list)))
    (when (and (eq a :none) (consp b)) (setf a (none-like b)))
    (when (and (eq b :none) (consp a)) (setf b (none-like a)))
    (if (and (consp a) (consp b) (= (length a) (length b))
             (every (lambda (x y) (eq (first x) (first y))) a b))
        (interpolate-values a b p)
        :fail)))

(defparameter *discrete-properties*
  '("font-family" "content" "quotes" "counter-reset" "counter-increment" "counter-set"
    "grid-row-start" "grid-row-end" "grid-column-start" "grid-column-end"
    "grid-template-areas" "-webkit-line-clamp" "list-style-type" "cursor" "will-change"
    "container-name" "transition-property" "transition-duration" "transition-delay"
    "transition-timing-function" "animation-name" "animation-duration" "animation-delay"
    "animation-iteration-count" "animation-direction" "animation-fill-mode"
    "animation-play-state" "animation-timing-function" "transition-behavior"
    "animation-composition" "-clairn-quirky-margins"
    "-clairn-author-decorated" "-clairn-generation" "-clairn-inline-positioned")
  "Properties whose values are not interpolated, even when they are numbers.")

(defvar *discrete-indices* nil)

(defun discrete-index-p (index)
  (unless *discrete-indices*
    (setf *discrete-indices* (make-array +prop-count+ :initial-element nil))
    (dolist (name *discrete-properties*)
      (let ((prop (find-prop name)))
        (when prop (setf (svref *discrete-indices* (prop-index prop)) t)))))
  (or (< index 2) (svref *discrete-indices* index)))

(defparameter *non-negative-properties*
  '("width" "height" "min-width" "min-height" "max-width" "max-height" "padding-top"
    "padding-right" "padding-bottom" "padding-left" "border-top-width" "border-right-width"
    "border-bottom-width" "border-left-width" "outline-width" "font-size" "line-height"
    "flex-grow" "flex-shrink" "column-width" "row-gap" "column-gap"))

(defun clamp-animated (index value)
  (cond ((and (realp value) (or (= index +opacity+) (= index +fill-opacity+)
                                (= index +stroke-opacity+)))
         (max 0 (min 1 value)))
        ((and (realp value) (or (= index +z-index+) (= index +order+) (= index +column-count+)))
         (round value))
        ((and (realp value) (minusp value)
              (member (prop-name (svref *props* index)) *non-negative-properties*
                      :test #'string=))
         0d0)
        (t value)))

(defun interpolate-property (index a b p)
  "The value of the property INDEX at P between the computed values A and
B; second value true when they interpolate (else the value is A or B, the
nearer one)."
  (let ((p (dfloat p)))
    (flet ((discrete () (values (if (< p 0.5d0) a b) nil)))
      (cond
        ;; (display and content-visibility: from or to none, the other
        ;; value the whole time; they transition with allow-discrete)
        ((and (or (= index +display+) (= index +content-visibility+))
              (not (eq a b))
              (or (member a '(:none :hidden)) (member b '(:none :hidden))))
         (values (cond ((<= p 0d0) a) ((>= p 1d0) b)
                       ((member a '(:none :hidden)) b)
                       (t a))
                 nil))
        ((= index +visibility+)
         (if (and (or (eq a :visible) (eq b :visible)) (not (eq a b)))
             (values (cond ((<= p 0d0) a) ((>= p 1d0) b) (t :visible)) t)
             (discrete)))
        ((discrete-index-p index) (discrete))
        (t
         (let ((v (cond ((or (= index +transform+)) (interpolate-transform a b p))
                        ((or (= index +box-shadow+) (= index +text-shadow+))
                         (interpolate-shadows a b p))
                        (t (interpolate-values a b p)))))
           (if (eq v :fail)
               (discrete)
               (values (clamp-animated index v) t))))))))

(defun resolve-current-color (index value style)
  (if (and (eq value :currentcolor) (/= index +color+)) (svref style +color+) value))

;;; ---- animations and their timing

(defvar *animation-counter* 0)

(defstruct (anim (:constructor %make-anim))
  (id 0 :type fixnum)
  (kind :script)             ; :css-animation :css-transition :script
  engine
  target                     ; the element, or NIL
  (pseudo nil)               ; :before, :after or :marker: of that pseudo-element of the target
  (name "")                  ; animation-name, the transitioned property, or the id
  (position 0)               ; CSS animations: the index in animation-name
  (rule nil)                 ; CSS animations: the @keyframes rule
  (rule-frames nil)          ; CSS animations: the keyframes the rule gave
  (frames '())               ; KEYFRAMEs
  (keyframe-easing nil)      ; the easing of the keyframes that give none
  ;; transitions
  (property nil) (from nil) (to nil) (reversing-start nil) (shortening 1d0)
  ;; timing
  (delay 0d0) (end-delay 0d0) (duration 0d0) (iterations 1d0) (iteration-start 0d0)
  (direction :normal) (fill :none) (easing :linear)
  ;; play state
  (start-time nil) (hold-time nil) (rate 1d0) (paused nil)
  (pending nil)              ; :play or :pause until the next frame (play() and pause())
  (composite :replace)       ; :replace :add :accumulate
  ;; NIL: the document timeline (or another DocumentTimeline: TIME-OFFSET);
  ;; :none (animation-timeline: none); :null (no timeline: new Animation(e,
  ;; null), whose time stands at its hold time); (:scroll SCROLLER AXIS),
  ;; a scroll progress timeline (animation-timeline: scroll()), whose time
  ;; goes from 0 to 100 (%) as its scroll container is scrolled; (:view AXIS
  ;; INSET), a view progress timeline (view()), as the element goes through
  ;; the view of its scroll container; a name (a string), a named scroll or
  ;; view timeline (scroll-timeline-name, view-timeline-name)
  (timeline nil)
  ;; the originTime of its DocumentTimeline (ms after that of the document's):
  ;; START-TIME is in the time of the document's timeline, and the scripts
  ;; see it less this
  (time-offset 0d0)
  (range nil)                ; (START . END): its animation-range on the timeline
  ;; the time on a named timeline that is not found (as Chrome, the
  ;; animation has no timeline and its time stays at 0: the end of an
  ;; animation of duration 0)
  (unresolved-time 0d0)
  (replace-state :active)    ; :active :removed :persisted
  ;; bookkeeping
  (cache nil)                ; (base-style . keyframe values)
  (last-phase :idle) (last-iteration nil) (last-sample nil) (finish-notified nil)
  (registered nil)
  ;; true once the scripts have its Animation object (getAnimations()): its
  ;; id stays known after it ends or is cancelled, as the object does
  (scripted nil)
  ;; CSS animations and transitions: NIL once the style no longer has them
  ;; (animation-name or transition-property changed) while the scripts
  ;; hold them: they are then as animations of the scripts (ANIM-CLASS)
  (markup t)
  ;; the timing keys the scripts set (updateTiming()) that the style no
  ;; longer sets
  (timing-overrides '()))

(defun anim-class (a)
  "The kind of A for its order, replacement and events: that of a CSS
animation or transition no longer tied to the style is :script."
  (if (anim-markup a) (anim-kind a) :script))

(defun markup-anim-p (a kind)
  "True when A is a CSS animation or transition (KIND) of the style."
  (and (eq (anim-kind a) kind) (anim-markup a)))

(defun timeline-time (engine)
  "The current time of ENGINE's document timeline (ms)."
  (if (engine-clock engine)
      (dfloat (funcall (engine-clock engine)))
      (dfloat (- (clairn/platform:current-time-ms) (engine-time-origin engine)))))

(defun progress-timeline-p (timeline)
  "True for a scroll or view progress timeline (ANIM-TIMELINE)."
  (or (consp timeline) (stringp timeline)))

(defun anim-timeline-time (a)
  "The current time of the scroll or view progress timeline of A, 0 at the
start of its animation range and 100 at its end, or NIL when the timeline
is inactive (no scroll container, or one that does not overflow) or A has
none.  The engine's SCROLL-PROGRESS function, given by the browser, says
how far the timeline is."
  (let ((timeline (anim-timeline a))
        (fn (engine-scroll-progress (anim-engine a))))
    (and (progress-timeline-p timeline) fn (anim-target a)
         (let ((p (funcall fn (anim-target a) timeline (anim-range a))))
           (cond ((eq p :unresolved) (anim-unresolved-time a))
                 (p (* 100d0 (dfloat p)))
                 (t nil))))))

(defun animation-by-id (engine id)
  (gethash id (engine-animation-ids engine)))

(defun new-anim (engine kind target &rest initargs)
  (let ((a (apply #'%make-anim :id (incf *animation-counter*) :kind kind :engine engine
                  :target target initargs)))
    (setf (gethash (anim-id a) (engine-animation-ids engine)) a)
    a))

(defun anim-active-duration (a)
  (let ((iterations (anim-iterations a)) (duration (anim-duration a)))
    (cond ((zerop duration) 0d0)
          ((forever-p iterations) +forever+)
          ((forever-p duration) +forever+)
          (t (* duration iterations)))))

(defun animation-effect-end (a)
  "The end time of the effect of A: delay, active duration and end delay."
  (let ((ad (anim-active-duration a)))
    (if (forever-p ad) +forever+ (max 0d0 (+ (anim-delay a) ad (anim-end-delay a))))))

(defun animation-current-time (a &optional (now (timeline-time (anim-engine a))))
  "The current time of A (ms), or NIL when it is idle.  (With a scroll
progress timeline, its progress in %.)"
  (cond ((eq (anim-timeline a) :null) (anim-hold-time a))
        ((anim-timeline a)
         (and (or (anim-start-time a) (anim-hold-time a)) (anim-timeline-time a)))
        ((anim-hold-time a))
        ((anim-start-time a)
         (let ((raw (* (- now (anim-start-time a)) (anim-rate a)))
               (end (animation-effect-end a)))
           (cond ((and (plusp (anim-rate a)) (> raw end)) end)
                 ((and (minusp (anim-rate a)) (< raw 0d0)) 0d0)
                 (t raw))))
        (t nil)))

(defun anim-finished-p (a &optional now)
  (let ((c (animation-current-time a (or now (timeline-time (anim-engine a))))))
    (and c (not (anim-paused a))
         (or (and (plusp (anim-rate a)) (>= c (animation-effect-end a)))
             (and (minusp (anim-rate a)) (<= c 0d0))))))

(defun animation-play-state (a &optional now)
  "One of :idle :paused :running :finished."
  (cond ((and (null (anim-start-time a)) (null (anim-hold-time a))) :idle)
        ((anim-paused a) :paused)
        ((anim-finished-p a now) :finished)
        (t :running)))

(defun anim-timing (a local)
  "The state of the effect of A at the local time LOCAL (or NIL): phase
(:idle :before :active :after), active time, current iteration and
transformed progress (NIL when the effect does not apply)."
  (if (null local)
      (values :idle nil nil nil)
      (let* ((delay (anim-delay a))
             (ad (anim-active-duration a))
             (end (animation-effect-end a))
             (before-active (max (min delay end) 0d0))
             (active-after (max (min (+ delay ad) end) 0d0))
             (backwards (minusp (anim-rate a)))
             (phase (cond ((or (< local before-active) (and backwards (= local before-active)))
                           :before)
                          ;; (a scroll progress timeline at its end is still active)
                          ((or (> local active-after)
                               (and (not backwards) (= local active-after)
                                    (not (progress-timeline-p (anim-timeline a)))))
                           :after)
                          (t :active)))
             (fill (anim-fill a))
             (active-time (ecase phase
                            (:before (and (member fill '(:backwards :both)) (max (- local delay) 0d0)))
                            (:active (- local delay))
                            (:after (and (member fill '(:forwards :both))
                                         (max (min (- local delay) ad) 0d0))))))
        (if (null active-time)
            (values phase nil nil nil)
            (let* ((duration (anim-duration a))
                   (start (anim-iteration-start a))
                   (iterations (anim-iterations a))
                   (overall (cond ((zerop duration)
                                   (if (eq phase :before) start (+ start iterations)))
                                  (t (+ (/ active-time duration) start))))
                   (simple (if (forever-p overall)
                               (- start (ffloor start))
                               (- overall (ffloor overall)))))
              (when (and (zerop simple) (member phase '(:active :after))
                         (= active-time ad) (plusp iterations))
                (setf simple 1d0))
              (let* ((iteration (cond ((and (eq phase :after) (forever-p iterations)) +forever+)
                                      ((forever-p overall) +forever+)
                                      ((= simple 1d0) (- (ffloor overall) 1d0))
                                      (t (ffloor overall))))
                     (odd (and (not (forever-p iteration)) (oddp (floor iteration))))
                     (forward (ecase (anim-direction a)
                                (:normal t)
                                (:reverse nil)
                                (:alternate (not odd))
                                (:alternate-reverse odd)))
                     (directed (if forward simple (- 1d0 simple)))
                     (before-flag (or (and forward (eq phase :before))
                                      (and (not forward) (eq phase :after)))))
                (values phase active-time iteration
                        (apply-easing (anim-easing a) directed before-flag))))))))

(defun anim-sample-time (a now)
  "The local time at which A is shown: its current time when the engine is
live, else the end (:SKIP for an animation that repeats forever)."
  (let ((current (animation-current-time a now)))
    (cond ((or (null current) (anim-timeline a)
               (engine-animations-live (anim-engine a)) (anim-paused a)
               (null (anim-start-time a)) (zerop (anim-rate a)))
           current)
          ((forever-p (anim-active-duration a)) :skip)
          ((plusp (anim-rate a)) (animation-effect-end a))
          (t 0d0))))

(defun anim-sample-key (a now)
  (let ((time (anim-sample-time a now)))
    (if (eq time :skip)
        :skip
        (multiple-value-bind (phase active-time iteration progress) (anim-timing a time)
          (declare (ignore phase active-time))
          (list iteration progress)))))

;;; ---- the animations of elements

(defun all-element-anims (element)
  "The animations of ELEMENT and of its pseudo-elements."
  (getf (clairn/dom:node-plist element) :animations))

(defun element-anims (element &optional pseudo)
  "The animations of ELEMENT (with PSEUDO, of that pseudo-element of it)."
  (let ((all (all-element-anims element)))
    (if (every (lambda (a) (eq (anim-pseudo a) pseudo)) all)
        all
        (remove pseudo all :key #'anim-pseudo :test-not #'eq))))

(defun register-anim (a)
  (unless (anim-registered a)
    (setf (anim-registered a) t)
    (let ((engine (anim-engine a)))
      (setf (engine-animations engine) (append (engine-animations engine) (list a))))
    (let ((target (anim-target a)))
      (when target
        (setf (getf (clairn/dom:node-plist target) :animations)
              (append (all-element-anims target) (list a))))))
  (let ((hook (engine-animation-hook (anim-engine a))))
    (when hook (funcall hook))))

(defun unregister-anim (a)
  (when (anim-registered a)
    (setf (anim-registered a) nil)
    (let ((engine (anim-engine a)))
      (setf (engine-animations engine) (remove a (engine-animations engine))))
    (let ((target (anim-target a)))
      (when target
        (let ((rest (remove a (all-element-anims target))))
          (if rest
              (setf (getf (clairn/dom:node-plist target) :animations) rest)
              (remf (clairn/dom:node-plist target) :animations)))))))

(defvar *pending-animation-events* '()
  "Events of animations cancelled while styles were computed: (engine anim type elapsed).")

(defun queue-anim-event (a type elapsed)
  (push (list (anim-engine a) a type elapsed) *pending-animation-events*)
  (let ((hook (engine-animation-hook (anim-engine a))))
    (when hook (funcall hook))))

(defun drop-queued-anim-event (a type)
  (setf *pending-animation-events*
        (remove-if (lambda (p) (and (eq (second p) a) (eq (third p) type)))
                   *pending-animation-events*)))

(defun cancel-anim (a &key (events t))
  "Make A idle; a CSS animation or transition is dropped."
  (let ((was (animation-play-state a)))
    (unless (eq was :idle)
      ;; (an animation that has ended, as its animationend told, is not
      ;; cancelled: no animationcancel)
      (when (and events (not (eq (anim-last-phase a) :idle)))
        (case (anim-class a)
          (:css-animation
           (unless (eq (anim-last-phase a) :after)
             (queue-anim-event a "animationcancel"
                               (/ (or (nth-value 1 (anim-timing a (animation-current-time a))) 0d0)
                                  1000d0))))
          (:css-transition
           (queue-anim-event a "transitioncancel"
                             (/ (or (nth-value 1 (anim-timing a (animation-current-time a))) 0d0)
                                1000d0)))))
      (queue-anim-event a :cancel 0d0))
    (setf (anim-start-time a) nil (anim-hold-time a) nil (anim-paused a) nil (anim-pending a) nil
          (anim-last-phase a) :idle (anim-last-iteration a) nil (anim-finish-notified a) nil)
    (unregister-anim a)
    (unless (eq (anim-kind a) :script)
      (forget-anim a))))

(defun forget-anim (a)
  "Drop the id of the CSS animation or transition A that has gone, unless
the scripts hold its Animation object."
  (unless (anim-scripted a)
    (remhash (anim-id a) (engine-animation-ids (anim-engine a)))))

;;; ---- values of keyframe animations

(defun keyframe-values (a engine element parent-style entries base)
  "For each keyframe of A: (offset easing ((index . computed value) ...)),
the values computed for ELEMENT (cached while its style is the same)."
  (let ((cache (anim-cache a)))
    (if (and cache (equalp (car cache) base))
        (cdr cache)
        (let ((values
                (mapcar (lambda (kf)
                          (let* ((decls (keyframe-decls-for kf base))
                                 (style (cascade-and-compute engine element parent-style entries
                                                             (and (anim-pseudo a) t)
                                                             decls)))
                            (list (keyframe-offset kf) (keyframe-easing kf)
                                  (let ((seen '()))
                                    (dolist (pair decls (nreverse seen))
                                      (let ((i (prop-index (car pair))))
                                        (unless (or (assoc i seen) (discrete-index-p* i))
                                          (push (cons i (resolve-current-color
                                                         i (svref style i) style))
                                                seen)))))
                                  (or (keyframe-composite kf) (anim-composite a)))))
                        (anim-frames a))))
          (setf (anim-cache a) (cons base values))
          values))))

(defun discrete-index-p* (index)
  "Properties that animations never change."
  (or (< index 2)
      (let ((name (prop-name (svref *props* index))))
        (or (string-prefix-p "animation" name) (string-prefix-p "transition" name)
            (string-prefix-p "-clairn-" name) (string= name "display")))))

(defun sample-property (index frames p base-value default-easing)
  "The value of the property INDEX at the progress P: FRAMES are (offset
easing value) sorted by offset."
  (when (or (null frames) (> (first (first frames)) 0d0))
    (push (list 0d0 nil base-value) frames))
  (when (< (first (lastcar frames)) 1d0)
    (setf frames (append frames (list (list 1d0 nil base-value)))))
  (let ((n (length frames)))
    (cond
      ((and (<= p 0d0) (< p 1d0) (= (first (first frames)) 0d0) (< p 0d0)
            (= (first (second frames)) 0d0))
       (third (first frames)))
      ((and (>= p 1d0) (= (first (lastcar frames)) 1d0) (> p 1d0)
            (= (first (nth (- n 2) frames)) 1d0))
       (third (lastcar frames)))
      ;; (at the end, more than one keyframe at 1: the last; else the last
      ;; interval at its end, as a transform from none ends as the identity
      ;; functions, as in Chrome)
      ((and (= p 1d0) (> (count 1d0 frames :key #'first) 1))
       (third (find 1d0 frames :key #'first :from-end t)))
      (t
       (let* ((i (cond ((< p 0d0) 0)
                       ((>= p 1d0) (- n 2))
                       (t (or (position-if (lambda (f) (<= (first f) p)) frames :from-end t) 0))))
              (i (min i (- n 2)))
              (from (nth i frames)) (to (nth (1+ i) frames))
              (span (- (first to) (first from)))
              (local (if (zerop span) 0d0 (/ (- p (first from)) span)))
              (eased (apply-easing (or (second from) default-easing) local)))
         (values (interpolate-property index (third from) (third to) eased)))))))

(defun apply-keyframe-anim (a style engine element parent-style entries base progress)
  (let ((values (keyframe-values a engine element parent-style entries base))
        (indices '()))
    (dolist (frame values)
      (dolist (pair (third frame)) (pushnew (car pair) indices)))
    (dolist (i indices)
      (let* ((under (resolve-current-color i (svref style i) style))
             (frames (loop for (offset easing pairs composite) in values
                           for pair = (assoc i pairs)
                           when pair
                             collect (list offset easing
                                           (if (member composite '(:add :accumulate))
                                               (composite-value i under (cdr pair)
                                                                (eq composite :accumulate))
                                               (cdr pair))))))
        (setf (svref style i)
              (sample-property i frames progress under (anim-keyframe-easing a)))))
    (apply-keyframe-vars a style progress engine)))

(defun interpolate-registered-item (type a b p)
  "Between the values A and B of the TYPE of a syntax, or :FAIL."
  (case type
    ((:length :number :percentage :angle :time :resolution) (lerp a b p))
    (:integer (floor (+ (lerp a b p) 0.5d0)))
    (:length-percentage (cons (lerp (car a) (car b) p) (lerp (cdr a) (cdr b) p)))
    (:color (interpolate-color a b p))
    ((:transform-function :transform-list) (interpolate-transform a b p))
    (t :fail)))

(defun interpolate-registered (syntax a b p)
  "Between the computed values A and B (REGISTERED-COMPUTE) of a registered
custom property of SYNTAX, or :FAIL when they do not interpolate (other
components of the syntax, lists of other lengths, or a type without it)."
  (if (/= (car a) (car b))
      :fail
      (destructuring-bind (type multiplier . ident) (nth (car a) syntax)
        (declare (ignore ident))
        (if (and multiplier (not (eq type :transform-list)))
            (if (/= (length (cdr a)) (length (cdr b)))
                :fail
                (let ((items (mapcar (lambda (x y) (interpolate-registered-item type x y p))
                                     (cdr a) (cdr b))))
                  (if (member :fail items) :fail (cons (car a) items))))
            (let ((v (interpolate-registered-item type (cdr a) (cdr b) p)))
              (if (eq v :fail) :fail (cons (car a) v)))))))

(defun apply-keyframe-vars (a style progress &optional engine)
  "Sets the custom properties of the keyframes of A at PROGRESS on STYLE.
One registered (@property) with a type that interpolates (a length, a
color ...) is interpolated (ENGINE has the registrations); the others
change at the middle of each interval (discretely).  An end without the
property takes the underlying value."
  (let ((names '()))
    (dolist (kf (anim-frames a))
      (dolist (entry (keyframe-vars kf))
        (pushnew (car entry) names :test #'string=)))
    (when names
      (let ((chosen '())
            (registry (and engine (registered-properties engine)))
            (vars (svref style +custom-properties+))
            (*em* (let ((size (svref style +font-size+))) (if (realp size) size 16d0)))
            (*rem* (if engine (engine-root-font-size engine) 16d0))
            (*vw* (if engine (engine-width engine) 0d0))
            (*vh* (if engine (engine-height engine) 0d0)))
        (dolist (name (nreverse names))
          ;; frames: (offset easing . entry), the entry NIL at an end without it
          (let* ((frames (loop for kf in (anim-frames a)
                               for entry = (assoc name (keyframe-vars kf) :test #'string=)
                               when entry collect (list* (keyframe-offset kf) (keyframe-easing kf)
                                                         entry)))
                 (frames (append (and (> (car (first frames)) 0d0) (list (list 0d0 nil)))
                                 frames
                                 (and (< (car (lastcar frames)) 1d0) (list (list 1d0 nil)))))
                 (from (or (find-if (lambda (f) (<= (car f) progress)) frames :from-end t)
                           (first frames)))
                 (to (or (find-if (lambda (f) (> (car f) progress)) frames)
                         (lastcar frames)))
                 (span (- (car to) (car from)))
                 (local (if (zerop span) 1d0 (/ (- progress (car from)) span)))
                 (registered (and registry (gethash name registry)))
                 (syntax (and registered (registered-syntax registered)))
                 ;; (a pair of values that does not interpolate changes at
                 ;; the middle, given as computed values)
                 (typed (and syntax (not (eq syntax :universal))
                             (flet ((typed (frame)
                                      (registered-compute
                                       syntax (if (cddr frame)
                                                  (second (cddr frame))
                                                  (lookup-var vars name)))))
                               (let ((x (typed from)) (y (typed to)))
                                 (and x y
                                      (let* ((v (interpolate-registered
                                                 syntax x y
                                                 (apply-easing (or (second from)
                                                                   (anim-keyframe-easing a)
                                                                   :linear)
                                                               local)))
                                             (text (registered-value-text
                                                    syntax
                                                    (if (eq v :fail) (if (< local 0.5d0) x y) v))))
                                        (list* name (registered-text-values text) text)))))))
                 (entry (or typed (cddr (if (< local 0.5d0) from to)))))
            (when entry (push entry chosen))))
        (when chosen
          (setf (svref style +custom-properties+)
                (make-element-vars (nreverse chosen) (svref style +custom-properties+))))))))

(defun apply-anim (a style engine element parent-style entries base now)
  ;; (the values of the keyframes of a CSS animation, for getKeyframes(),
  ;; also before it starts)
  (when (eq (anim-kind a) :css-animation)
    (keyframe-values a engine element parent-style entries base))
  (let ((time (anim-sample-time a now)))
    ;; (the key that update-animations compares: one that is not shown has
    ;; not changed, or the page would be restyled every frame)
    (when (eq time :skip)
      (setf (anim-last-sample a) :skip))
    (unless (eq time :skip)
      (multiple-value-bind (phase active-time iteration progress) (anim-timing a time)
        (declare (ignore phase active-time))
        (setf (anim-last-sample a) (list iteration progress))
        (when progress
          (cond ((not (eq (anim-kind a) :css-transition))
                 (apply-keyframe-anim a style engine element parent-style entries base progress))
                ((stringp (anim-property a))
                 ;; (a registered custom property)
                 (let ((name (anim-property a))
                       (text (custom-transition-text a progress)))
                   (when text
                     (setf (svref style +custom-properties+)
                           (make-element-vars (list (list* name (registered-text-values text) text))
                                              (svref style +custom-properties+))))))
                (t
                 (setf (svref style (anim-property a))
                       (values (interpolate-property (anim-property a) (anim-from a) (anim-to a)
                                                     progress))))))))))

(defun composite-order (anims)
  "ANIMS in the order their effects apply: CSS animations (by their place in
animation-name), animations of scripts, then transitions (they win)."
  (flet ((rank (a) (ecase (anim-class a) (:css-animation 0) (:script 1) (:css-transition 2))))
    (sort (copy-list anims)
          (lambda (x y)
            (let ((rx (rank x)) (ry (rank y)))
              (cond ((/= rx ry) (< rx ry))
                    ((= rx 0) (< (anim-position x) (anim-position y)))
                    (t (< (anim-id x) (anim-id y)))))))))

;;; ---- transitions

(defun transitioned-indices (name)
  "The longhand indices of the property NAME of transition-property, :ALL, or NIL."
  (cond ((string= name "all") :all)
        (t (let* ((name (or (gethash name *aliases*) name))
                  (longhands (shorthand-longhands name)))
             (if longhands
                 (loop for n in longhands
                       for p = (find-prop n)
                       when p collect (prop-index p))
                 (let ((p (find-prop name))) (and p (list (prop-index p)))))))))

(defun nth-cyclic (list i)
  (if (consp list) (nth (mod i (length list)) list) nil))

(defun transition-parameters (style)
  "For STYLE: a vector, by property index, of (duration delay easing
allow-discrete) in ms for the properties it transitions (NIL for the
others), or NIL when it transitions none.  Second value: those of the
custom properties, a list of (name . parameters), the name :ALL for all."
  (let ((names (svref style +transition-property+))
        (durations (svref style +transition-duration+))
        (delays (svref style +transition-delay+))
        (easings (svref style +transition-timing-function+))
        (behaviors (svref style +transition-behavior+))
        (table nil)
        (custom '()))
    (when (and (consp names)
               (or (some (lambda (d) (and (realp d) (plusp d))) durations)
                   (some (lambda (d) (and (realp d) (plusp d))) delays)))
      (loop for name in names
            for i from 0
            do (let ((indices (and (stringp name) (transitioned-indices name)))
                     (params (list (* 1000d0 (max 0d0 (dfloat (or (nth-cyclic durations i) 0d0))))
                                   (* 1000d0 (dfloat (or (nth-cyclic delays i) 0d0)))
                                   (or (nth-cyclic easings i) :ease)
                                   (eq (nth-cyclic behaviors i) :allow-discrete))))
                 (when (and (stringp name) (or (string= name "all") (string-prefix-p "--" name)))
                   (push (cons (if (string= name "all") :all name) params) custom))
                 (when indices
                   (unless table (setf table (make-array +prop-count+ :initial-element nil)))
                   (if (eq indices :all)
                       (loop for j from 2 below +prop-count+
                             unless (and (discrete-index-p* j)
                                         (not (and (fourth params) (= j +display+))))
                               do (setf (svref table j) params))
                       (dolist (j indices) (setf (svref table j) params)))))))
    (values table (nreverse custom))))

(defun transition-of (element index &optional pseudo)
  "The transition of the property INDEX (the name of a custom property) of ELEMENT."
  (find-if (lambda (a) (and (markup-anim-p a :css-transition) (equal (anim-property a) index)))
           (element-anims element pseudo)))

;;; The transitions of registered custom properties (@property): the
;;; property of the transition is the name, its ends are computed values
;;; (REGISTERED-COMPUTE), and the value is set on the custom properties of
;;; the style (ANIMATE-WITH-VARS computes the style again with it).

(defun custom-transition-value (a progress)
  "The computed value of the transition A of a custom property at PROGRESS."
  (let* ((registered (gethash (anim-property a) (registered-properties (anim-engine a))))
         (syntax (and registered (registered-syntax registered)))
         (v (if (and syntax (not (eq syntax :universal)))
                (interpolate-registered syntax (anim-from a) (anim-to a) progress)
                :fail)))
    (values (if (eq v :fail) (if (< progress 0.5d0) (anim-from a) (anim-to a)) v)
            syntax)))

(defun custom-transition-text (a progress)
  (multiple-value-bind (value syntax) (custom-transition-value a progress)
    (and (consp syntax) (registered-value-text syntax value))))

(defun update-custom-transitions (engine element old base now custom pseudo)
  "Start, replace and cancel the transitions of the registered custom
properties of ELEMENT whose style changes from OLD to BASE.  CUSTOM: the
second value of TRANSITION-PARAMETERS."
  (let ((registry (registered-properties engine))
        (same-generation (eql (svref old +-clairn-generation+) (engine-generation engine)))
        (*em* (let ((size (svref base +font-size+))) (if (realp size) size 16d0)))
        (*rem* (engine-root-font-size engine))
        (*vw* (engine-width engine))
        (*vh* (engine-height engine)))
    (flet ((params-of (name)
             (cdr (or (assoc name custom :test #'equal) (assoc :all custom)))))
      (maphash
       (lambda (name registered)
         (let ((params (params-of name))
               (syntax (registered-syntax registered))
               (tr (transition-of element name pseudo)))
           (cond
             ((or (null params) (eq syntax :universal))
              (when tr (cancel-anim tr) (setf (anim-markup tr) nil)))
             (t
              (let ((a (registered-compute syntax (lookup-var (svref old +custom-properties+) name)))
                    (b (registered-compute syntax (lookup-var (svref base +custom-properties+) name))))
                (cond
                  ((or (null a) (null b)))
                  ((and (null tr) (equalp a b)))
                  ((and tr (equalp (anim-to tr) b)))
                  (t
                   (let ((from (if tr
                                   (let* ((time (anim-sample-time tr now))
                                          (progress (and (not (eq time :skip))
                                                         (nth-value 3 (anim-timing tr time)))))
                                     (if progress (custom-transition-value tr progress) (anim-to tr)))
                                   a)))
                     (when tr (cancel-anim tr) (setf (anim-markup tr) nil))
                     (when (and same-generation
                                (plusp (+ (first params) (second params)))
                                (not (equalp from b))
                                (or (fourth params)
                                    (not (eq (interpolate-registered syntax from b 0.5d0) :fail))))
                       (start-transition engine element name from b params now tr pseudo))))))))))
       registry))))

(defun anim-shown-value (a now)
  "The value that the transition A shows now."
  (let ((time (anim-sample-time a now)))
    (if (eq time :skip)
        (anim-to a)
        (let ((progress (nth-value 3 (anim-timing a time))))
          (if progress
              (values (interpolate-property (anim-property a) (anim-from a) (anim-to a) progress))
              (anim-to a))))))

(defun start-transition (engine element index from to params now &optional old pseudo)
  (destructuring-bind (duration delay easing &optional allow-discrete) params
    (declare (ignore allow-discrete))
    (let ((reversing-start from) (shortening 1d0))
      (when (and old (equalp to (anim-reversing-start old)))
        ;; going back to where the transition being replaced began: as far
        ;; as it had got (CSS Transitions, "reversing")
        (let ((progress (or (nth-value 3 (anim-timing old (animation-current-time old now))) 0d0)))
          (setf shortening (max 0d0 (min 1d0 (+ (* (abs progress) (anim-shortening old))
                                                (- 1d0 (anim-shortening old)))))
                reversing-start (anim-to old))
          (when (minusp delay) (setf delay (* delay shortening)))
          (setf duration (* duration shortening))))
      (let ((a (new-anim engine :css-transition element :pseudo pseudo
                         :name (if (stringp index) index (prop-name (svref *props* index)))
                         :property index
                         :from from :to to :reversing-start reversing-start
                         :shortening shortening :duration duration :delay delay
                         :easing easing :fill :backwards :start-time now)))
        (register-anim a)
        a))))

(defun update-transitions (engine element old base now &optional pseudo)
  "Start, replace and cancel the transitions of ELEMENT (of its
pseudo-element PSEUDO), whose style changes from OLD to BASE (computed
values without animations)."
  (multiple-value-bind (table custom) (transition-parameters base)
   (let ((running (remove-if-not (lambda (a) (markup-anim-p a :css-transition))
                                 (element-anims element pseudo)))
         (same-generation (eql (svref old +-clairn-generation+) (engine-generation engine))))
    ;; transitions of properties that are no longer transitioned
    (dolist (a running)
      (unless (or (stringp (anim-property a)) (and table (svref table (anim-property a))))
        (cancel-anim a)
        (setf (anim-markup a) nil)))
    ;; (of the registered custom properties)
    (when (or custom (some (lambda (a) (stringp (anim-property a))) running))
      (update-custom-transitions engine element old base now custom pseudo))
    (when table
      (loop for i from 2 below +prop-count+
            for params = (svref table i)
            when params
              do (let ((a (resolve-current-color i (svref old i) old))
                       (b (resolve-current-color i (svref base i) base))
                       (tr (transition-of element i pseudo)))
                   (cond
                     ((and (null tr) (or (eq a b) (equalp a b))))
                     ((and tr (equalp (anim-to tr) b)))
                     (t
                      (let ((from (if tr (anim-shown-value tr now) a)))
                        (when tr (cancel-anim tr) (setf (anim-markup tr) nil))
                        (when (and same-generation
                                   (plusp (+ (first params) (second params)))
                                   (not (equalp from b))
                                   ;; (discrete values with allow-discrete)
                                   (or (fourth params)
                                       (nth-value 1 (interpolate-property i from b 0.5d0))))
                          (start-transition engine element i from b params now tr pseudo)))))))))))

;;; ---- CSS animations

(defun hidden-by-ancestor-p (element)
  "True when an ancestor of ELEMENT is display: none (or has no style)."
  (loop for p = (flat-tree-parent element) then (flat-tree-parent p)
        while p
        do (let ((style (clairn/dom:element-style p)))
             (when (or (null style) (eq (svref style +display+) :none))
               (return t)))))

(defun set-css-animation-timing (a style position now)
  (flet ((pick (index default) (or (nth-cyclic (svref style index) position) default)))
    (let ((count (pick +animation-iteration-count+ 1))
          (overrides (anim-timing-overrides a)))
      (unless (member :duration overrides)
        (setf (anim-duration a) (* 1000d0 (max 0d0 (dfloat (pick +animation-duration+ 0d0))))))
      (unless (member :delay overrides)
        (setf (anim-delay a) (* 1000d0 (dfloat (pick +animation-delay+ 0d0)))))
      (unless (member :iterations overrides)
        (setf (anim-iterations a) (if (eq count :infinite) +forever+ (dfloat count))))
      (unless (member :direction overrides)
        (setf (anim-direction a) (pick +animation-direction+ :normal)))
      (unless (member :fill overrides)
        (setf (anim-fill a) (pick +animation-fill-mode+ :none)))
      (setf (anim-keyframe-easing a) (pick +animation-timing-function+ :ease)
            (anim-position a) position))
    (let ((timeline (pick +animation-timeline+ :auto)))
      (setf (anim-timeline a) (and (or (eq timeline :none) (progress-timeline-p timeline))
                                   timeline)
            (anim-range a) (cons (pick +animation-range-start+ :normal)
                                 (pick +animation-range-end+ :normal)))
      (setf (anim-unresolved-time a) (if (zerop (anim-duration a)) 100d0 0d0))
      (when (progress-timeline-p (anim-timeline a))
        ;; the iterations share the timeline (delays in time are not kept)
        (setf (anim-delay a) 0d0
              (anim-duration a) (if (forever-p (anim-iterations a))
                                    0d0
                                    (/ 100d0 (max (anim-iterations a) 1d-6))))))
    (let ((composite (pick +animation-composition+ :replace)))
      (unless (eq composite (anim-composite a))
        (setf (anim-composite a) composite (anim-cache a) nil)))
    (let ((paused (eq (pick +animation-play-state+ :running) :paused)))
      (cond ((and paused (not (anim-paused a))) (animation-pause a now))
            ((and (not paused) (anim-paused a)) (resume-anim a now))))))

(defun pseudo-element-absent-p (element pseudo base)
  "True when the pseudo-element PSEUDO of ELEMENT, of style BASE, is not
there: its element is display: none, or a ::before or ::after has no content."
  (let ((own (clairn/dom:element-style element)))
    (or (null own) (eq (svref own +display+) :none)
        (and (member pseudo '(:before :after))
             (not (consp (svref base +content+)))))))

(defun update-css-animations (engine element base now &optional pseudo)
  (let ((names (svref base +animation-name+))
        (existing (remove-if-not (lambda (a) (markup-anim-p a :css-animation))
                                 (element-anims element pseudo)))
        (claimed '()))
    (unless (or (eq (svref base +display+) :none) (hidden-by-ancestor-p element)
                (and pseudo (pseudo-element-absent-p element pseudo base)))
      (loop for name in (if (consp names) names '())
            for position from 0
            do (let ((rule (and (stringp name) (string/= name "none")
                                (find-keyframes-rule engine name))))
                 (when rule
                   (let ((a (find-if (lambda (x) (and (string= (anim-name x) name)
                                                      (not (member x claimed))))
                                     existing)))
                     (cond
                       (a (let ((frames (keyframes-of engine rule)))
                            ;; another rule, or the scripts changed its keyframes
                            ;; (and not those of the animation: setKeyframes())
                            (when (or (not (eq (anim-rule a) rule))
                                      (and (not (eq frames (anim-rule-frames a)))
                                           (eq (anim-frames a) (anim-rule-frames a))))
                              (setf (anim-rule a) rule
                                    (anim-frames a) frames
                                    (anim-rule-frames a) frames
                                    (anim-cache a) nil)))
                          (set-css-animation-timing a base position now))
                       (t
                        (setf a (new-anim engine :css-animation element :pseudo pseudo
                                                 :name name :rule rule
                                                 :frames (keyframes-of engine rule)
                                                 :start-time now))
                        (setf (anim-rule-frames a) (anim-frames a))
                        (set-css-animation-timing a base position now)
                        (register-anim a)))
                     (push a claimed))))))
    (dolist (a existing)
      (unless (member a claimed)
        (cancel-anim a)
        (setf (anim-markup a) nil)))))

;;; ---- the style of an element

(defun animation-name-none-p (names)
  (or (not (consp names)) (every (lambda (n) (equal n "none")) names)))

(defun transitions-possible-p (style)
  (let ((durations (svref style +transition-duration+))
        (delays (svref style +transition-delay+)))
    (or (and (consp durations) (some (lambda (d) (and (realp d) (plusp d))) durations))
        (and (consp delays) (some (lambda (d) (and (realp d) (plusp d))) delays)))))

(defun animated-element-p (element style)
  "True when the style of ELEMENT may have to be animated."
  (or (getf (clairn/dom:node-plist element) :animations)
      (not (animation-name-none-p (svref style +animation-name+)))
      (transitions-possible-p style)))

(defun animate-element-style (engine element parent-style entries base &optional pseudo)
  "BASE is the computed style of ELEMENT (from the matched ENTRIES), or with
PSEUDO, of that pseudo-element of it: start and stop its CSS animations and
transitions, and return its style with the animated values."
  (if pseudo
      ;; (the styles of a pseudo-element are not kept: its last base and
      ;; animated styles are, for its transitions)
      (let* ((cell (assoc pseudo (getf (clairn/dom:node-plist element) :pseudo-animated)))
             (previous (cddr cell))
             ;; (one that had no style or was display: none: its starting
             ;; style (@starting-style), when it has one)
             (old (if (and cell (not (eq (svref previous +display+) :none)))
                      (cadr cell)
                      *before-change-style*))
             (now (timeline-time engine)))
        (when (and old (not (eq old base)))
          (update-transitions engine element old base now pseudo))
        (update-css-animations engine element base now pseudo)
        (let ((style base))
          (let ((anims (element-anims element pseudo)))
            (when anims
              (setf style (animate-with-vars engine element parent-style entries base anims now
                                             t))))
          (if cell
              (setf (cdr cell) (cons base style))
              (push (cons pseudo (cons base style))
                    (getf (clairn/dom:node-plist element) :pseudo-animated)))
          style))
      (animate-own-style engine element parent-style entries base)))

(defun animate-with-vars (engine element parent-style entries base anims now pseudo)
  "BASE with the values of the animations ANIMS at NOW.  When they change
custom properties, the style is computed again with those values (var()
of an animated custom property takes its animated value), and animated."
  (flet ((animate (base)
           (let ((style (copy-seq base)))
             (dolist (a (composite-order anims) style)
               (unless (eq (anim-replace-state a) :removed)
                 (apply-anim a style engine element parent-style entries base now))))))
    (let* ((style (animate base))
           (vars (svref style +custom-properties+)))
      (if (eq vars (svref base +custom-properties+))
          style
          (let ((again (let ((*animated-custom-properties* vars))
                         (cascade-and-compute engine element parent-style entries pseudo))))
            (setf (svref again +-clairn-generation+) (svref base +-clairn-generation+))
            (let ((style (animate again)))
              ;; (the custom properties as animated from the first base)
              (setf (svref style +custom-properties+) vars)
              style))))))

(defun animate-own-style (engine element parent-style entries base)
  (let* ((plist-base (getf (clairn/dom:node-plist element) :base-style))
         (previous (clairn/dom:element-style element))
         ;; (an element that had no style or was display: none has no
         ;; before-change style, but its starting style (@starting-style)
         ;; when it has one)
         (old (if (and previous (not (eq (svref previous +display+) :none)))
                  (or plist-base previous)
                  *before-change-style*))
         (now (timeline-time engine)))
    (when (and old (not (eq old base)))
      (update-transitions engine element old base now))
    (update-css-animations engine element base now)
    (let ((anims (element-anims element)))
      (cond
        (anims
         (setf (getf (clairn/dom:node-plist element) :base-style) base)
         (animate-with-vars engine element parent-style entries base anims now nil))
        (t
         (when plist-base (remf (clairn/dom:node-plist element) :base-style))
         base)))))

;;; ---- playing (Web Animations)

(defun anim-now (a) (timeline-time (anim-engine a)))

(defun resume-anim (a now)
  "Unpause A where it was."
  (when (anim-paused a)
    (setf (anim-paused a) nil)
    (let ((hold (or (anim-hold-time a) 0d0)))
      (if (zerop (anim-rate a))
          (setf (anim-hold-time a) hold)
          (setf (anim-start-time a) (- now (/ hold (anim-rate a))) (anim-hold-time a) nil)))
    (register-anim a)))

(defun animation-play (a &optional (now (anim-now a)))
  "play(): from the start when it is finished (or the end, backwards).
NIL, or :invalid-state when it would have to rewind to an endless end."
  (let ((current (animation-current-time a now))
        (rate (anim-rate a))
        (end (animation-effect-end a))
        (seek nil))
    (cond ((and (plusp rate) (or (null current) (< current 0d0) (>= current end)))
           (setf seek 0d0))
          ((and (minusp rate) (or (null current) (<= current 0d0) (> current end)))
           (when (forever-p end) (return-from animation-play :invalid-state))
           (setf seek end))
          ((and (zerop rate) (null current)) (setf seek 0d0)))
    (setf (anim-paused a) nil)
    (let ((time (or seek current 0d0)))
      (if (or (zerop rate) (eq (anim-timeline a) :null))
          (setf (anim-hold-time a) time (anim-start-time a) nil)
          (setf (anim-start-time a) (- now (/ time rate)) (anim-hold-time a) nil)))
    (when (eq (anim-last-phase a) :idle) (setf (anim-finish-notified a) nil))
    (register-anim a)
    nil))

(defun animation-pause (a &optional (now (anim-now a)))
  (unless (anim-paused a)
    (let ((current (animation-current-time a now)))
      (setf (anim-hold-time a)
            (or current (if (minusp (anim-rate a))
                            (let ((end (animation-effect-end a)))
                              (if (forever-p end) (return-from animation-pause :invalid-state) end))
                            0d0))
            (anim-start-time a) nil
            (anim-paused a) t)
      (register-anim a)))
  nil)

(defun animation-finish (a &optional (now (anim-now a)))
  (let ((rate (anim-rate a)) (end (animation-effect-end a)))
    (when (or (zerop rate) (and (plusp rate) (forever-p end)))
      (return-from animation-finish :invalid-state))
    (let ((limit (if (plusp rate) end 0d0)))
      (setf (anim-paused a) nil)
      (if (eq (anim-timeline a) :null)
          (setf (anim-hold-time a) limit (anim-start-time a) nil)
          (setf (anim-start-time a) (- now (/ limit rate)) (anim-hold-time a) nil))
      (register-anim a)
      (resolve-pending a)
      nil)))

(defun animation-make-pending (a kind &optional (now (anim-now a)))
  "After play() (KIND :play) or pause() (:pause): A is pending until the
next frame, which gives it its start time (a playing animation holds its
current time until then) and resolves its ready promise."
  (when (and (eq kind :play) (anim-start-time a) (not (zerop (anim-rate a))))
    (setf (anim-hold-time a) (animation-current-time a now) (anim-start-time a) nil))
  (setf (anim-pending a) kind)
  (register-anim a)
  nil)

(defun resolve-pending (a &optional (now (anim-now a)))
  "End the pending play or pause of A (its ready promise resolves).  (One
without a timeline stays pending.)"
  (when (and (anim-pending a) (not (eq (anim-timeline a) :null)))
    (when (and (eq (anim-pending a) :play) (anim-hold-time a) (not (anim-paused a))
               (not (zerop (anim-rate a))))
      (setf (anim-start-time a) (- now (/ (anim-hold-time a) (anim-rate a)))
            (anim-hold-time a) nil))
    (setf (anim-pending a) nil)
    (queue-anim-event a :ready 0d0)))

(defun animation-persist (a)
  "persist(): A is not removed when others replace it (and comes back when it was)."
  (when (eq (anim-replace-state a) :removed)
    (setf (anim-replace-state a) :persisted)
    (register-anim a))
  (setf (anim-replace-state a) :persisted)
  nil)

(defun animation-cancel (a)
  (cancel-anim a)
  nil)

(defun animation-reverse (a &optional (now (anim-now a)))
  (let ((old (anim-rate a)))
    (animation-set-rate a (- old) now)
    (let ((result (animation-play a now)))
      (when result (animation-set-rate a old now))
      result)))

(defun animation-set-rate (a rate &optional (now (anim-now a)))
  (let ((current (animation-current-time a now))
        (rate (dfloat rate)))
    (setf (anim-rate a) rate)
    (when (and current (not (anim-paused a)) (not (eq (anim-pending a) :play))
               (or (anim-start-time a) (anim-hold-time a)))
      (if (zerop rate)
          (setf (anim-hold-time a) current (anim-start-time a) nil)
          (setf (anim-start-time a) (- now (/ current rate)) (anim-hold-time a) nil)))
    nil))

(defun animation-set-current-time (a time &optional (now (anim-now a)))
  "Seek A to TIME (ms).  An idle animation becomes paused there."
  (let ((time (dfloat time))
        (idle (and (null (anim-start-time a)) (null (anim-hold-time a)))))
    (if (or (anim-paused a) idle (zerop (anim-rate a)) (eq (anim-pending a) :play)
            (eq (anim-timeline a) :null))
        (setf (anim-hold-time a) time (anim-start-time a) nil)
        (setf (anim-start-time a) (- now (/ time (anim-rate a))) (anim-hold-time a) nil))
    (when idle (setf (anim-paused a) t))
    (register-anim a)
    nil))

(defun animation-set-start-time (a time &optional (now (anim-now a)))
  (declare (ignore now))
  (cond ((null time)
         (setf (anim-start-time a) nil)
         (unless (anim-hold-time a) (cancel-anim a :events nil)))
        (t (setf (anim-start-time a) (dfloat time) (anim-hold-time a) nil (anim-paused a) nil)
           (register-anim a)))
  (resolve-pending a)
  nil)

(defun animation-set-timeline (a origin &optional (now (anim-now a)))
  "Give A the DocumentTimeline whose originTime is ORIGIN (ms), or no
timeline (ORIGIN NIL).  Its start time stays (in the time of its timeline:
without a timeline its current time is unresolved then); one that holds its
current time without a timeline gets a start time again with one."
  (let ((old (anim-timeline a)))
    (cond ((null origin)
           (unless (eq old :null)
             (setf (anim-timeline a) :null)
             (when (anim-start-time a)
               (setf (anim-hold-time a) nil))))
          (t
           (let ((origin (dfloat origin)))
             (cond ((eq old :null)
                    (setf (anim-timeline a) nil)
                    (when (and (anim-hold-time a) (not (anim-paused a)) (not (anim-pending a))
                               (not (zerop (anim-rate a))))
                      (setf (anim-start-time a) (- now (/ (anim-hold-time a) (anim-rate a)))
                            (anim-hold-time a) nil)))
                   ((anim-start-time a)
                    (incf (anim-start-time a) (- origin (anim-time-offset a)))))
             (setf (anim-time-offset a) origin))))
    (unless (or (eq (animation-play-state a now) :idle)
                (eq (anim-replace-state a) :removed))
      (register-anim a))
    nil))

(defun animation-computed-timing (a &optional (now (anim-now a)))
  "A plist: :local-time :progress :current-iteration :active-duration :end-time."
  (let ((local (animation-current-time a now)))
    (multiple-value-bind (phase active-time iteration progress) (anim-timing a local)
      (declare (ignore phase active-time))
      (list :local-time local :progress progress
            :current-iteration iteration
            :active-duration (anim-active-duration a)
            :end-time (animation-effect-end a)))))

(defun animation-relevant-p (a &optional (now (anim-now a)))
  "True when A is current or in effect (getAnimations lists it)."
  (let ((state (animation-play-state a now)))
    (and (not (eq state :idle))
         (not (eq (anim-replace-state a) :removed))
         (multiple-value-bind (phase active-time) (anim-timing a (animation-current-time a now))
           (or active-time
               (eq phase :active)
               (and (eq phase :before) (plusp (anim-rate a)))
               (and (eq phase :after) (minusp (anim-rate a))))))))
