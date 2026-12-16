;;;; <canvas> and its 2D context: CanvasRenderingContext2D, CanvasGradient,
;;;; CanvasPattern and Path2D over clairn/canvas.  ImageData,
;;;; ImageBitmap and OffscreenCanvas are in the prelude.

(defpackage :clairn/script/canvas
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-image-for-url #:host-invalidate #:window
                #:window-closed #:window-host)
  (:import-from :clairn/script/binding #:&args #:arg #:call-helper #:call-reporting #:definterface
                #:dict-get #:dom-throw #:iface #:instance-for #:int #:jnum #:js-list #:js-object
                #:js-type-error #:make-wrapper #:nan-p #:nullish #:num #:str #:unwrap-node #:wrap)
  (:import-from :clairn/script/node #:canvas-size-changed #:finite #:in-main-document-p)
  (:import-from :clairn/script/element #:queue-task)
  (:import-from :clairn/script/html #:define-reflections #:html-named-p)
  (:import-from :clairn/script/style #:image-state)
  (:import-from :clairn/script/media #:element-video-image)
  (:import-from :clairn/dom #:element #:element-namespace #:element-p #:get-attribute #:node
                #:node-p #:node-plist #:text)
  (:import-from :clairn/js #:callable-p #:host-object-data #:host-object-p #:js-array-p
                #:js-array-to-list #:js-object-p #:js-string #:property #:throw-js-error
                #:value-to-boolean)
  (:import-from :clairn/canvas)
  (:import-from :clairn/canvas/context)
  (:import-from :clairn/platform)
  (:export #:element-canvas-image))
(in-package :clairn/script/canvas)

;;; ---- numbers

(defun finite (value)
  "VALUE as a double-float, or NIL when it is NaN or infinite."
  (let ((n (num value)))
    (and (not (nan-p n)) (< (abs n) 1d300) n)))

(defmacro with-finite ((&rest bindings) &body body)
  "Run BODY when each (VAR VALUE) of BINDINGS is a finite number (Canvas
ignores a call with any other)."
  `(let ,(mapcar (lambda (b) `(,(first b) (finite ,(second b)))) bindings)
     (when (and ,@(mapcar #'first bindings))
       ,@body)))

;;; ---- the bitmap of a canvas element

(defun canvas-dimension (element name default)
  "The attribute NAME of the canvas as a non-negative integer, else DEFAULT."
  (let* ((value (get-attribute element name))
         (n (and value (handler-case (parse-decimal (strip-ascii-whitespace value)) (error () nil)))))
    (if (and (integerp n) (>= n 0)) n default)))

(defun canvas-notifier (element)
  "What a change of the bitmap of the canvas ELEMENT calls: the page is to
be painted again (once until it is painted)."
  (let ((window *window*))
    (lambda ()
      (unless (getf (node-plist element) :canvas-notified)
        (when (and (not (window-closed window)) (in-main-document-p element))
          (setf (getf (node-plist element) :canvas-notified) t)
          (funcall (host-invalidate (window-host window)) :paint element))))))

(defun element-context (element)
  "The clairn/canvas context of the canvas ELEMENT (made on first use)."
  (or (getf (node-plist element) :canvas2d)
      (let* ((bitmap (clairn/canvas:make-bitmap (canvas-dimension element "width" 300)
                                                (canvas-dimension element "height" 150)))
             (context (clairn/canvas:make-context bitmap)))
        (setf (clairn/canvas:bitmap-on-change bitmap) (canvas-notifier element))
        (setf (getf (node-plist element) :canvas2d) context))))

(defun canvas-size-changed (element)
  "The width or height attribute of the canvas ELEMENT was set: its bitmap
is cleared to the new size and its context reset."
  (let ((context (getf (node-plist element) :canvas2d)))
    (when context
      (clairn/canvas:reset-context context)
      (clairn/canvas:resize-bitmap (clairn/canvas:context-bitmap context)
                                   (canvas-dimension element "width" 300)
                                   (canvas-dimension element "height" 150)))))

(defun element-canvas-image (element)
  "For the painter: the platform image of what is drawn on the canvas
ELEMENT, or NIL."
  (remf (node-plist element) :canvas-notified)
  (let ((context (getf (node-plist element) :canvas2d)))
    (and context (clairn/canvas:bitmap-image (clairn/canvas:context-bitmap context)))))

;;; ---- image sources

(defun image-source-clean-p (value)
  "Whether drawing the image source VALUE keeps a canvas origin-clean (HTML):
not an image that its response tainted, nor a canvas that is not."
  (let ((node (unwrap-node value)))
    (not (and node (element-p node)
              (or (getf (node-plist node) :image-tainted)
                  (getf (node-plist node) :canvas-tainted))))))

(defun taint-by-pattern (context style)
  "HTML: a pattern that is not origin-clean set as the fill or stroke style
of CONTEXT taints its canvas."
  (when (and (clairn/canvas:canvas-pattern-p style)
             (not (clairn/canvas:canvas-pattern-origin-clean style))
             (element-p (clairn/canvas:context-owner context)))
    (setf (getf (node-plist (clairn/canvas:context-owner context)) :canvas-tainted) t)))

(defun check-origin-clean (element)
  "Throws a SecurityError when the canvas ELEMENT is not origin-clean."
  (when (and (element-p element) (getf (node-plist element) :canvas-tainted))
    (dom-throw "SecurityError" "The canvas has been tainted by cross-origin data")))

(defun platform-image-pixels (node image)
  "The premultiplied pixels of the platform IMAGE that NODE shows, width and
height (cached on NODE), or NIL."
  (when image
    (let ((cached (getf (node-plist node) :canvas-pixels)))
      (unless (eq (car cached) image)
        (let ((rgba (clairn/platform:image-rgba-octets image)))
          (setf cached (cons image (and rgba (clairn/canvas:image-premultiplied rgba))))
          (setf (getf (node-plist node) :canvas-pixels) cached)))
      (and (cdr cached)
           (values (cdr cached) (clairn/platform:image-width image)
                   (clairn/platform:image-height image))))))

(defun image-source-pixels (value)
  "The premultiplied pixels of the image source VALUE: octets, width and
height; NIL when it has nothing to draw yet.  Throws for what is not an
image source."
  (let ((node (unwrap-node value)))
    (cond
      ((and node (element-p node) (html-named-p node "canvas"))
       (let* ((context (element-context node))
              (bitmap (clairn/canvas:context-bitmap context)))
         (when (or (zerop (clairn/canvas:bitmap-width bitmap))
                   (zerop (clairn/canvas:bitmap-height bitmap)))
           (dom-throw "InvalidStateError" "The canvas has no pixels"))
         (values (clairn/canvas:bitmap-pixels bitmap) (clairn/canvas:bitmap-width bitmap)
                 (clairn/canvas:bitmap-height bitmap))))
      ((and node (element-p node) (html-named-p node "img"))
       (when (eq (image-state node) :loaded)
         (let ((url (getf (node-plist node) :current-src)))
           (platform-image-pixels
            node (and url (funcall (host-image-for-url (window-host *window*)) url))))))
      ;; (HTML: the frame of the current playback position)
      ((and node (element-p node) (html-named-p node "video"))
       (platform-image-pixels node (element-video-image node :current-frame t)))
      ((and node (element-p node) (eq (element-namespace node) :svg)) nil)
      (t (js-type-error "The image argument is not an image source")))))

;;; ---- the context

(defun context-object (element)
  "The CanvasRenderingContext2D of the canvas ELEMENT."
  (or (getf (node-plist element) :context)
      (let* ((context (element-context element))
             (o (make-wrapper "CanvasRenderingContext2D" context)))
        (setf (clairn/canvas:context-owner context) element)
        (setf (getf (node-plist element) :context) o))))

(defun style-value (style)
  (cond ((clairn/canvas:canvas-gradient-p style)
         (or (clairn/canvas:canvas-gradient-js style) :null))
        ((clairn/canvas:canvas-pattern-p style)
         (or (clairn/canvas:canvas-pattern-js style) :null))
        (t (js-string (clairn/canvas:style-string style)))))

(defun style-from-value (value)
  "A color string, gradient or pattern of the JavaScript VALUE, or NIL."
  (let ((data (and (host-object-p value) (host-object-data value))))
    (cond ((or (clairn/canvas:canvas-gradient-p data) (clairn/canvas:canvas-pattern-p data))
           data)
          ((stringp value) (str value))
          ((js-object-p value) nil)
          ((or (numberp value) (eq value t) (eq value nil)) nil)
          (t nil))))

(defun keyword-of-string (string choices)
  "The keyword of STRING when it is one of CHOICES (strings), else NIL."
  (let ((found (find string choices :test #'string=)))
    (and found (intern (ascii-upcase found) :keyword))))

(defun fill-rule (value)
  (if (and (stringp value) (string= (str value) "evenodd")) :evenodd :nonzero))

(defun keyword-string (keyword)
  (js-string (ascii-downcase (symbol-name keyword))))

(defparameter *composite-operations*
  '("source-over" "source-in" "source-out" "source-atop" "destination-over"
    "destination-in" "destination-out" "destination-atop" "lighter" "copy" "xor"
    "multiply" "screen" "overlay" "darken" "lighten" "color-dodge" "color-burn"
    "hard-light" "soft-light" "difference" "exclusion" "hue" "saturation" "color"
    "luminosity"))

;;; ---- Path2D

(defstruct (path2d (:constructor make-path2d ()))
  (commands '()))            ; (op . args) in user space, newest first

(defun path2d-of (value)
  "The PATH2D of the JavaScript VALUE (or VALUE itself when it is one), or NIL."
  (if (path2d-p value)
      value
      (let ((data (and (host-object-p value) (host-object-data value))))
        (and (path2d-p data) data))))

(defun replay-path2d (context path)
  (dolist (command (reverse (path2d-commands path)))
    (destructuring-bind (op &rest args) command
      (ecase op
        (:move-to (apply #'clairn/canvas:move-to context args))
        (:line-to (apply #'clairn/canvas:line-to context args))
        (:close-path (clairn/canvas:close-path context))
        (:quadratic-curve-to (apply #'clairn/canvas:quadratic-curve-to context args))
        (:bezier-curve-to (apply #'clairn/canvas:bezier-curve-to context args))
        (:arc (apply #'clairn/canvas:arc context args))
        (:arc-to (apply #'clairn/canvas:arc-to context args))
        (:ellipse (apply #'clairn/canvas:ellipse context args))
        (:rect (apply #'clairn/canvas:rect context args))
        (:round-rect (apply #'clairn/canvas:round-rect context args))
        (:add
         (destructuring-bind (matrix sub) args
           (let ((saved (clairn/canvas:context-transform context)))
             (apply #'clairn/canvas:transform-by context matrix)
             (replay-path2d context sub)
             (setf (clairn/canvas:context-transform context) saved))))))))

(defmacro with-path-argument ((context value) &body body)
  "Run BODY with the Path2D VALUE (if it is one) as the current path of CONTEXT."
  (let ((path (gensym)) (saved (gensym)))
    `(let ((,path (path2d-of ,value)))
       (if ,path
           (let ((,saved (clairn/canvas:swap-path ,context nil)))
             (unwind-protect
                  (progn (replay-path2d ,context ,path) ,@body)
               (clairn/canvas:swap-path ,context ,saved)))
           (progn ,@body)))))

;;; SVG path data (new Path2D("M 0 0 L 10 10 ..."))

(defun svg-number (string start end)
  "The number written in STRING[START,END) (sign, digits, fraction,
exponent) as a double-float, or NIL."
  (let ((i start) (sign 1d0) (value 0d0) (digits 0))
    (when (and (< i end) (member (char string i) '(#\- #\+)))
      (when (char= (char string i) #\-) (setf sign -1d0))
      (incf i))
    (loop while (and (< i end) (digit-char-p (char string i)))
          do (setf value (+ (* value 10) (digit-char-p (char string i)))) (incf i) (incf digits))
    (when (and (< i end) (char= (char string i) #\.))
      (incf i)
      (let ((scale 0.1d0))
        (loop while (and (< i end) (digit-char-p (char string i)))
              do (incf value (* scale (digit-char-p (char string i))))
                 (setf scale (/ scale 10)) (incf i) (incf digits))))
    (when (and (< i end) (member (char string i) '(#\e #\E)))
      (incf i)
      (let ((exponent-sign 1) (exponent 0))
        (when (and (< i end) (member (char string i) '(#\- #\+)))
          (when (char= (char string i) #\-) (setf exponent-sign -1))
          (incf i))
        (loop while (and (< i end) (digit-char-p (char string i)))
              do (setf exponent (+ (* exponent 10) (digit-char-p (char string i)))) (incf i))
        (setf value (* value (expt 10d0 (* exponent-sign (min exponent 300)))))))
    (and (plusp digits) (= i end) (* sign value))))

(defun svg-path-numbers (string start)
  "Scan the numbers of SVG path data from START: a list of the numbers (or
flags) and the position after them."
  (let ((numbers '()) (i start) (n (length string)))
    (loop
      (loop while (and (< i n) (or (ascii-whitespace-p (char string i))
                                   (char= (char string i) #\,)))
            do (incf i))
      (when (or (>= i n) (not (or (digit-char-p (char string i))
                                  (member (char string i) '(#\- #\+ #\.)))))
        (return))
      (let ((begin i) (seen-dot nil) (seen-exp nil))
        (when (member (char string i) '(#\- #\+)) (incf i))
        (loop while (< i n)
              do (let ((c (char string i)))
                   (cond ((digit-char-p c) (incf i))
                         ((and (char= c #\.) (not seen-dot) (not seen-exp))
                          (setf seen-dot t) (incf i))
                         ((and (member c '(#\e #\E)) (not seen-exp))
                          (setf seen-exp t) (incf i)
                          (when (and (< i n) (member (char string i) '(#\- #\+))) (incf i)))
                         (t (return)))))
        (let ((value (svg-number string begin i)))
          (unless (realp value) (return))
          (push (coerce value 'double-float) numbers))))
    (values (nreverse numbers) i)))

(defun svg-arc-command (x1 y1 rx ry phi-degrees large sweep x2 y2)
  "The (:ellipse ...) of an SVG arc from X1 Y1 to X2 Y2, or a line."
  (let ((rx (abs rx)) (ry (abs ry)) (phi (* phi-degrees (/ pi 180))))
    (if (or (zerop rx) (zerop ry) (and (= x1 x2) (= y1 y2)))
        (list :line-to x2 y2)
        (let* ((cos-phi (cos phi)) (sin-phi (sin phi))
               (dx (/ (- x1 x2) 2)) (dy (/ (- y1 y2) 2))
               (x1p (+ (* cos-phi dx) (* sin-phi dy)))
               (y1p (+ (* (- sin-phi) dx) (* cos-phi dy)))
               (lambda-r (+ (/ (* x1p x1p) (* rx rx)) (/ (* y1p y1p) (* ry ry)))))
          (when (> lambda-r 1)
            (setf rx (* rx (sqrt lambda-r)) ry (* ry (sqrt lambda-r))))
          (let* ((num (- (* rx rx ry ry) (* rx rx y1p y1p) (* ry ry x1p x1p)))
                 (den (+ (* rx rx y1p y1p) (* ry ry x1p x1p)))
                 (coef (* (if (eq large sweep) -1 1)
                          (sqrt (max 0d0 (/ num (max den 1d-12))))))
                 (cxp (* coef (/ (* rx y1p) ry)))
                 (cyp (* coef (- (/ (* ry x1p) rx))))
                 (cx (+ (* cos-phi cxp) (- (* sin-phi cyp)) (/ (+ x1 x2) 2)))
                 (cy (+ (* sin-phi cxp) (* cos-phi cyp) (/ (+ y1 y2) 2)))
                 (theta1 (atan (/ (- y1p cyp) ry) (/ (- x1p cxp) rx)))
                 (theta2 (atan (/ (- (- y1p) cyp) ry) (/ (- (- x1p) cxp) rx))))
            (list :ellipse cx cy rx ry phi theta1 theta2 (not sweep)))))))

(defun parse-svg-path (string)
  "The commands of the SVG path data STRING (up to its first error)."
  (let ((commands '()) (i 0) (n (length string))
        (x 0d0) (y 0d0) (start-x 0d0) (start-y 0d0)
        (last-control nil) (last-op nil))
    (loop
      (loop while (and (< i n) (ascii-whitespace-p (char string i))) do (incf i))
      (when (>= i n) (return))
      (let ((op (char string i)))
        (unless (find op "MmLlHhVvCcSsQqTtAaZz") (return))
        (incf i)
        (multiple-value-bind (numbers next) (svg-path-numbers string i)
          (setf i next)
          (let ((relative (lower-case-p op)) (kind (ascii-upcase-char op)))
            (flet ((take (k)
                     (when (< (length numbers) k) (return-from parse-svg-path
                                                     (reverse commands)))
                     (let ((taken (subseq numbers 0 k)))
                       (setf numbers (nthcdr k numbers))
                       taken)))
              (if (char= kind #\Z)
                  (progn (push (list :close-path) commands)
                         (setf x start-x y start-y last-control nil last-op kind))
                  (loop
                    (destructuring-bind (&rest v)
                        (take (ecase kind ((#\M #\L #\T) 2) ((#\H #\V) 1) (#\C 6) ((#\S #\Q) 4)
                                (#\A 7)))
                      (flet ((ax (v) (if relative (+ x v) v))
                             (ay (v) (if relative (+ y v) v)))
                        (ecase kind
                          (#\M (setf x (ax (first v)) y (ay (second v)) start-x x start-y y)
                           (push (list :move-to x y) commands)
                           (setf kind #\L last-control nil))
                          (#\L (setf x (ax (first v)) y (ay (second v)) last-control nil)
                           (push (list :line-to x y) commands))
                          (#\H (setf x (ax (first v)) last-control nil)
                           (push (list :line-to x y) commands))
                          (#\V (setf y (ay (first v)) last-control nil)
                           (push (list :line-to x y) commands))
                          ((#\C #\S)
                           (let ((c1 (if (char= kind #\C)
                                          (list (ax (pop v)) (ay (pop v)))
                                          (if (and last-control (member last-op '(#\C #\S)))
                                              (list (- (* 2 x) (first last-control))
                                                    (- (* 2 y) (second last-control)))
                                              (list x y))))
                                  (c2 (list (ax (first v)) (ay (second v))))
                                  (ex (ax (third v))) (ey (ay (fourth v))))
                             (push (list :bezier-curve-to (first c1) (second c1)
                                         (first c2) (second c2) ex ey)
                                   commands)
                             (setf x ex y ey last-control c2)))
                          ((#\Q #\T)
                           (let ((c1 (if (char= kind #\Q)
                                          (list (ax (pop v)) (ay (pop v)))
                                          (if (and last-control (member last-op '(#\Q #\T)))
                                              (list (- (* 2 x) (first last-control))
                                                    (- (* 2 y) (second last-control)))
                                              (list x y))))
                                  (ex (ax (first v))) (ey (ay (second v))))
                             (push (list :quadratic-curve-to (first c1) (second c1) ex ey)
                                   commands)
                             (setf x ex y ey last-control c1)))
                          (#\A
                           (let ((ex (ax (sixth v))) (ey (ay (seventh v))))
                             (push (svg-arc-command x y (first v) (second v) (third v)
                                                    (/= (fourth v) 0) (/= (fifth v) 0) ex ey)
                                   commands)
                             (setf x ex y ey last-control nil))))))
                    (setf last-op (if (char= kind #\L) (ascii-upcase-char op) kind))
                    (when (null numbers) (return)))))))))
    (reverse commands)))

(defmacro define-path-methods (iface record)
  "The methods that make paths, on IFACE; RECORD: a function of the data
and a command (op . args) that does it."
  `(definterface ,iface ()
     (:method "closePath" :void (p) (funcall ,record p (list :close-path)))
     (:method "moveTo" :void (p x y)
       (with-finite ((x x) (y y)) (funcall ,record p (list :move-to x y))))
     (:method "lineTo" :void (p x y)
       (with-finite ((x x) (y y)) (funcall ,record p (list :line-to x y))))
     (:method "quadraticCurveTo" :void (p cpx cpy x y)
       (with-finite ((cpx cpx) (cpy cpy) (x x) (y y))
         (funcall ,record p (list :quadratic-curve-to cpx cpy x y))))
     (:method "bezierCurveTo" :void (p cp1x cp1y cp2x cp2y x y)
       (with-finite ((cp1x cp1x) (cp1y cp1y) (cp2x cp2x) (cp2y cp2y) (x x) (y y))
         (funcall ,record p (list :bezier-curve-to cp1x cp1y cp2x cp2y x y))))
     (:method "arcTo" :void (p x1 y1 x2 y2 r)
       (with-finite ((x1 x1) (y1 y1) (x2 x2) (y2 y2) (r r))
         (when (minusp r) (dom-throw "IndexSizeError" "The radius ~A is negative" r))
         (funcall ,record p (list :arc-to x1 y1 x2 y2 r))))
     (:method "rect" :void (p x y w h)
       (with-finite ((x x) (y y) (w w) (h h)) (funcall ,record p (list :rect x y w h))))
     (:method "roundRect" :void (p x y w h &optional radii)
       (with-finite ((x x) (y y) (w w) (h h))
         (let ((radii (round-rect-radii radii)))
           (when radii
             (funcall ,record p (list :round-rect x y w h radii))))))
     (:method "arc" :void (p x y r start end &optional anticlockwise)
       (with-finite ((x x) (y y) (r r) (start start) (end end))
         (when (minusp r) (dom-throw "IndexSizeError" "The radius ~A is negative" r))
         (funcall ,record p (list :arc x y r start end (value-to-boolean anticlockwise)))))
     (:method "ellipse" :void (p x y rx ry rotation start end
                                 &optional anticlockwise)
       (with-finite ((x x) (y y) (rx rx) (ry ry) (rotation rotation) (start start) (end end))
         (when (or (minusp rx) (minusp ry))
           (dom-throw "IndexSizeError" "The radius is negative"))
         (funcall ,record p (list :ellipse x y rx ry rotation start end
                                  (value-to-boolean anticlockwise)))))))

(defun round-rect-radii (value)
  "The radii of roundRect: a list of numbers or (x . y); NIL (after a
RangeError) when they are wrong."
  (let* ((items (cond ((eq value :undefined) (list 0d0))
                      ((js-array-p value) (js-array-to-list value))
                      (t (list value))))
         (radii (mapcar (lambda (item)
                          (if (js-object-p item)
                              (cons (or (finite (dict-get item "x" 0)) 0d0)
                                    (or (finite (dict-get item "y" 0)) 0d0))
                              (finite item)))
                        items)))
    (cond ((not (<= 1 (length radii) 4))
           (throw-js-error :range-error "roundRect: ~D radii" (length radii)))
          ((some #'null radii) nil)
          ((some (lambda (r) (if (consp r) (or (minusp (car r)) (minusp (cdr r))) (minusp r)))
                 radii)
           (throw-js-error :range-error "roundRect: a radius is negative"))
          (t radii))))

(defun run-path-command (context command)
  (destructuring-bind (op &rest args) command
    (ecase op
      (:close-path (clairn/canvas:close-path context))
      (:move-to (apply #'clairn/canvas:move-to context args))
      (:line-to (apply #'clairn/canvas:line-to context args))
      (:quadratic-curve-to (apply #'clairn/canvas:quadratic-curve-to context args))
      (:bezier-curve-to (apply #'clairn/canvas:bezier-curve-to context args))
      (:arc-to (apply #'clairn/canvas:arc-to context args))
      (:rect (apply #'clairn/canvas:rect context args))
      (:round-rect (apply #'clairn/canvas:round-rect context args))
      (:arc (apply #'clairn/canvas:arc context args))
      (:ellipse (apply #'clairn/canvas:ellipse context args)))))

(definterface "Path2D"
    (:type path2d
     :constructor (lambda (new-target args)
                    (let ((path (make-path2d))
                          (init (arg args 0)))
                      (cond ((path2d-of init)
                             (setf (path2d-commands path)
                                   (copy-list (path2d-commands (path2d-of init)))))
                            ((stringp init)
                             (setf (path2d-commands path)
                                   (reverse (parse-svg-path (str init))))))
                      (instance-for new-target "Path2D" path))))
  (:method "addPath" :void (p other &optional matrix)
    (let ((sub (path2d-of other)))
      (unless sub (js-type-error "addPath: the argument is not a Path2D"))
      (push (list :add (matrix-values matrix)
                  (let ((copy (make-path2d)))
                    (setf (path2d-commands copy) (copy-list (path2d-commands sub)))
                    copy))
            (path2d-commands p)))))

(define-path-methods "Path2D" (lambda (p command) (push command (path2d-commands p))))

(defun matrix-values (value)
  "a b c d e f of a DOMMatrix2DInit (the identity for undefined)."
  (if (js-object-p value)
      (flet ((member-of (name alias default)
               (or (finite (dict-get value name (dict-get value alias default))) default)))
        (list (member-of "a" "m11" 1d0) (member-of "b" "m12" 0d0) (member-of "c" "m21" 0d0)
              (member-of "d" "m22" 1d0) (member-of "e" "m41" 0d0) (member-of "f" "m42" 0d0)))
      (list 1d0 0d0 0d0 1d0 0d0 0d0)))

;;; ---- TextMetrics

(defstruct text-metrics metrics bounds)

(defun actual-bound (m key)
  (when (text-metrics-bounds m)
    (setf (text-metrics-metrics m)
          (nconc (text-metrics-metrics m) (funcall (text-metrics-bounds m)))
          (text-metrics-bounds m) nil))
  (getf (text-metrics-metrics m) key))

(definterface "TextMetrics" (:type text-metrics)
  (:get "width" :num (m) (getf (text-metrics-metrics m) :width))
  (:get "actualBoundingBoxLeft" :num (m) (actual-bound m :actual-left))
  (:get "actualBoundingBoxRight" :num (m) (actual-bound m :actual-right))
  (:get "actualBoundingBoxAscent" :num (m) (actual-bound m :actual-ascent))
  (:get "actualBoundingBoxDescent" :num (m) (actual-bound m :actual-descent))
  (:get "fontBoundingBoxAscent" :num (m) (getf (text-metrics-metrics m) :font-ascent))
  (:get "fontBoundingBoxDescent" :num (m) (getf (text-metrics-metrics m) :font-descent))
  (:get "emHeightAscent" :num (m) (getf (text-metrics-metrics m) :em-ascent))
  (:get "emHeightDescent" :num (m) (getf (text-metrics-metrics m) :em-descent))
  (:get "hangingBaseline" :num (m) (getf (text-metrics-metrics m) :hanging))
  (:get "alphabeticBaseline" :num (m) (getf (text-metrics-metrics m) :alphabetic))
  (:get "ideographicBaseline" :num (m) (getf (text-metrics-metrics m) :ideographic)))

;;; ---- CanvasGradient, CanvasPattern

(definterface "CanvasGradient" (:type clairn/canvas/context::canvas-gradient)
  (:method "addColorStop" :void (g offset (color :str))
    (let ((offset (finite offset)))
      (case (and offset (clairn/canvas:gradient-add-stop g offset color))
        ((:index-size nil)
         (when (or (null offset) (not (<= 0 offset 1)))
           (dom-throw "IndexSizeError" "The offset is outside 0..1")))
        (:syntax (dom-throw "SyntaxError" "~S is not a color" color))))))

(definterface "CanvasPattern" (:type clairn/canvas/context::canvas-pattern)
  (:method "setTransform" :void (p &optional matrix)
    (apply #'clairn/canvas:pattern-set-transform p (matrix-values matrix))))

(defun gradient-object (gradient)
  (setf (clairn/canvas:canvas-gradient-js gradient) (make-wrapper "CanvasGradient" gradient)))

;;; ---- CanvasRenderingContext2D

(defmacro define-number-property (name accessor &optional (test '(lambda (v) (declare (ignore v)) t)))
  `(definterface "CanvasRenderingContext2D" ()
     (:get ,name :num (c) (,accessor c))
     (:set ,name (c value)
       (let ((n (finite value)))
         (when (and n (funcall ,test n))
           (setf (,accessor c) n))))))

(defmacro define-keyword-property (name accessor choices)
  `(definterface "CanvasRenderingContext2D" ()
     (:get ,name :any (c) (keyword-string (,accessor c)))
     (:set ,name (c value)
       (when (stringp value)
         (let ((k (keyword-of-string (str value) ',choices)))
           (when k (setf (,accessor c) k)))))))

(definterface "CanvasRenderingContext2D" (:type clairn/canvas:context)
  (:get "canvas" :any (c)
    (let ((owner (clairn/canvas:context-owner c)))
      (if (node-p owner) (wrap owner) :null)))
  (:get "fillStyle" :any (c) (style-value (clairn/canvas:fill-style c)))
  (:set "fillStyle" (c value)
    (let ((style (style-from-value value)))
      (when style
        (taint-by-pattern c style)
        (clairn/canvas:set-fill-style c style))))
  (:get "strokeStyle" :any (c) (style-value (clairn/canvas:stroke-style c)))
  (:set "strokeStyle" (c value)
    (let ((style (style-from-value value)))
      (when style
        (taint-by-pattern c style)
        (clairn/canvas:set-stroke-style c style))))
  (:get "font" :str (c) (clairn/canvas:context-font c))
  (:set "font" (c (value :str)) (clairn/canvas:set-context-font c value))
  (:get "globalCompositeOperation" :any (c)
    (keyword-string (clairn/canvas:composite-operation c)))
  (:set "globalCompositeOperation" (c (value :str))
    (when (member value *composite-operations* :test #'string=)
      (setf (clairn/canvas:composite-operation c) (intern (ascii-upcase value) :keyword))))
  (:get "shadowColor" :any (c) (style-value (clairn/canvas:shadow-color c)))
  (:set "shadowColor" (c (value :str)) (clairn/canvas:set-shadow-color c value))
  (:get "imageSmoothingEnabled" :bool (c) (clairn/canvas:image-smoothing c))
  (:set "imageSmoothingEnabled" (c (value :bool)) (setf (clairn/canvas:image-smoothing c) value))
  (:get "imageSmoothingQuality" :str (c) (or (getf (wplist c) :smoothing-quality) "low"))
  (:set "imageSmoothingQuality" (c (value :str))
    (when (member value '("low" "medium" "high") :test #'string=)
      (setf (getf (wplist c) :smoothing-quality) value)))
  (:get "filter" :str (c) (clairn/canvas:context-filter c))
  (:set "filter" (c (value :str)) (clairn/canvas:set-context-filter c value))
  (:get "letterSpacing" :str (c) (clairn/canvas:letter-spacing c))
  (:set "letterSpacing" (c (value :str)) (clairn/canvas:set-letter-spacing c value))
  (:get "wordSpacing" :str (c) (clairn/canvas:word-spacing c))
  (:set "wordSpacing" (c (value :str)) (clairn/canvas:set-word-spacing c value))
  (:get "fontKerning" :str (c) "auto")
  (:set "fontKerning" (c value) nil)
  (:get "fontStretch" :str (c) "normal")
  (:set "fontStretch" (c value) nil)
  (:get "fontVariantCaps" :str (c) "normal")
  (:set "fontVariantCaps" (c value) nil)
  (:get "textRendering" :str (c) "auto")
  (:set "textRendering" (c value) nil)
  ;; state
  (:method "save" :void (c) (clairn/canvas:save-state c))
  (:method "restore" :void (c) (clairn/canvas:restore-state c))
  (:method "reset" :void (c)
    (clairn/canvas:reset-context c)
    (let ((bitmap (clairn/canvas:context-bitmap c)))
      (clairn/canvas:resize-bitmap bitmap (clairn/canvas:bitmap-width bitmap)
                                   (clairn/canvas:bitmap-height bitmap))))
  (:method "isContextLost" :bool (c) nil)
  (:method "getContextAttributes" :any (c)
    (js-object "alpha" t "colorSpace" (js-string "srgb") "desynchronized" nil
               "willReadFrequently" nil))
  ;; transforms
  (:method "scale" :void (c x y)
    (with-finite ((x x) (y y)) (clairn/canvas:scale-by c x y)))
  (:method "rotate" :void (c angle)
    (with-finite ((angle angle)) (clairn/canvas:rotate-by c angle)))
  (:method "translate" :void (c x y)
    (with-finite ((x x) (y y)) (clairn/canvas:translate c x y)))
  (:method "transform" :void (c a b cc d e f)
    (with-finite ((a a) (b b) (cc cc) (d d) (e e) (f f))
      (clairn/canvas:transform-by c a b cc d e f)))
  (:method "setTransform" :void (c &args args)
    (if (>= (length args) 6)
        (with-finite ((a (svref args 0)) (b (svref args 1)) (cc (svref args 2))
                      (d (svref args 3)) (e (svref args 4)) (f (svref args 5)))
          (clairn/canvas:set-transform c a b cc d e f))
        (apply #'clairn/canvas:set-transform c (matrix-values (arg args 0)))))
  (:method "getTransform" :any (c)
    (apply #'call-helper "makeMatrix"
           (map 'list #'jnum (clairn/canvas:context-transform c))))
  (:method "resetTransform" :void (c) (clairn/canvas:reset-transform c))
  ;; styles
  (:method "createLinearGradient" :any (c x0 y0 x1 y1)
    (let ((v (mapcar #'finite (list x0 y0 x1 y1))))
      (when (some #'null v) (js-type-error "createLinearGradient: a value is not finite"))
      (gradient-object (apply #'clairn/canvas:make-linear-gradient v))))
  (:method "createRadialGradient" :any (c x0 y0 r0 x1 y1 r1)
    (let ((v (mapcar #'finite (list x0 y0 r0 x1 y1 r1))))
      (when (some #'null v) (js-type-error "createRadialGradient: a value is not finite"))
      (when (or (minusp (third v)) (minusp (sixth v)))
        (dom-throw "IndexSizeError" "The radius is negative"))
      (gradient-object (apply #'clairn/canvas:make-radial-gradient v))))
  (:method "createConicGradient" :any (c angle x y)
    (let ((v (mapcar #'finite (list angle x y))))
      (when (some #'null v) (js-type-error "createConicGradient: a value is not finite"))
      (gradient-object (apply #'clairn/canvas:make-conic-gradient v))))
  (:method "createPattern" :any (c image repetition)
    (let ((repetition (if (nullish repetition) "" (str repetition))))
      (unless (member repetition '("" "repeat" "repeat-x" "repeat-y" "no-repeat")
                      :test #'string=)
        (dom-throw "SyntaxError" "~S is not a repetition" repetition))
      (multiple-value-bind (data w h) (image-source-pixels image)
        (if data
            (let ((pattern (clairn/canvas:make-pattern (copy-seq data) w h repetition)))
              (setf (clairn/canvas:canvas-pattern-origin-clean pattern)
                    (image-source-clean-p image))
              (setf (clairn/canvas:canvas-pattern-js pattern) (make-wrapper "CanvasPattern" pattern)))
            :null))))
  (:method "setLineDash" :void (c segments)
    (let ((values (mapcar #'finite (if (js-object-p segments)
                                       (js-array-to-list (call-helper "toArray" segments))
                                       '()))))
      (unless (some #'null values)
        (clairn/canvas:set-line-dash c values))))
  (:method "getLineDash" :any (c) (js-list (map 'list #'jnum (clairn/canvas:line-dash c))))
  ;; rectangles
  (:method "clearRect" :void (c x y w h)
    (with-finite ((x x) (y y) (w w) (h h)) (clairn/canvas:clear-rect c x y w h)))
  (:method "fillRect" :void (c x y w h)
    (with-finite ((x x) (y y) (w w) (h h)) (clairn/canvas:fill-rect c x y w h)))
  (:method "strokeRect" :void (c x y w h)
    (with-finite ((x x) (y y) (w w) (h h)) (clairn/canvas:stroke-rect c x y w h)))
  ;; paths
  (:method "beginPath" :void (c) (clairn/canvas:begin-path c))
  (:method "fill" :void (c &optional a b)
    (with-path-argument (c a)
      (clairn/canvas:fill-path c (fill-rule (if (path2d-of a) b a)))))
  (:method "stroke" :void (c &optional a)
    (with-path-argument (c a) (clairn/canvas:stroke-path c)))
  (:method "clip" :void (c &optional a b)
    (with-path-argument (c a)
      (clairn/canvas:clip-path c (fill-rule (if (path2d-of a) b a)))))
  (:method "isPointInPath" :bool (c &args args)
    (let* ((path (path2d-of (arg args 0)))
           (args (if path (subseq args 1) args)))
      (with-finite ((x (arg args 0)) (y (arg args 1)))
        (with-path-argument (c path)
          (clairn/canvas:point-in-path-p c x y (fill-rule (arg args 2)))))))
  (:method "isPointInStroke" :bool (c &args args)
    (let* ((path (path2d-of (arg args 0)))
           (args (if path (subseq args 1) args)))
      (with-finite ((x (arg args 0)) (y (arg args 1)))
        (with-path-argument (c path)
          (clairn/canvas:point-in-stroke-p c x y)))))
  (:method "drawFocusIfNeeded" :void (c &rest ignore) nil)
  (:method "scrollPathIntoView" :void (c &rest ignore) nil)
  ;; text
  (:method "fillText" :void (c (text :str) x y &optional max-width)
    (with-finite ((x x) (y y))
      (let ((max (if (eq max-width :undefined) nil (finite max-width))))
        (unless (and (not (eq max-width :undefined)) (or (null max) (<= max 0)))
          (clairn/canvas:fill-text c text x y max)))))
  (:method "strokeText" :void (c (text :str) x y &optional max-width)
    (with-finite ((x x) (y y))
      (let ((max (if (eq max-width :undefined) nil (finite max-width))))
        (unless (and (not (eq max-width :undefined)) (or (null max) (<= max 0)))
          (clairn/canvas:stroke-text c text x y max)))))
  (:method "measureText" :any (c (text :str))
    (multiple-value-bind (metrics bounds) (clairn/canvas:measure-text c text :defer-ink t)
      (unless metrics
        ;; No fonts available.
        (let ((w (* 6d0 (length text))))
          (setf metrics (list :width w :actual-left 0 :actual-right w :actual-ascent 8
                              :actual-descent 2 :font-ascent 9 :font-descent 3 :em-ascent 8
                              :em-descent 2 :hanging 7 :alphabetic 0 :ideographic -2))))
      (make-wrapper "TextMetrics" (make-text-metrics :metrics metrics :bounds bounds))))
  ;; images
  (:method "drawImage" :void (c image &args args)
    (let ((n (length args)))
      (unless (member n '(3 5 9))
        (js-type-error "drawImage: ~D arguments" n))
      (multiple-value-bind (data iw ih) (image-source-pixels image)
        (when (and data (not (image-source-clean-p image))
                   (element-p (clairn/canvas:context-owner c)))
          (setf (getf (node-plist (clairn/canvas:context-owner c)) :canvas-tainted) t))
        (when data
          (let ((v (map 'list #'finite (subseq args 1))))
            (unless (some #'null v)
              (case n
                (3 (clairn/canvas:draw-image c data iw ih 0 0 iw ih (first v) (second v) iw ih))
                (5 (clairn/canvas:draw-image c data iw ih 0 0 iw ih
                                             (first v) (second v) (third v) (fourth v)))
                (9 (apply #'clairn/canvas:draw-image c data iw ih v)))))))))
  (:method "createImageData" :any (c a &optional b)
    (multiple-value-bind (w h)
        (if (js-object-p a)
            (values (int (property a "width")) (int (property a "height")))
            (values (int a) (int b)))
      (when (or (zerop w) (zerop h))
        (dom-throw "IndexSizeError" "The size is 0"))
      (let ((w (abs w)) (h (abs h)))
        (call-helper "makeImageData" (clairn/js:make-uint8-array (make-octets (* 4 w h)))
                     w h))))
  (:method "getImageData" :any (c sx sy sw sh)
    (check-origin-clean (clairn/canvas:context-owner c))
    (let ((x (int sx)) (y (int sy)) (w (int sw)) (h (int sh)))
      (when (or (zerop w) (zerop h))
        (dom-throw "IndexSizeError" "The size is 0"))
      (when (minusp w) (setf x (+ x w) w (- w)))
      (when (minusp h) (setf y (+ y h) h (- h)))
      (when (> (* w h) 67108864)
        (throw-js-error :range-error "getImageData: too large"))
      (call-helper "makeImageData"
                   (clairn/js:make-uint8-array (clairn/canvas:get-image-data c x y w h)) w h)))
  (:method "putImageData" :void (c image-data dx dy &args args)
    (unless (js-object-p image-data) (js-type-error "putImageData: not an ImageData"))
    (let ((w (int (property image-data "width"))) (h (int (property image-data "height")))
           (octets (clairn/js:buffer-source-bytes (property image-data "data"))))
      (when (and octets (= (length octets) (* 4 w h)))
        (with-finite ((dx dx) (dy dy))
          (let ((dx (truncate dx)) (dy (truncate dy)))
            (if (>= (length args) 7)
                (let ((x (int (svref args 3))) (y (int (svref args 4)))
                      (dw (int (svref args 5))) (dh (int (svref args 6))))
                  (when (minusp dw) (setf x (+ x dw) dw (- dw)))
                  (when (minusp dh) (setf y (+ y dh) dh (- dh)))
                  (clairn/canvas:put-image-data c octets w h dx dy x y (+ x dw) (+ y dh)))
                (clairn/canvas:put-image-data c octets w h dx dy))))))))

(defun wplist (context)
  "A plist of the binding for CONTEXT (kept in its canvas element)."
  (let ((owner (clairn/canvas:context-owner context)))
    (if (node-p owner)
        (getf (node-plist owner) :canvas-binding)
        nil)))

(defun (setf wplist) (value context)
  (let ((owner (clairn/canvas:context-owner context)))
    (when (node-p owner)
      (setf (getf (node-plist owner) :canvas-binding) value))
    value))

(define-path-methods "CanvasRenderingContext2D" #'run-path-command)

(define-number-property "lineWidth" clairn/canvas:line-width (lambda (v) (> v 0)))
(define-number-property "miterLimit" clairn/canvas:miter-limit (lambda (v) (> v 0)))
(define-number-property "lineDashOffset" clairn/canvas:line-dash-offset)
(define-number-property "globalAlpha" clairn/canvas:global-alpha (lambda (v) (<= 0 v 1)))
(define-number-property "shadowBlur" clairn/canvas:shadow-blur (lambda (v) (>= v 0)))
(define-number-property "shadowOffsetX" clairn/canvas:shadow-offset-x)
(define-number-property "shadowOffsetY" clairn/canvas:shadow-offset-y)
(define-keyword-property "lineCap" clairn/canvas:line-cap ("butt" "round" "square"))
(define-keyword-property "lineJoin" clairn/canvas:line-join ("round" "bevel" "miter"))
(define-keyword-property "textAlign" clairn/canvas:text-align
  ("start" "end" "left" "right" "center"))
(define-keyword-property "textBaseline" clairn/canvas:text-baseline
  ("top" "hanging" "middle" "alphabetic" "ideographic" "bottom"))
(define-keyword-property "direction" clairn/canvas:text-direction ("ltr" "rtl" "inherit"))

;;; ---- the canvas element

(defun canvas-png (element)
  "The PNG file of what the canvas ELEMENT shows."
  (let ((context (getf (node-plist element) :canvas2d)))
    (clairn/canvas:encode-png
     (if context
         (clairn/canvas:context-bitmap context)
         (clairn/canvas:make-bitmap (canvas-dimension element "width" 300)
                                    (canvas-dimension element "height" 150))))))

(defun canvas-empty-size-p (element)
  (or (zerop (canvas-dimension element "width" 300))
      (zerop (canvas-dimension element "height" 150))))

(definterface "HTMLCanvasElement" (:parent "HTMLElement" :type element)
  (:method "getContext" :any (e (kind :str) &optional options)
    (if (string= kind "2d")
        (context-object e)
        :null))
  (:method "toDataURL" :str (e &rest ignore)
    (check-origin-clean e)
    (if (canvas-empty-size-p e)
        "data:,"
        (concat "data:image/png;base64," (clairn/canvas:base64-encode (canvas-png e)))))
  (:method "toBlob" :void (e callback &rest ignore)
    (unless (callable-p callback) (js-type-error "toBlob: the callback is not a function"))
    (check-origin-clean e)
    (let ((blob (if (canvas-empty-size-p e)
                    :null
                    (call-helper "makeBlob" (clairn/js:make-uint8-array (canvas-png e))
                                 (js-string "image/png")))))
      (queue-task (lambda () (call-reporting callback :undefined blob)))))
  (:method "transferControlToOffscreen" :any (e)
    (call-helper "offscreenFor" (wrap e)))
  (:method "captureStream" :any (e &rest ignore) (js-object)))
(define-reflections "HTMLCanvasElement" ("width" "width" :uint 300) ("height" "height" :uint 150))
