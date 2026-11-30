;;;; The <text> of an SVG image, drawn over the picture by Clairn itself
;;;; when the platform's rasterizer does not draw text (SBCL: SDL_image's
;;;; nanosvg draws shapes only).  The text is positioned as SVG 1.1 says:
;;;; x, y, dx, dy, text-anchor, textLength (lengthAdjust="spacing"), the
;;;; transforms of the ancestors and the viewBox of the root.  Glyphs are
;;;; not rotated or skewed: a transform moves and scales the text only.

(in-package :clairn.browser)

;;; ---- numbers, lengths and transforms

(defun svg-scan-number (string start)
  "The number written at START of STRING (after separators) and the index
after it; NIL when there is none."
  (declare (string string) (fixnum start))
  (let ((n (length string)) (i start))
    (loop while (and (< i n) (find (char string i) '(#\Space #\Tab #\Newline #\Return #\,)))
          do (incf i))
    (let ((sign 1) (mantissa 0) (scale 0) (digits 0) (exponent 0) (exponent-sign 1))
      (when (and (< i n) (find (char string i) "+-"))
        (when (char= (char string i) #\-) (setf sign -1))
        (incf i))
      (loop while (and (< i n) (digit-char-p (char string i)))
            do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
               (incf digits) (incf i))
      (when (and (< i n) (char= (char string i) #\.))
        (incf i)
        (loop while (and (< i n) (digit-char-p (char string i)))
              do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
                 (incf digits) (decf scale) (incf i)))
      (when (zerop digits)
        (return-from svg-scan-number nil))
      (when (and (< (1+ i) n) (char-equal (char string i) #\e)
                 (or (digit-char-p (char string (1+ i)))
                     (and (< (+ i 2) n) (find (char string (1+ i)) "+-")
                          (digit-char-p (char string (+ i 2))))))
        (incf i)
        (when (find (char string i) "+-")
          (when (char= (char string i) #\-) (setf exponent-sign -1))
          (incf i))
        (loop while (and (< i n) (digit-char-p (char string i)))
              do (setf exponent (+ (* exponent 10) (digit-char-p (char string i))))
                 (incf i)))
      (values (* sign (coerce mantissa 'double-float)
                 (expt 10d0 (max -300 (min 300 (+ scale (* exponent-sign exponent))))))
              i))))

(defun svg-numbers (string)
  "The numbers of the list STRING (\"1 2,3\")."
  (let ((out '()) (i 0))
    (loop
      (multiple-value-bind (number end) (svg-scan-number string i)
        (unless number (return (nreverse out)))
        (push number out)
        (setf i end)))))

(defun svg-length (string font-size)
  "The SVG length STRING in user units (the first of a list), or NIL.
FONT-SIZE is for em and ex; percentages are not known here (NIL)."
  (when string
    (multiple-value-bind (number end) (svg-scan-number string 0)
      (when number
        (let* ((rest (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  (subseq string end (or (position #\, string :start end)
                                                         (length string)))))
               (space (position #\Space rest))
               (unit (ascii-downcase (if space (subseq rest 0 space) rest))))
          (cond ((or (string= unit "") (string= unit "px")) number)
                ((string= unit "pt") (* number 4/3))
                ((string= unit "pc") (* number 16))
                ((string= unit "in") (* number 96))
                ((string= unit "cm") (* number (/ 96 2.54d0)))
                ((string= unit "mm") (* number (/ 96 25.4d0)))
                ((string= unit "em") (* number font-size))
                ((string= unit "ex") (* number font-size 1/2))
                ((string= unit "rem") (* number 16))
                (t nil)))))))

(defun svg-multiply (m n)
  "The matrix (a b c d e f) of applying N, then M."
  (destructuring-bind (a1 b1 c1 d1 e1 f1) m
    (destructuring-bind (a2 b2 c2 d2 e2 f2) n
      (list (+ (* a1 a2) (* c1 b2)) (+ (* b1 a2) (* d1 b2))
            (+ (* a1 c2) (* c1 d2)) (+ (* b1 c2) (* d1 d2))
            (+ (* a1 e2) (* c1 f2) e1) (+ (* b1 e2) (* d1 f2) f1)))))

(defparameter +svg-identity+ '(1d0 0d0 0d0 1d0 0d0 0d0))

(defun svg-transform (string)
  "The matrix of the transform attribute STRING (identity when invalid)."
  (let ((matrix +svg-identity+) (i 0) (n (length string)))
    (loop
      (let* ((open (position #\( string :start i))
             (close (and open (position #\) string :start open))))
        (unless close (return matrix))
        (let* ((name (string-trim '(#\Space #\Tab #\Newline #\Return #\,)
                                  (subseq string i open)))
               (args (svg-numbers (subseq string (1+ open) close)))
               (a1 (or (first args) 0d0)) (a2 (second args)) (a3 (third args))
               (step
                 (cond
                   ((string= name "matrix")
                    (and (= (length args) 6) args))
                   ((string= name "translate") (list 1d0 0d0 0d0 1d0 a1 (or a2 0d0)))
                   ((string= name "scale") (list a1 0d0 0d0 (or a2 a1) 0d0 0d0))
                   ((string= name "rotate")
                    (let* ((angle (* a1 (/ pi 180))) (cos (cos angle)) (sin (sin angle))
                           (cx (or a2 0d0)) (cy (or a3 0d0)))
                      (svg-multiply (list 1d0 0d0 0d0 1d0 cx cy)
                                    (svg-multiply (list cos sin (- sin) cos 0d0 0d0)
                                                  (list 1d0 0d0 0d0 1d0 (- cx) (- cy))))))
                   ((string= name "skewX") (list 1d0 0d0 (tan (* a1 (/ pi 180))) 1d0 0d0 0d0))
                   ((string= name "skewY") (list 1d0 (tan (* a1 (/ pi 180))) 0d0 1d0 0d0 0d0))
                   (t nil))))
          (unless step (return +svg-identity+))
          (setf matrix (svg-multiply matrix (mapcar (lambda (x) (coerce x 'double-float)) step))
                i (min n (1+ close))))))))

(defun svg-viewport-matrix (view-box preserve-aspect-ratio width height)
  "The matrix from the user space given by the viewBox attribute VIEW-BOX
to a viewport of WIDTH x HEIGHT px, aligned as the preserveAspectRatio
attribute PRESERVE-ASPECT-RATIO says (NIL for the default xMidYMid meet).
NIL when VIEW-BOX is missing or invalid."
  (let ((view-box (and view-box (svg-numbers view-box))))
    (when (and (= (length view-box) 4) (plusp (third view-box)) (plusp (fourth view-box)))
      (destructuring-bind (x y w h) view-box
        (let* ((par (split-ascii-whitespace (or preserve-aspect-ratio "")))
               (par (if (equal (first par) "defer") (rest par) par))
               (align (or (first par) "xMidYMid"))
               (slice (equal (second par) "slice"))
               (sx (/ width w)) (sy (/ height h)))
          (if (string= align "none")
              (list sx 0d0 0d0 sy (- (* x sx)) (- (* y sy)))
              (let ((s (if slice (max sx sy) (min sx sy)))
                     (fx (cond ((search "xMin" align) 0) ((search "xMax" align) 1) (t 1/2)))
                     (fy (cond ((search "YMin" align) 0) ((search "YMax" align) 1) (t 1/2))))
                (list s 0d0 0d0 s
                      (+ (* fx (- width (* w s))) (- (* x s)))
                      (+ (* fy (- height (* h s))) (- (* y s)))))))))))

(defun svg-view-box-matrix (element width height)
  "The matrix from the user space of the root ELEMENT to its picture of
WIDTH x HEIGHT px (viewBox and preserveAspectRatio, or the width and
height attributes)."
  (or (svg-viewport-matrix (or (clairn.dom:get-attribute element "viewBox")
                               (svg-symbol-view-box element))
                           (clairn.dom:get-attribute element "preserveAspectRatio")
                           width height)
      (let ((w (svg-length (clairn.dom:get-attribute element "width") 16d0))
            (h (svg-length (clairn.dom:get-attribute element "height") 16d0)))
        (list (if (and w (plusp w)) (/ width w) 1d0) 0d0 0d0
              (if (and h (plusp h)) (/ height h) 1d0) 0d0 0d0))))

;;; ---- properties

(defstruct (svg-text-style (:conc-name svg-ts-))
  (families '(:serif))
  (size 16d0)
  (weight 400)
  (italic nil)
  (fill clairn.css:+black+)        ; a COLOR, or NIL (none, or a paint server)
  (fill-opacity 1d0)
  (opacity 1d0)                    ; the product of the ancestors' opacity
  (color clairn.css:+black+)
  (anchor :start)
  (visible t)
  (matrix +svg-identity+))

(defun svg-property (element name)
  "The value of the property NAME of ELEMENT: from its style attribute, or
its presentation attribute."
  (let ((style (clairn.dom:get-attribute element "style")))
    (or (and style (search name style)
             (dolist (declaration (split-string style #\;) nil)
               (let ((colon (position #\: declaration)))
                 (when (and colon
                            (string= (ascii-downcase (strip-ascii-whitespace
                                                      (subseq declaration 0 colon)))
                                     name))
                   (return (strip-ascii-whitespace (subseq declaration (1+ colon))))))))
        (let ((v (clairn.dom:get-attribute element name)))
          (and v (strip-ascii-whitespace v))))))

(defun svg-paint (value current)
  "The color of the paint VALUE (CURRENT for currentColor); NIL for none
and paint servers."
  (let ((values (clairn.css:strip-ws (clairn.css:component-values-from-string value))))
    (when values
      (let ((color (clairn.css:light-color (clairn.css:parse-color (first values)))))
        (cond ((eq color :currentcolor) current)
              ((clairn.css:color-p color) color)
              (t nil))))))

(defun svg-opacity (value)
  (let ((n (and value (svg-scan-number value 0))))
    (cond ((null n) 1d0)
          ((and (plusp (length value)) (char= (char value (1- (length value))) #\%))
           (max 0d0 (min 1d0 (/ n 100))))
          (t (max 0d0 (min 1d0 n))))))

(defun svg-child-style (element parent)
  "The style of ELEMENT, inheriting from the style PARENT."
  (let ((style (copy-svg-text-style parent)))
    (flet ((property (name) (svg-property element name)))
      (let ((v (property "font-family")))
        (when v
          (let ((parsed (clairn.css:parse-property-value
                         "font-family" (clairn.css:component-values-from-string v))))
            (when (and parsed (consp (cdr (first parsed))))
              (setf (svg-ts-families style) (cdr (first parsed)))))))
      (let ((v (property "font-size")))
        (when v
          (let ((size (if (and (plusp (length v)) (char= (char v (1- (length v))) #\%))
                          (let ((n (svg-scan-number v 0)))
                            (and n (* n 1/100 (svg-ts-size parent))))
                          (svg-length v (svg-ts-size parent)))))
            (when (and size (>= size 0))
              (setf (svg-ts-size style) (coerce size 'double-float))))))
      (let ((v (property "font-weight")))
        (when v
          (let ((v (ascii-downcase v)))
            (setf (svg-ts-weight style)
                  (cond ((string= v "bold") 700)
                        ((string= v "normal") 400)
                        ((string= v "bolder") (min 900 (+ (svg-ts-weight parent) 300)))
                        ((string= v "lighter") (max 100 (- (svg-ts-weight parent) 300)))
                        (t (let ((n (svg-scan-number v 0)))
                             (if n (max 1 (min 1000 (round n))) (svg-ts-weight parent)))))))))
      (let ((v (property "font-style")))
        (when v
          (setf (svg-ts-italic style) (and (member (ascii-downcase v) '("italic" "oblique")
                                                   :test #'string=)
                                           t))))
      (let ((v (property "color")))
        (when v
          (let ((c (svg-paint v (svg-ts-color parent))))
            (when c (setf (svg-ts-color style) c)))))
      (let ((v (property "fill")))
        (when v
          (setf (svg-ts-fill style) (svg-paint v (svg-ts-color style)))))
      (let ((v (property "fill-opacity")))
        (when v (setf (svg-ts-fill-opacity style) (svg-opacity v))))
      (let ((v (property "opacity")))
        (when v (setf (svg-ts-opacity style) (* (svg-ts-opacity parent) (svg-opacity v)))))
      (let ((v (property "text-anchor")))
        (when v
          (let ((v (ascii-downcase v)))
            (setf (svg-ts-anchor style)
                  (cond ((string= v "middle") :middle)
                        ((string= v "end") :end)
                        (t :start))))))
      (let ((v (property "visibility")))
        (when v
          (setf (svg-ts-visible style)
                (not (member (ascii-downcase v) '("hidden" "collapse") :test #'string=)))))
      (let ((v (clairn.dom:get-attribute element "transform")))
        (when v
          (setf (svg-ts-matrix style) (svg-multiply (svg-ts-matrix parent) (svg-transform v))))))
    style))

;;; ---- drawing

(defun svg-matrix-scale (matrix)
  "How much MATRIX scales lengths (the square root of its determinant)."
  (destructuring-bind (a b c d e f) matrix
    (declare (ignore e f))
    (sqrt (abs (- (* a d) (* b c))))))

(defun svg-composite-mask (image mask ox oy color alpha)
  "Paint COLOR with ALPHA (0 to 1) over IMAGE (#xAARRGGBB pixels, not
premultiplied) through the coverage of MASK (white drawn on black) put at
OX,OY."
  (let ((data (clairn.platform:image-data image))
        (iw (clairn.platform:image-width image)) (ih (clairn.platform:image-height image))
        (mw (clairn.platform:canvas-width mask)) (mh (clairn.platform:canvas-height mask))
        (pixels (clairn.platform:canvas-pixels mask))
        (sr (clairn.css:color-r color)) (sg (clairn.css:color-g color))
        (sb (clairn.css:color-b color))
        (opacity (round (* 255 (max 0 (min 1 (* alpha (clairn.css:color-a color))))))))
    (when (plusp opacity)
      (loop for my from (max 0 (- oy)) below (min mh (- ih oy))
            do (loop for mx from (max 0 (- ox)) below (min mw (- iw ox))
                     do (let ((coverage (logand (aref pixels (+ (* my mw) mx)) 255)))
                          (when (plusp coverage)
                            (let* ((index (+ (* (+ oy my) iw) ox mx))
                                   (dst (aref data index))
                                   (sa (floor (* coverage opacity) 255))
                                   (da (ldb (byte 8 24) dst))
                                   (db (floor (* da (- 255 sa)) 255))  ; dst weight
                                   (oa (+ sa db)))
                              (when (plusp oa)
                                (flet ((mix (s d) (round (+ (* s sa) (* d db)) oa)))
                                  (setf (aref data index)
                                        (logior (ash oa 24)
                                                (ash (mix sr (ldb (byte 8 16) dst)) 16)
                                                (ash (mix sg (ldb (byte 8 8) dst)) 8)
                                                (mix sb (ldb (byte 8 0) dst))))))))))))
    image))

(defun svg-draw-run (image string style x y spacing)
  "Draw STRING of STYLE over IMAGE with its origin at the user-space point
X,Y, adding SPACING user units after each character."
  (let* ((matrix (svg-ts-matrix style))
         (scale (svg-matrix-scale matrix))
         (size (* scale (svg-ts-size style)))
         (fill (svg-ts-fill style)))
    (when (and fill (svg-ts-visible style) (> size 0.5d0) (< size 2000)
               (plusp (length string)))
      (destructuring-bind (a b c d e f) matrix
        (let* ((font (clairn.platform:open-font (svg-ts-families style) size
                                                (svg-ts-weight style) (svg-ts-italic style)))
               (device-spacing (* spacing scale))
               (advance (+ (clairn.platform:text-width font string)
                           (* device-spacing (length string))))
               (dx (+ (* a x) (* c y) e))
               (dy (+ (* b x) (* d y) f))
               (ascent (clairn.platform:font-ascent font))
               (descent (clairn.platform:font-descent font))
               (pad (+ 2 (ceiling size 2)))
               (ox (- (floor dx) pad))
               (oy (- (round (- dy ascent)) pad))
               (mask (clairn.platform:make-canvas (+ (ceiling (max 0 advance)) (* 2 pad) 1)
                                                  (+ (ceiling (+ ascent descent)) (* 2 pad)))))
          (clairn.platform:canvas-clear mask 0 0 0)
          (if (zerop device-spacing)
              (clairn.platform:canvas-draw-text mask font string 0 (length string)
                                                (- dx ox) (- dy oy) 255 255 255)
              (let ((pen (- dx ox)))
                (dotimes (i (length string))
                  (clairn.platform:canvas-draw-text mask font string i (1+ i)
                                                    pen (- dy oy) 255 255 255)
                  (incf pen (+ (clairn.platform:char-width font (char string i))
                               device-spacing)))))
          (svg-composite-mask image mask ox oy fill
                              (* (svg-ts-fill-opacity style) (svg-ts-opacity style))))))))

(defun svg-run-width (string style)
  "The advance of STRING in the user units of STYLE."
  (let* ((scale (svg-matrix-scale (svg-ts-matrix style)))
         (size (* scale (svg-ts-size style))))
    (if (or (<= scale 0) (<= size 0) (zerop (length string)))
        0d0
        (/ (clairn.platform:text-width
            (clairn.platform:open-font (svg-ts-families style) size
                                       (svg-ts-weight style) (svg-ts-italic style))
            string)
           scale))))

(defun svg-text-pieces (text style)
  "The pieces of the <text> element TEXT: a list of (string style x y dx dy
owner), X and Y NIL unless an element sets them for the piece's first
character; OWNER is the element (text or tspan) it belongs to.  Spaces are
collapsed as by white-space: normal."
  (let ((pieces '()) (pending nil) (space-before t))
    (labels ((first-length (element name size)
               (let ((v (clairn.dom:get-attribute element name)))
                 (and v (svg-length v size))))
             (visit (element style depth)
               (setf pending (list (first-length element "x" (svg-ts-size style))
                                   (first-length element "y" (svg-ts-size style))
                                   (first-length element "dx" (svg-ts-size style))
                                   (first-length element "dy" (svg-ts-size style))))
               (clairn.dom:do-children (child element)
                 (cond
                   ((clairn.dom:text-p child)
                    (let ((string (with-output-to-string (out)
                                    (loop for ch across (clairn.dom:text-data child)
                                          do (if (find ch '(#\Space #\Tab #\Newline #\Return))
                                                 (unless space-before
                                                   (write-char #\Space out)
                                                   (setf space-before t))
                                                 (progn (write-char ch out)
                                                        (setf space-before nil)))))))
                      (when (or (plusp (length string)) (some #'identity pending))
                        (push (list* string style (append (or pending (list nil nil nil nil))
                                                          (list element)))
                              pieces)
                        (setf pending nil))))
                   ((and (clairn.dom:element-p child) (< depth 16)
                         (member (clairn.dom:element-local-name child) '("tspan" "a" "textPath")
                                 :test #'string=)
                         (not (equal (svg-property child "display") "none")))
                    (visit child (svg-child-style child style) (1+ depth))
                    (setf pending nil))))))
      (visit text style 0))
    ;; the last space of the text is not drawn
    (let ((last (find-if (lambda (p) (plusp (length (first p)))) pieces)))
      (when (and last (string-suffix-p " " (first last)))
        (setf (first last) (subseq (first last) 0 (1- (length (first last)))))))
    (nreverse pieces)))

(defun svg-draw-text-element (image text style)
  "Draw the <text> element TEXT (of STYLE) over IMAGE."
  (let ((pieces (svg-text-pieces text style))
        (x 0d0) (y 0d0)
        (chunks '())                    ; reversed
        (spacing (make-hash-table :test 'eq))
        (trailing (make-hash-table :test 'eq)))
    ;; textLength (lengthAdjust="spacing"): the space after each character
    ;; but the last of the element so that its text is as long as
    ;; textLength (SVG 2, "resolve text length")
    (let ((owners (remove-duplicates (cons text (mapcar (lambda (p) (nth 6 p)) pieces)))))
      (dolist (owner owners)
        (let ((length (svg-length (clairn.dom:get-attribute owner "textLength") 16d0)))
          (when (and length (>= length 0)
                     (not (equal (clairn.dom:get-attribute owner "lengthAdjust")
                                 "spacingAndGlyphs")))
            ;; the pieces of OWNER and of the elements inside it
            (let ((mine (remove-if-not
                         (lambda (p)
                           (and (plusp (length (first p)))
                                (loop for node = (nth 6 p) then (clairn.dom:node-parent node)
                                      while node
                                      thereis (eq node owner)
                                      until (eq node text))))
                         pieces)))
              (let ((natural (reduce #'+ (mapcar (lambda (p) (svg-run-width (first p) (second p)))
                                                 mine)))
                    (count (reduce #'+ (mapcar (lambda (p) (length (first p))) mine))))
                (when (> count 1)
                  (let ((delta (/ (- length natural) (1- count))))
                    (dolist (p mine)
                      (setf (gethash p spacing) delta))
                    (setf (gethash (car (last mine)) trailing) delta)))))))))
    ;; positions, in text chunks (an absolute x or y starts a chunk):
    ;; each chunk is a list (anchor-style start-x end-x . items)
    (dolist (piece pieces)
      (destructuring-bind (string piece-style px py pdx pdy owner) piece
        (declare (ignore owner))
        (when (or px py (null chunks))
          (when px (setf x px))
          (when py (setf y py))
          (push (list piece-style x x) chunks))
        (when pdx (incf x pdx))
        (when pdy (incf y pdy))
        (let ((extra (gethash piece spacing 0d0)))
          (push (list string piece-style x y extra) (cdddr (first chunks)))
          (incf x (- (+ (svg-run-width string piece-style) (* extra (length string)))
                     (gethash piece trailing 0d0)))
          (setf (third (first chunks)) x))))
    (dolist (chunk (reverse chunks))
      (destructuring-bind (anchor-style start-x end . items) chunk
        (let ((shift (case (svg-ts-anchor anchor-style)
                       (:middle (/ (- end start-x) -2))
                       (:end (- start-x end))
                       (t 0d0))))
          (dolist (item (reverse items))
            (destructuring-bind (string piece-style ix iy extra) item
              (svg-draw-run image string piece-style (+ ix shift) iy extra))))))))

(defparameter +svg-hidden-elements+
  '("defs" "clipPath" "mask" "symbol" "pattern" "marker" "linearGradient" "radialGradient"
    "filter" "title" "desc" "metadata" "style" "script" "foreignObject"))

(defun draw-svg-text (image svg &key (fill clairn.css:+black+) (color clairn.css:+black+))
  "Draw the <text> elements of the <svg> element SVG over IMAGE, its
picture.  FILL and COLOR are the root's inherited fill and color.  Text
under a filter is left out (filters are not drawn)."
  (let ((root (make-svg-text-style
               :fill fill :color color
               :matrix (svg-view-box-matrix svg (clairn.platform:image-width image)
                                            (clairn.platform:image-height image)))))
    (labels ((walk (element style depth)
               (let ((name (clairn.dom:element-local-name element)))
                 (unless (or (member name +svg-hidden-elements+ :test #'string=)
                             (> depth 64)
                             (equal (svg-property element "display") "none")
                             (clairn.dom:get-attribute element "filter"))
                   (let ((style (svg-child-style element style)))
                     (when (and (string= name "svg") (not (eq element svg)))
                       ;; a nested <svg>: its x and y (its viewBox is not applied)
                       (setf (svg-ts-matrix style)
                             (svg-multiply (svg-ts-matrix style)
                                           (list 1d0 0d0 0d0 1d0
                                                 (or (svg-length (clairn.dom:get-attribute
                                                                  element "x")
                                                                 (svg-ts-size style))
                                                     0d0)
                                                 (or (svg-length (clairn.dom:get-attribute
                                                                  element "y")
                                                                 (svg-ts-size style))
                                                     0d0)))))
                     (if (string= name "text")
                         (svg-draw-text-element image element style)
                         (when (member name '("svg" "g" "a" "switch") :test #'string=)
                           (clairn.dom:do-children (child element)
                             (when (clairn.dom:element-p child)
                               (walk child style (1+ depth)))))))))))
      (walk svg root 0))
    image))

(defun svg-has-text-p (element)
  (and (clairn.dom:find-element
        element (lambda (e) (string= (clairn.dom:element-local-name e) "text")))
       t))

(defun add-svg-file-text (image octets)
  "IMAGE, decoded from the file OCTETS: when that is an SVG file with
<text> and the platform's rasterizer does not draw text, with its text
drawn over it."
  (when (and image (not (clairn.platform:svg-text-supported-p))
             (svg-octets-with-text-p octets))
    (let ((svg (svg-file-element octets)))
      (when svg
        (draw-svg-text image svg))))
  image)

(defun svg-octets-with-text-p (octets)
  (let ((svg (map '(vector (unsigned-byte 8)) #'char-code "<svg"))
        (text (map '(vector (unsigned-byte 8)) #'char-code "<text")))
    (and (search svg octets :end2 (min (length octets) 1024))
         (search text octets)
         t)))
