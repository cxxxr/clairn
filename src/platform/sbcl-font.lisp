;;;; Fonts on SBCL: fontconfig chooses the files (through fc-match),
;;;; FreeType measures and rasterizes the glyphs.

(defpackage :clairn/platform/sbcl-font
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:char-width #:default-font-family #:file-exists-p #:font
                                        #:font-ascent #:font-cap-height #:font-data #:font-descent
                                        #:font-families #:font-line-gap #:font-size
                                        #:font-space-width #:font-stretch-score
                                        #:font-underline-offset #:font-underline-thickness
                                        #:font-x-height #:getenv #:glyphs-differ-p
                                        #:make-font #:open-font
                                        #:program-file #:register-web-font #:run-shell-command
                                        #:text-area-width #:text-control-width #:text-extent
                                        #:text-width)
  #+sbcl (:import-from :clairn/platform/sbcl)
  #+clysm-native (:import-from :clairn/platform/native)
  (:import-from :cffi)
  (:export #:glyph #:glyph-color #:glyph-coverage #:glyph-left #:glyph-rows #:glyph-top
           #:glyph-width #:render-glyph #:shape-text #:shaped #:shaped-advance #:shaped-glyph
           #:shaped-sized #:shaped-x-offset #:shaped-y-offset #:sized-face-scale #:stroked-glyph))

(in-package :clairn/platform/sbcl-font)

(cffi:define-foreign-library libfreetype
  (:darwin (:or "/opt/homebrew/lib/libfreetype.6.dylib" "/usr/local/lib/libfreetype.6.dylib" "libfreetype.6.dylib"))
  (t (:or "libfreetype.so.6" "libfreetype.so")))
(cffi:use-foreign-library libfreetype)

(cffi:defcfun ("FT_Init_FreeType" %ft-init) :int (library :pointer))
(cffi:defcfun ("FT_New_Face" %ft-new-face) :int
  (library :pointer) (path :string) (index :long) (face :pointer))
(cffi:defcfun ("FT_Set_Char_Size" %ft-set-char-size) :int
  (face :pointer) (width :long) (height :long) (hres :uint) (vres :uint))
(cffi:defcfun ("FT_Select_Size" %ft-select-size) :int (face :pointer) (index :int))
(cffi:defcfun ("FT_Get_Char_Index" %ft-get-char-index) :uint (face :pointer) (code :ulong))
(cffi:defcfun ("FT_Load_Glyph" %ft-load-glyph) :int (face :pointer) (index :uint) (flags :int32))
(cffi:defcfun ("FT_Render_Glyph" %ft-render-glyph) :int (slot :pointer) (mode :int))
(cffi:defcfun ("FT_Get_Sfnt_Table" %ft-get-sfnt-table) :pointer (face :pointer) (tag :int))

(cffi:defcfun ("FT_Get_MM_Var" %ft-get-mm-var) :int (face :pointer) (master :pointer))
(cffi:defcfun ("FT_Done_MM_Var" %ft-done-mm-var) :int (library :pointer) (master :pointer))
(cffi:defcfun ("FT_Set_Var_Design_Coordinates" %ft-set-var-design-coordinates) :int
  (face :pointer) (count :uint) (coords :pointer))

(cffi:defcfun ("FT_GlyphSlot_Oblique" %ft-oblique) :void (slot :pointer))
(cffi:defcfun ("FT_GlyphSlot_Embolden" %ft-embolden) :void (slot :pointer))

(defconstant +ft-load-no-hinting+ 2)
(defconstant +ft-load-color+ #x100000)

(defvar *ft-library* nil)

(defun ft-library ()
  (or *ft-library*
      (cffi:with-foreign-object (lib :pointer)
        (unless (zerop (%ft-init lib)) (error "FT_Init_FreeType failed"))
        (setf *ft-library* (cffi:mem-ref lib :pointer)))))

;;; ---- choosing files with fontconfig


(defvar *fc-cache* (make-hash-table :test 'equal))

(defun fc-weight (weight)
  (cond ((< weight 150) 0) ((< weight 250) 40) ((< weight 350) 50) ((< weight 450) 80)
        ((< weight 550) 100) ((< weight 650) 180) ((< weight 750) 200) ((< weight 850) 205)
        (t 210)))

(cffi:define-foreign-library libfontconfig
  (:darwin (:or "/opt/homebrew/lib/libfontconfig.1.dylib" "/usr/local/lib/libfontconfig.1.dylib" "libfontconfig.1.dylib"))
  (t (:or "libfontconfig.so.1" "libfontconfig.so")))

(defvar *fontconfig* :unknown "True when the fontconfig library could be loaded.")

(defun fontconfig-p ()
  (when (eq *fontconfig* :unknown)
    (setf *fontconfig* (handler-case (progn (cffi:use-foreign-library libfontconfig) t)
                         (error () nil)))
    (when *fontconfig* (add-program-fonts)))
  *fontconfig*)

(defun program-fonts-directory ()
  "PREFIX/share/NAME/fonts/ of the program PREFIX/bin/NAME: the fonts given
with a program (scripts/ui-package), or NIL."
  (let* ((file (program-file))
         (slash (and file (position #\/ file :from-end t)))
         (bin (and slash (position #\/ file :end slash :from-end t))))
    (and bin (concat (subseq file 0 bin) "/share/" (subseq file (1+ slash)) "/fonts/"))))

(defun add-program-fonts ()
  "Let fontconfig choose among the fonts given with the program too (so a
program shows its text where the system has no fonts it can use)."
  (let ((directory (program-fonts-directory)))
    (when (and directory (file-exists-p directory))
      (handler-case
          (cffi:foreign-funcall "FcConfigAppFontAddDir" :pointer (cffi:null-pointer)
                                                       :string directory :int)
        (error () nil)))))

(defun fc-match-library (pattern)
  "FcFontMatch for the pattern string: (family file index), or NIL."
  (let ((pat (cffi:foreign-funcall "FcNameParse" :string pattern :pointer)))
    (unless (cffi:null-pointer-p pat)
      (unwind-protect
           (progn
             (cffi:foreign-funcall "FcConfigSubstitute" :pointer (cffi:null-pointer)
                                                        :pointer pat :int 0 :int)
             (cffi:foreign-funcall "FcDefaultSubstitute" :pointer pat :void)
             (cffi:with-foreign-objects ((result :int) (string :pointer) (integer :int))
               (let ((match (cffi:foreign-funcall "FcFontMatch" :pointer (cffi:null-pointer)
                                                                :pointer pat :pointer result
                                                                :pointer)))
                 (unless (cffi:null-pointer-p match)
                   (unwind-protect
                        (flet ((get-string (name)
                                 (if (zerop (cffi:foreign-funcall
                                             "FcPatternGetString" :pointer match :string name
                                             :int 0 :pointer string :int))
                                     (cffi:foreign-string-to-lisp (cffi:mem-ref string :pointer)
                                                                  :encoding :utf-8)
                                     "")))
                          (list (get-string "family") (get-string "file")
                                (if (zerop (cffi:foreign-funcall
                                            "FcPatternGetInteger" :pointer match
                                            :string "index" :int 0 :pointer integer :int))
                                    (cffi:mem-ref integer :int)
                                    0)))
                     (cffi:foreign-funcall "FcPatternDestroy" :pointer match :void))))))
        (cffi:foreign-funcall "FcPatternDestroy" :pointer pat :void)))))

(defun fc-match (pattern)
  "The best match of fontconfig for PATTERN: (family file index), cached."
  (or (gethash pattern *fc-cache*)
      (setf (gethash pattern *fc-cache*)
            (or (and (fontconfig-p) (handler-case (fc-match-library pattern) (error () nil)))
                ;; without the library: the fc-match program
                (let* ((text (run-shell-command "fc-match" "-f" "%{family[0]}|%{file}|%{index}"
                                                pattern))
                       (parts (split-string text #\|)))
                  (if (= (length parts) 3)
                      (list (first parts) (second parts)
                            (or (parse-integer (third parts) :junk-allowed t) 0))
                      (list "" "" 0)))))))

(defun fc-pattern (family weight italic)
  (format nil "~A:weight=~D:slant=~D"
          (remove-if (lambda (c) (find c ":,-")) family)   ; pattern syntax characters
          (fc-weight weight) (if italic 100 0)))

(defun default-family ()
  "The family that fontconfig gives for a name it does not know."
  (first (fc-match "clairn nonexistent font")))

(defun default-font-family ()
  "The name of the family used when a style names no installed font."
  (default-family))

(defparameter *family-aliases*
  '(("helvetica" . "Arial") ("times" . "Times New Roman") ("courier" . "Courier New"))
  "Names that stand for another family, as in Chrome.")

(defparameter *metric-compatible*
  '(("arial" "liberation sans" "arimo")
    ("times new roman" "liberation serif" "tinos")
    ("courier new" "liberation mono" "cousine"))
  "Families that may be replaced by a font with the same metrics.")

(defun match-with-style (name weight italic)
  "fc-match for the family NAME; when the italic match is another family
(the family has no italic), the upright face is used instead."
  (let ((match (fc-match (fc-pattern name weight italic))))
    (if italic
        (let ((upright (fc-match (fc-pattern name weight nil))))
          (if (string= (first match) (first upright)) match upright))
        match)))

(defun resolve-family (family weight italic)
  "The font file for the CSS FAMILY (a string or a generic keyword):
(family file index), or NIL when no such font is installed."
  (cond
    ((keywordp family)
     ;; the generic families that Chrome knows on this platform; the others
     ;; (ui-monospace, cursive ...) name no font, so the next family is tried
     (let ((name (case family
                   (:serif "serif")
                   ((:sans-serif :system-ui) "sans-serif")
                   (:monospace "monospace")
                   (:emoji "emoji")
                   (:standard (default-family))
                   (t nil))))
       (and name (match-with-style name weight italic))))
    (t
     (let* ((lower (ascii-downcase family))
            (name (or (cdr (assoc lower *family-aliases* :test #'string=)) family))
            (match (match-with-style name weight italic))
            (found (ascii-downcase (first match)))
            (wanted (ascii-downcase name)))
       (and (or (string= found wanted)
                (member found (cdr (assoc wanted *metric-compatible* :test #'string=))
                        :test #'string=))
            match)))))

;;; ---- faces and glyphs

(defstruct face
  pointer                    ; FT_Face
  file
  (units-per-em 1000)
  (scalable t)
  ;; of a web font: size-adjust, the weights of its @font-face, and the
  ;; axes of a variable font: a list of (tag min default max), tags as
  ;; strings ("wght")
  (size-adjust 1d0 :type double-float)
  (weight-min 1) (weight-max 1000)
  (stretch nil)              ; its font-stretch, (min . max); NIL: none given
  (axes '())
  (coords nil)               ; the design coordinates set on the FT_Face last
  (glyph-cache (make-hash-table)))    ; (glyph-index . size-key) is packed in the key

(defun face-variation-axes (pointer)
  "The axes of the variable font of the FT_Face POINTER: a list of (tag
min default max), or NIL when it is not one."
  (when (logtest (cffi:mem-ref pointer :long 16) 256)      ; FT_FACE_FLAG_MULTIPLE_MASTERS
    (cffi:with-foreign-object (master :pointer)
      (when (zerop (%ft-get-mm-var pointer master))
        (let ((mm (cffi:mem-ref master :pointer)))
          (unwind-protect
               ;; FT_MM_Var: num_axis, num_designs, num_namedstyles, axis;
               ;; FT_Var_Axis: name, minimum, def, maximum (16.16), tag, strid
               (let ((count (cffi:mem-ref mm :uint 0))
                     (axis (cffi:mem-ref mm :pointer 16)))
                 (loop for i from 0 below count
                       collect (let ((base (* i 48)))
                                 (flet ((fixed (offset)
                                          (/ (cffi:mem-ref axis :long (+ base offset)) 65536d0)))
                                   (list (let ((tag (cffi:mem-ref axis :ulong (+ base 32))))
                                           (coerce (loop for shift from 24 downto 0 by 8
                                                         collect (code-char
                                                                  (logand (ash tag (- shift)) 255)))
                                                   'string))
                                         (fixed 8) (fixed 16) (fixed 24))))))
            (%ft-done-mm-var (ft-library) mm)))))))

(defun face-variation-coords (face size weight &optional variations (stretch 100))
  "The design coordinates for FACE (a variable web font) at SIZE px,
WEIGHT and STRETCH (font-stretch, a percentage), as Chrome sets them: wght
the weight (within the weights of the @font-face), wdth the stretch
(within the font-stretch of the @font-face; with none, the default for
100%), opsz the size (font-optical-sizing: auto), the others their
default; VARIATIONS (a list of (tag . value), the last of a tag winning, a
value of NIL the default) before these.  NIL when FACE is not a variable
font."
  (and (face-axes face)
       (mapcar (lambda (axis)
                 (destructuring-bind (tag min default max) axis
                   (flet ((clamp (value) (max min (min max (coerce value 'double-float)))))
                     (let ((given (find tag variations :key #'car :test #'string= :from-end t)))
                      (cond (given (if (cdr given) (clamp (cdr given)) default))
                           ((and (string= tag "wght") weight)
                            (clamp (max (face-weight-min face)
                                        (min (face-weight-max face) weight))))
                           ((and (string= tag "wdth") (face-stretch face))
                            (clamp (max (car (face-stretch face))
                                        (min (cdr (face-stretch face)) stretch))))
                           ((and (string= tag "wdth") (/= stretch 100)) (clamp stretch))
                           ((string= tag "opsz") (clamp size))
                           (t default))))))
               (face-axes face))))

(defvar *faces* (make-hash-table :test 'equal) "(file . index) -> FACE")

(defun open-face (file index)
  (let ((key (cons file index)))
    (or (gethash key *faces*)
        (setf (gethash key *faces*)
              (cffi:with-foreign-object (face :pointer)
                (if (zerop (%ft-new-face (ft-library) file index face))
                    (let* ((pointer (cffi:mem-ref face :pointer))
                           (flags (cffi:mem-ref pointer :long 16)))
                      (make-face :pointer pointer :file file
                                 :units-per-em (max 1 (cffi:mem-ref pointer :uint16 136))
                                 :scalable (logtest flags 1)))
                    :missing))))))

(defstruct glyph
  (advance 0d0 :type double-float)
  ;; the bitmap, rendered on demand
  (rendered nil)
  (width 0 :type fixnum) (rows 0 :type fixnum)
  (left 0 :type fixnum) (top 0 :type fixnum)
  (coverage nil)             ; (simple-array (unsigned-byte 8)): width*rows alpha values
  (color nil))               ; true: COVERAGE holds BGRA pixels (color emoji)

(defstruct sized-face
  face
  (hb-font nil)
  (oblique nil)              ; slant the glyphs: the face has no italic
  (embolden nil)             ; thicken the glyphs: the face has no bold
  (size 16d0 :type double-float)
  (coords nil)                        ; of a variable font: its design coordinates
  (ranges nil)                        ; of a web font: its unicode-range (NIL: all)
  (scale 1d0 :type double-float)      ; for bitmap strikes: wanted size / strike size
  (glyphs (make-hash-table)))         ; glyph index -> GLYPH

(defun set-face-size (sized)
  (let* ((face (sized-face-face sized)) (pointer (face-pointer face))
         (coords (sized-face-coords sized)))
    (when (and coords (not (equal coords (face-coords face))))
      (let ((count (length coords)))
        (cffi:with-foreign-object (array :long count)
          (loop for value in coords
                for i from 0
                do (setf (cffi:mem-aref array :long i) (round (* value 65536))))
          (%ft-set-var-design-coordinates pointer count array)))
      (setf (face-coords face) coords))
    (if (face-scalable face)
        (%ft-set-char-size pointer 0 (round (* (sized-face-size sized) 64)) 72 72)
        (%ft-select-size pointer 0))))

(defun make-sized (face size &optional weight italic variations (stretch 100))
  (let* ((flags (cffi:mem-ref (face-pointer face) :long 24))    ; style_flags
         ;; (size-adjust scales the glyphs and the metrics of a web font)
         (size (* size (face-size-adjust face)))
         (coords (face-variation-coords face size weight variations stretch))
         (sized (make-sized-face :face face :size size :coords coords
                                 :oblique (and italic (not (logtest flags 1)))
                                 :embolden (and weight (>= weight 600)
                                                (not (logtest flags 2))
                                                ;; (a variable font draws the weight)
                                                (not (loop for value in coords
                                                           for axis in (face-axes face)
                                                           thereis (and (string= (first axis) "wght")
                                                                        (>= value 600))))
                                                (face-regular-weight-p face)))))
    (unless (face-scalable face)
      ;; a bitmap font (color emoji): one strike, scaled when drawn
      (let* ((pointer (face-pointer face))
             (sizes (cffi:mem-ref pointer :pointer 64))
             ;; (FT_Bitmap_Size: its y_ppem, 26.6 fixed point; the
             ;; advances and the images are of that many px per em)
             (strike (if (cffi:null-pointer-p sizes) 0 (/ (cffi:mem-ref sizes :long 24) 64d0))))
        (setf (sized-face-scale sized) (if (plusp strike) (/ size strike) 1d0))))
    sized))

(defun face-regular-weight-p (face)
  "True when the OS/2 table says the face is of normal weight or lighter."
  (let ((os2 (%ft-get-sfnt-table (face-pointer face) 2)))
    (or (cffi:null-pointer-p os2)
        (<= (cffi:mem-ref os2 :uint16 4) 500))))

(defun sized-glyph (sized index)
  "The GLYPH (advance only, until it is rendered) for glyph INDEX."
  (or (gethash index (sized-face-glyphs sized))
      (setf (gethash index (sized-face-glyphs sized))
            (let* ((face (sized-face-face sized)) (pointer (face-pointer face)))
              (set-face-size sized)
              (if (zerop (%ft-load-glyph pointer index
                                         (if (face-scalable face)
                                             +ft-load-no-hinting+
                                             +ft-load-color+)))
                  (let ((slot (cffi:mem-ref pointer :pointer 152)))
                    (make-glyph :advance (if (face-scalable face)
                                             ;; the unhinted advance, 16.16 fixed point
                                             (/ (cffi:mem-ref slot :long 112) 65536d0)
                                             ;; (whole px, as Chrome's)
                                             (fround (* (sized-face-scale sized)
                                                        (/ (cffi:mem-ref slot :long 128)
                                                           64d0))))))
                  (make-glyph))))))

(defun render-glyph (sized index)
  "The GLYPH for INDEX with its bitmap."
  (let ((glyph (sized-glyph sized index)))
    (unless (glyph-rendered glyph)
      (setf (glyph-rendered glyph) t)
      (let* ((face (sized-face-face sized)) (pointer (face-pointer face)))
        (set-face-size sized)
        (when (and (zerop (%ft-load-glyph pointer index
                                          (if (face-scalable face)
                                              +ft-load-no-hinting+
                                              +ft-load-color+)))
                   (let ((slot (cffi:mem-ref pointer :pointer 152)))
                     (when (face-scalable face)
                       (when (sized-face-oblique sized) (%ft-oblique slot))
                       (when (sized-face-embolden sized) (%ft-embolden slot)))
                     (zerop (%ft-render-glyph slot 0))))
          (let* ((slot (cffi:mem-ref pointer :pointer 152))
                 (rows (cffi:mem-ref slot :uint 152))
                 (width (cffi:mem-ref slot :uint 156))
                 (pitch (cffi:mem-ref slot :int 160))
                 (buffer (cffi:mem-ref slot :pointer 168))
                 (mode (cffi:mem-ref slot :uint8 178)))
            (setf (glyph-width glyph) width
                  (glyph-rows glyph) rows
                  (glyph-left glyph) (cffi:mem-ref slot :int 192)
                  (glyph-top glyph) (cffi:mem-ref slot :int 196))
            (when (and (plusp rows) (plusp width) (not (cffi:null-pointer-p buffer)))
              (case mode
                (2                    ; FT_PIXEL_MODE_GRAY
                 (let ((coverage (make-octets (* width rows))))
                   (dotimes (y rows)
                     (dotimes (x width)
                       (setf (aref coverage (+ (* y width) x))
                             (cffi:mem-aref buffer :uint8 (+ (* y pitch) x)))))
                   (setf (glyph-coverage glyph) coverage)))
                (1                    ; FT_PIXEL_MODE_MONO
                 (let ((coverage (make-octets (* width rows))))
                   (dotimes (y rows)
                     (dotimes (x width)
                       (setf (aref coverage (+ (* y width) x))
                             (if (logbitp (- 7 (mod x 8))
                                          (cffi:mem-aref buffer :uint8 (+ (* y pitch) (floor x 8))))
                                 255 0))))
                   (setf (glyph-coverage glyph) coverage)))
                (7                    ; FT_PIXEL_MODE_BGRA
                 (let ((pixels (make-octets (* 4 width rows))))
                   (dotimes (y rows)
                     (dotimes (x (* 4 width))
                       (setf (aref pixels (+ (* y 4 width) x))
                             (cffi:mem-aref buffer :uint8 (+ (* y pitch) x)))))
                   (setf (glyph-coverage glyph) pixels
                         (glyph-color glyph) t)))))))))
    glyph))

;;; ---- the outlines of glyphs, stroked (strokeText of <canvas>)

(cffi:defcfun ("FT_Get_Glyph" %ft-get-glyph) :int (slot :pointer) (glyph :pointer))
(cffi:defcfun ("FT_Done_Glyph" %ft-done-glyph) :void (glyph :pointer))
(cffi:defcfun ("FT_Glyph_Stroke" %ft-glyph-stroke) :int
  (pglyph :pointer) (stroker :pointer) (destroy :uchar))
(cffi:defcfun ("FT_Glyph_To_Bitmap" %ft-glyph-to-bitmap) :int
  (pglyph :pointer) (mode :int) (origin :pointer) (destroy :uchar))
(cffi:defcfun ("FT_Stroker_New" %ft-stroker-new) :int (library :pointer) (stroker :pointer))
(cffi:defcfun ("FT_Stroker_Set" %ft-stroker-set) :void
  (stroker :pointer) (radius :long) (cap :int) (join :int) (miter-limit :long))
(cffi:defcfun ("FT_Stroker_Done" %ft-stroker-done) :void (stroker :pointer))

(defun stroked-glyph (sized index line-width join miter-limit)
  "The outline of glyph INDEX stroked LINE-WIDTH px wide (JOIN: :miter,
:round, :bevel) as (values coverage width rows left top), or NIL (a
bitmap face, an error)."
  (let* ((face (sized-face-face sized)) (pointer (face-pointer face)))
    (when (face-scalable face)
      (set-face-size sized)
      (when (zerop (%ft-load-glyph pointer index +ft-load-no-hinting+))
        (let ((slot (cffi:mem-ref pointer :pointer 152)))
          (when (sized-face-oblique sized) (%ft-oblique slot))
          (when (sized-face-embolden sized) (%ft-embolden slot))
          (cffi:with-foreign-objects ((pglyph :pointer) (pstroker :pointer))
            (when (and (zerop (%ft-get-glyph slot pglyph))
                       (zerop (%ft-stroker-new (ft-library) pstroker)))
              (let ((stroker (cffi:mem-ref pstroker :pointer)))
                (unwind-protect
                     (progn
                       (%ft-stroker-set stroker (round (* 32 line-width)) 0 ; butt
                                        (case join (:round 0) (:bevel 1) (t 3)) ; miter: fixed
                                        (round (* 65536 (max 1 miter-limit))))
                       (when (and (zerop (%ft-glyph-stroke pglyph stroker 1))
                                  (zerop (%ft-glyph-to-bitmap pglyph 0 (cffi:null-pointer) 1)))
                         ;; an FT_BitmapGlyph: left, top and its FT_Bitmap
                         (let* ((glyph (cffi:mem-ref pglyph :pointer))
                                (rows (cffi:mem-ref glyph :uint 48))
                                (width (cffi:mem-ref glyph :uint 52))
                                (pitch (cffi:mem-ref glyph :int 56))
                                (buffer (cffi:mem-ref glyph :pointer 64))
                                (mode (cffi:mem-ref glyph :uint8 74))
                                (coverage (make-octets (* width rows))))
                           (unwind-protect
                                (when (and (= mode 2) (not (cffi:null-pointer-p buffer)))
                                  (dotimes (y rows)
                                    (dotimes (x width)
                                      (setf (aref coverage (+ (* y width) x))
                                            (cffi:mem-aref buffer :uint8 (+ (* y pitch) x)))))
                                  (values coverage width rows
                                          (cffi:mem-ref glyph :int 40)
                                          (cffi:mem-ref glyph :int 44)))
                             (%ft-done-glyph glyph)))))
                  (%ft-stroker-done stroker))))))))))

;;; ---- fonts

(defstruct font-data
  (faces '())                ; list of SIZED-FACE: the first matching family, then fallbacks
  ;; the faces of the families in order (web fonts with a unicode-range
  ;; that come before the first available font, and those of its family)
  (ordered '())
  (chars (make-hash-table))  ; char code -> (sized-face . glyph-index), or :missing
  (shapes (make-hash-table :test 'equal))   ; string -> its SHAPED glyphs
  weight italic
  ;; the OpenType features (font-feature-settings): a list of (tag . value)
  (features '())
  ;; the variation axes to set (font-variation-settings ...): see
  ;; FACE-VARIATION-COORDS
  (variations '()))

(defvar *fonts* (make-hash-table :test 'equal))

(defvar *fonts-by-families* (make-hash-table :test 'eq)
  "A cache in front of *FONTS*: the list of families (the same list for
the styles that inherit or share it) -> a list of
#(size weight italic features variations stretch font).")

(defun table-short (table offset)
  (cffi:mem-ref table :int16 offset))

(defun face-vertical-metrics (face size)
  "Ascent, descent and line gap of FACE at SIZE px, unrounded."
  (let ((pointer (face-pointer face))
        (upm (face-units-per-em face)))
    (if (not (face-scalable face))
        (values (* size 0.95d0) (* size 0.25d0) 0d0)
        (let ((os2 (%ft-get-sfnt-table pointer 2))
              (hhea (%ft-get-sfnt-table pointer 3))
              (scale (/ size upm)))
          (cond
            ((and (not (cffi:null-pointer-p os2))
                  (logbitp 7 (cffi:mem-ref os2 :uint16 84)))      ; USE_TYPO_METRICS
             (values (* scale (table-short os2 90)) (* scale (- (table-short os2 92)))
                     (* scale (table-short os2 94))))
            ((and (not (cffi:null-pointer-p hhea))
                  (or (/= 0 (table-short hhea 8)) (/= 0 (table-short hhea 10))))
             (if (face-axes face)
                 ;; (a variable font: FreeType moves the ascender and the
                 ;; descender of the face that hhea gave by the MVAR deltas
                 ;; of the typo values, as Chrome does)
                 (let ((ascender (cffi:mem-ref pointer :int16 138))
                       (descender (cffi:mem-ref pointer :int16 140)))
                   (values (* scale ascender) (* scale (- descender))
                           (* scale (- (cffi:mem-ref pointer :int16 142) ascender (- descender)))))
                 (values (* scale (table-short hhea 8)) (* scale (- (table-short hhea 10)))
                         (* scale (table-short hhea 12)))))
            (t
             (values (* scale (cffi:mem-ref pointer :int16 138))
                     (* scale (- (cffi:mem-ref pointer :int16 140)))
                     0d0)))))))

;;; Web fonts: faces made from font files that pages bring (@font-face).

(defvar *web-fonts* (make-hash-table :test 'equal)
  "Lowercase family -> list of (weight-min weight-max italic face ranges
stretch), in the order of the @font-face rules.")

(cffi:defcfun ("FT_New_Memory_Face" %ft-new-memory-face) :int
  (library :pointer) (base :pointer) (size :long) (index :long) (face :pointer))

(defun register-web-font (family octets weight-min weight-max italic
                          &optional ranges (size-adjust 1) weight-auto stretch)
  "Make the font file in OCTETS (TrueType, OpenType, WOFF, WOFF2) the
font of FAMILY for the weights WEIGHT-MIN..WEIGHT-MAX and the characters
of RANGES (a list of (low . high) code points; NIL: all), its glyphs and
metrics scaled by SIZE-ADJUST.  WEIGHT-AUTO: the @font-face has no
font-weight (the wght axis of a variable font takes any weight).
STRETCH: the font-stretch of the @font-face, (min . max) percentages, or
NIL when it has none (it is matched as 100%, and the wdth axis of a
variable font takes any stretch).  True when the file could be used."
  (let ((memory (cffi:foreign-alloc :uint8 :count (length octets))))   ; kept: the face uses it
    (dotimes (i (length octets))
      (setf (cffi:mem-aref memory :uint8 i) (aref octets i)))
    (cffi:with-foreign-object (face :pointer)
      (cond
        ((zerop (%ft-new-memory-face (ft-library) memory (length octets) 0 face))
         (let* ((pointer (cffi:mem-ref face :pointer))
                (flags (cffi:mem-ref pointer :long 16))
                (made (make-face :pointer pointer :file (concat "web font " family)
                                 :units-per-em (max 1 (cffi:mem-ref pointer :uint16 136))
                                 :scalable (logtest flags 1)
                                 :size-adjust (coerce size-adjust 'double-float)
                                 :weight-min (if weight-auto 1 weight-min)
                                 :weight-max (if weight-auto 1000 weight-max)
                                 :stretch stretch
                                 :axes (face-variation-axes pointer))))
           (setf (gethash (ascii-downcase family) *web-fonts*)
                 (append (gethash (ascii-downcase family) *web-fonts*)
                         (list (list weight-min weight-max (and italic t) made ranges
                                     stretch))))
           ;; fonts opened before may have used another face for this family
           (clrhash *fonts*)
           (clrhash *fonts-by-families*)
           t))
        (t (cffi:foreign-free memory) nil)))))

(defun web-font-faces (family weight italic &optional (stretch 100))
  "The registered faces of the family (a string) that match STRETCH, then
WEIGHT and ITALIC best, in order: a list of (face . ranges).  (A face
without font-stretch is matched as 100%.)"
  (let ((entries (gethash (ascii-downcase family) *web-fonts*))
        (best-stretch nil) (best '()) (best-score nil))
    (dolist (entry entries)
      (let ((score (font-stretch-score (or (sixth entry) '(100 . 100)) stretch)))
        (when (or (null best-stretch) (< score best-stretch))
          (setf best-stretch score))))
    (dolist (entry entries (nreverse best))
      (destructuring-bind (min max face-italic face ranges range) entry
        (when (= (font-stretch-score (or range '(100 . 100)) stretch) best-stretch)
          (let ((score (+ (cond ((<= min weight max) 0)
                                ((< weight min) (- min weight))
                                (t (- weight max)))
                          (if (eq face-italic (and italic t)) 0 2000))))
            (cond ((or (null best-score) (< score best-score))
                   (setf best (list (cons face ranges)) best-score score))
                  ((= score best-score)
                   (push (cons face ranges) best)))))))))

(defun ranges-have-p (ranges code)
  (or (null ranges)
      (dolist (range ranges nil)
        (when (<= (car range) code (cdr range)) (return t)))))

(defun font-family-faces (families weight italic &optional (stretch 100))
  "The faces for the computed font-family FAMILIES: the first available
face (the first whose unicode-range has the space), and the list of
(face . ranges) to look characters up in, in order: the faces of web fonts
before it, its own and those of its family."
  (let ((ordered '()))
    (dolist (family families)
      (let ((web (and (stringp family) (web-font-faces family weight italic stretch))))
        (if web
            (progn
              (setf ordered (append ordered web))
              (let ((first (find-if (lambda (entry) (ranges-have-p (cdr entry) 32)) web)))
                (when first
                  (return-from font-family-faces (values (car first) ordered)))))
            (let ((m (resolve-family family weight italic)))
              (when m
                (let ((face (open-face (second m) (third m))))
                  (unless (eq face :missing)
                    (return-from font-family-faces
                      (values face (append ordered (list (cons face nil))))))))))))
    (let* ((m (match-with-style (default-family) weight italic))
           (face (open-face (second m) (third m))))
      (values face (append ordered (list (cons face nil)))))))

(defun open-font (families size weight italic &optional features variations (stretch 100))
  "The FONT for the computed font-family FAMILIES at SIZE px.  FEATURES:
OpenType features to apply, a list of (tag . value) (font-feature-settings).
VARIATIONS: the axes of variable fonts to set, a list of (tag . value), the
last of a tag winning; a value of NIL is the default of the axis.
STRETCH: the font-stretch, a percentage (it chooses among the faces of a
web font and sets the wdth axis)."
  (let ((size (coerce size 'double-float)))
    (or (loop for entry in (gethash families *fonts-by-families*)
              when (and (eql (svref entry 0) size) (eql (svref entry 1) weight)
                        (eq (svref entry 2) italic) (equal (svref entry 3) features)
                        (equal (svref entry 4) variations) (eql (svref entry 5) stretch))
                return (svref entry 6))
        (let ((font (open-font-1 families size weight italic features variations stretch))
              (entries (gethash families *fonts-by-families*)))
          ;; (a few sizes of a family: not those of an animated font-size)
          (when (< (length entries) 32)
            (setf (gethash families *fonts-by-families*)
                  (cons (vector size weight italic features variations stretch font) entries)))
          font))))

(defun open-font-1 (families size weight italic features variations stretch)
  (let ((key (if (or features variations (/= stretch 100))
                 (list families size weight italic features variations stretch)
                 (list families size weight italic))))
    (or (gethash key *fonts*)
        (setf (gethash key *fonts*)
              (multiple-value-bind (match entries) (font-family-faces families weight italic stretch)
               (let* ((ordered (mapcar (lambda (entry)
                                         (let ((sized (make-sized (car entry) size weight
                                                                  italic variations stretch)))
                                           (setf (sized-face-ranges sized) (cdr entry))
                                           sized))
                                       entries))
                      (sized (or (find match ordered :key #'sized-face-face)
                                 (make-sized match size weight italic variations
                                             stretch)))
                      (data (make-font-data :faces (list sized)
                                            :ordered (and (rest ordered) ordered)
                                            :weight weight :italic italic
                                            :features features :variations variations))
                     (font (make-font :key key :families families :size size :weight weight
                                      :italic italic :data data)))
                ;; (a variable font: its metrics at the coordinates, by MVAR)
                (set-face-size sized)
                (multiple-value-bind (ascent descent gap)
                    ;; (the size of the face: with the size-adjust of a web font)
                    (face-vertical-metrics match (sized-face-size sized))
                  (setf (font-ascent font) (fround ascent)
                        (font-descent font) (fround descent)
                        (font-line-gap font) (fround gap)))
                (let* ((pointer (face-pointer match))
                       (os2 (%ft-get-sfnt-table pointer 2))
                       (size (sized-face-size sized))
                       (scale (/ size (face-units-per-em match))))
                  (setf (font-x-height font)
                        (if (and (not (cffi:null-pointer-p os2))
                                 (>= (cffi:mem-ref os2 :uint16 0) 2)
                                 (plusp (table-short os2 120)))
                            (* scale (table-short os2 120))
                            (* size 0.5d0)))
                  (setf (font-cap-height font)
                        (if (and (not (cffi:null-pointer-p os2))
                                 (>= (cffi:mem-ref os2 :uint16 0) 2)
                                 (plusp (table-short os2 122)))
                            (* scale (table-short os2 122))
                            (* size 0.7d0)))
                  (setf (font-underline-offset font)
                        (max 1d0 (fround (* scale (- (cffi:mem-ref pointer :int16 148)))))
                        (font-underline-thickness font)
                        (max 1d0 (fround (* scale (cffi:mem-ref pointer :int16 150))))))
                (setf (font-space-width font) (char-width font #\Space))
                font))))))

(defun fallback-face-for (font code &optional color)
  "A SIZED-FACE with a glyph for the character CODE that is not among the
faces of FONT yet; NIL when fontconfig knows none.  With COLOR, a color
(emoji) font is asked for."
  (let* ((data (font-data font))
         (match (fc-match (format nil ":charset=~X:weight=~D:slant=~D~A" code
                                  (fc-weight (font-data-weight data))
                                  (if (font-data-italic data) 100 0)
                                  (if color ":color=true" ""))))
         (face (and (plusp (length (second match)))
                    (open-face (second match) (third match)))))
    (and face (not (eq face :missing))
         (plusp (%ft-get-char-index (face-pointer face) code))
         (or (find face (font-data-faces data) :key #'sized-face-face)
             (let ((sized (make-sized face (font-size font) (font-data-weight data)
                                      (font-data-italic data) (font-data-variations data))))
               (setf (font-data-faces data) (append (font-data-faces data) (list sized)))
               sized)))))

(defun font-char (font code)
  "The (sized-face . glyph-index) that draws the character CODE in FONT."
  (let* ((data (font-data font))
         (entry (gethash code (font-data-chars data))))
    (cond ((null entry)
           (setf entry
                 (or (dolist (sized (font-data-ordered data) nil)
                       ;; the faces of the families, each for its unicode-range
                       (when (ranges-have-p (sized-face-ranges sized) code)
                         (let ((index (%ft-get-char-index (face-pointer (sized-face-face sized))
                                                          code)))
                           (when (plusp index) (return (cons sized index))))))
                     (dolist (sized (font-data-faces data) nil)
                       ;; (not a color emoji face that was added for an
                       ;; emoji: characters that are text by default, such
                       ;; as U+2764, are drawn with a text font.  The face
                       ;; of the family asked for is kept.)
                       (let ((index (if (and (color-face-p sized)
                                             (not (eq sized (first (font-data-faces data)))))
                                        0
                                        (%ft-get-char-index
                                         (face-pointer (sized-face-face sized)) code))))
                         (when (plusp index) (return (cons sized index)))))
                     (and (>= code 32)
                          (let ((sized (fallback-face-for font code)))
                            (and sized
                                 (cons sized
                                       (%ft-get-char-index
                                        (face-pointer (sized-face-face sized)) code)))))
                     ;; no font has it: the first face's glyph 0 (missing glyph)
                     (cons (first (font-data-faces data)) 0)))
           (setf (gethash code (font-data-chars data)) entry)))
    entry))

(defun emoji-char (font code)
  "The (sized-face . glyph-index) of a color emoji font for CODE, or NIL."
  (let* ((data (font-data font))
         (key (- -1 code))               ; (negative keys: emoji presentation)
         (entry (gethash key (font-data-chars data))))
    (when (null entry)
      (setf entry
            (let ((sized (fallback-face-for font code t)))
              (if (and sized (not (face-scalable (sized-face-face sized))))
                  (cons sized (%ft-get-char-index (face-pointer (sized-face-face sized)) code))
                  :none)))
      (setf (gethash key (font-data-chars data)) entry))
    (and (consp entry) entry)))

(defun color-face-p (sized)
  "True when SIZED is a color bitmap face (emoji)."
  (not (face-scalable (sized-face-face sized))))

(defun presented-char (font string i end)
  "The (sized-face . glyph-index) for the character at I of STRING: emoji
(followed by U+FE0F, or of the pictograph blocks) come from a color font,
and so do keycaps (a digit, # or * followed by U+FE0F U+20E3)."
  (let ((code (char-code (char string i)))
        (next (if (< (1+ i) end) (char-code (char string (1+ i))) 0)))
    (or (and (if (< code #x80)
                 (and (or (digit-char-p (code-char code)) (= code 35) (= code 42))
                      (or (= next #x20E3)
                          (and (= next #xFE0F) (< (+ i 2) end)
                               (= (char-code (char string (+ i 2))) #x20E3))))
                 (or (>= code #x1F000) (= next #xFE0F)))
             (emoji-char font code))
        (font-char font code))))

(declaim (inline emoji-continuation-code-p))
(defun emoji-continuation-code-p (code)
  "True for the code points that continue an emoji sequence: ZWJ, the
variation selectors, the keycap mark, skin tones and tags."
  (or (= code #x200D) (<= #xFE00 code #xFE0F) (= code #x20E3)
      (<= #x1F3FB code #x1F3FF) (<= #xE0020 code #xE007F)))

(declaim (inline zero-width-code-p))
(defun zero-width-code-p (code)
  (or (< code 32) (= code #x200B) (= code #x200C) (= code #x200D) (= code #x2060)
      (= code #xFEFF) (= code #xAD) (<= #xFE00 code #xFE0F) (<= #x200E code #x200F)
      (<= #x202A code #x202E) (<= #x2066 code #x2069)))

;;; ---- shaping with HarfBuzz
;;;
;;; Text is cut into runs of one face each; HarfBuzz gives the glyphs and
;;; their advances (kerning, ligatures), as Chrome's text does.

(cffi:define-foreign-library libharfbuzz
  (:darwin (:or "/opt/homebrew/lib/libharfbuzz.0.dylib" "/usr/local/lib/libharfbuzz.0.dylib" "libharfbuzz.0.dylib"))
  (t (:or "libharfbuzz.so.0" "libharfbuzz.so")))

(defvar *harfbuzz* :unknown "True when HarfBuzz could be loaded.")

(defun harfbuzz-p ()
  (when (eq *harfbuzz* :unknown)
    (setf *harfbuzz* (and (not (getenv "CLAIRN_NO_HARFBUZZ"))
                          (handler-case (progn (cffi:use-foreign-library libharfbuzz) t)
                            (error () nil)))))
  *harfbuzz*)

(defvar *hb-buffer* nil)

(defun hb-buffer ()
  (or *hb-buffer*
      (setf *hb-buffer* (cffi:foreign-funcall "hb_buffer_create" :pointer))))

(defun sized-hb-font (sized)
  "The hb_font_t of SIZED: it works in font units (the scale is the units
per em), so advances are exact and are scaled to px here."
  (or (sized-face-hb-font sized)
      (let* ((face (sized-face-face sized))
             (hb-face (cffi:foreign-funcall "hb_ft_face_create_referenced"
                                            :pointer (face-pointer face) :pointer))
             (font (cffi:foreign-funcall "hb_font_create" :pointer hb-face :pointer))
             (upem (face-units-per-em face)))
        (cffi:foreign-funcall "hb_ot_font_set_funcs" :pointer font :void)
        (cffi:foreign-funcall "hb_font_set_scale" :pointer font :int upem :int upem :void)
        (let ((coords (sized-face-coords sized)))
          (when coords
            ;; hb_variation_t: tag (32-bit), value (float)
            (let ((count (length coords)))
              (cffi:with-foreign-object (array :uint32 (* 2 count))
                (loop for value in coords
                      for axis in (face-axes face)
                      for i from 0
                      do (setf (cffi:mem-aref array :uint32 (* 2 i)) (feature-tag (first axis))
                               (cffi:mem-aref array :float (1+ (* 2 i)))
                               (coerce value 'single-float)))
                (cffi:foreign-funcall "hb_font_set_variations" :pointer font :pointer array
                                                               :uint count :void)))))
        (setf (sized-face-hb-font sized) font))))

(defstruct (shaped (:constructor make-shaped (sized glyph advance x-offset y-offset)))
  sized
  (glyph 0 :type fixnum)
  (advance 0d0 :type double-float)
  (x-offset 0d0 :type double-float)
  (y-offset 0d0 :type double-float))

(defun feature-tag (name)
  "The HarfBuzz tag (a 32-bit number) of the feature NAME, four characters."
  (let ((tag 0))
    (dotimes (i 4 tag)
      (setf tag (+ (* tag 256)
                   (if (< i (length name)) (logand (char-code (char name i)) #xFF) 32))))))

(defun shape-run (sized codes &optional features)
  "Shape the code points CODES (a list) with the face SIZED: a list of
SHAPED.  FEATURES: OpenType features, a list of (tag . value)."
  (let ((face (sized-face-face sized)))
    (if (not (harfbuzz-p))
        (loop for code in codes
              unless (zero-width-code-p code)
                collect (let ((index (%ft-get-char-index (face-pointer face) code)))
                          (make-shaped sized index (glyph-advance (sized-glyph sized index))
                                       0d0 0d0)))
        (let ((buffer (hb-buffer))
              (font (sized-hb-font sized))
              (n (length codes))
              ;; font units to px, as FreeType scales them (Chrome's
              ;; advances): the scale is 16.16 fixed point, the result too
              (x-scale (round (* (round (* (sized-face-size sized) 64)) 65536)
                              (face-units-per-em face))))
          (cffi:foreign-funcall "hb_buffer_reset" :pointer buffer :void)
          (cffi:with-foreign-object (text :uint32 (max 1 n))
            (loop for code in codes
                  for i from 0
                  do (setf (cffi:mem-aref text :uint32 i) code))
            (cffi:foreign-funcall "hb_buffer_add_utf32" :pointer buffer :pointer text
                                                        :int n :uint 0 :int n :void))
          (cffi:foreign-funcall "hb_buffer_guess_segment_properties" :pointer buffer :void)
          (let ((count (length features)))
            ;; hb_feature_t: tag, value, start, end (all 32-bit)
            (cffi:with-foreign-object (array :uint32 (* 4 (max 1 count)))
              (loop for (tag . value) in features
                    for i from 0
                    do (setf (cffi:mem-aref array :uint32 (* 4 i)) (feature-tag tag)
                             (cffi:mem-aref array :uint32 (+ (* 4 i) 1)) value
                             (cffi:mem-aref array :uint32 (+ (* 4 i) 2)) 0
                             (cffi:mem-aref array :uint32 (+ (* 4 i) 3)) #xFFFFFFFF))
              (cffi:foreign-funcall "hb_shape" :pointer font :pointer buffer
                                               :pointer (if features array (cffi:null-pointer))
                                               :uint count :void)))
          (cffi:with-foreign-object (count :uint)
            (let ((infos (cffi:foreign-funcall "hb_buffer_get_glyph_infos"
                                               :pointer buffer :pointer count :pointer))
                  (positions (cffi:foreign-funcall "hb_buffer_get_glyph_positions"
                                                   :pointer buffer :pointer count :pointer))
                  (glyphs (cffi:mem-ref count :uint)))
              (loop for i from 0 below glyphs
                    collect (let ((index (cffi:mem-ref infos :uint32 (* i 20))))
                              (if (face-scalable face)
                                  (flet ((px (units)
                                           (/ (round (* units x-scale) 64) 65536d0)))
                                    (make-shaped
                                     sized index
                                     (px (cffi:mem-ref positions :int32 (* i 20)))
                                     (px (cffi:mem-ref positions :int32 (+ (* i 20) 8)))
                                     (px (cffi:mem-ref positions :int32 (+ (* i 20) 12)))))
                                  ;; a color bitmap face: HarfBuzz joins the
                                  ;; sequences (ZWJ, flags, skin tones) into
                                  ;; one glyph, whose advance is the strike's
                                  (make-shaped sized index
                                               (glyph-advance (sized-glyph sized index))
                                               0d0 0d0))))))))))

(defun shape-text (font string start end)
  "The glyphs of STRING[START,END) in FONT: a list of SHAPED (cached)."
  (declare (string string) (fixnum start end))
  (let* ((data (font-data font))
         ;; (a string that may still change, such as a buffer being filled,
         ;; must not become a key of the table)
         (key (if (and (simple-string-p string) (= start 0) (= end (length string)))
                  string
                  (coerce (subseq string start end) 'simple-string)))
         (table (font-data-shapes data)))
    (or (gethash key table)
        (progn
          (when (> (hash-table-count table) 20000) (clrhash table))
          (setf (gethash key table)
                (let ((result '()) (run '()) (run-face nil)
                      (joined nil))     ; after a ZWJ of an emoji sequence
                  (flet ((flush ()
                           (when run
                             (setf result (nconc result
                                                 (shape-run run-face (nreverse run)
                                                            (font-data-features data)))
                                   run '()))))
                    (loop for i from start below end
                          do (let ((code (char-code (char string i))))
                               (cond
                                 ;; an emoji sequence stays in its color
                                 ;; face, ZWJ and selectors included, so
                                 ;; that the font joins it into one glyph
                                 ((and run-face (color-face-p run-face)
                                       (or (emoji-continuation-code-p code)
                                           (and joined
                                                (plusp (%ft-get-char-index
                                                        (face-pointer (sized-face-face run-face))
                                                        code)))))
                                  (setf joined (= code #x200D))
                                  (push code run))
                                 ((zero-width-code-p code)
                                  (setf joined nil))
                                 (t
                                  (setf joined nil)
                                  (let ((sized (car (presented-char font string i end))))
                                    (unless (eq sized run-face)
                                      (flush)
                                      (setf run-face sized))
                                    (push code run))))))
                    (flush))
                  result))))))

(defun glyphs-differ-p (font other string)
  (and (mismatch (shape-text font string 0 (length string))
                 (shape-text other string 0 (length string))
                 :test (lambda (a b) (eql (shaped-glyph a) (shaped-glyph b))))
       t))

(defun char-width (font char)
  (let ((code (char-code char)))
    (cond
      ((zero-width-code-p code) 0d0)
      ((font-data-features (font-data font))
       ;; the features may change the advance (palt): shaped
       (let ((width 0d0))
         (dolist (g (shape-text font (string char) 0 1) width)
           (incf width (shaped-advance g)))))
      (t
       (let ((entry (or (and (>= code #x1F000) (emoji-char font code))   ; (as presented-char)
                        (font-char font code))))
         (glyph-advance (sized-glyph (car entry) (cdr entry))))))))

(defun text-width (font string &optional (start 0) (end (length string)))
  "The advance width in px of STRING[START,END) set in FONT."
  (declare (string string) (fixnum start end))
  (cond ((>= start end) 0d0)
        ((= (- end start) 1) (char-width font (char string start)))
        (t
         (let ((width 0d0))
           (declare (double-float width))
           (dolist (g (shape-text font string start end))
             (incf width (shaped-advance g)))
           width))))

(defparameter *families-without-average-width*
  '("American Typewriter" "Arial Hebrew" "Chalkboard" "Cochin" "Corsiva Hebrew" "Courier"
    "Euphemia UCAS" "Geneva" "Gill Sans" "Hei" "Helvetica" "Hoefler Text" "InaiMathi" "Kai"
    "Lucida Grande" "Marker Felt" "Monaco" "Mshtakan" "New Peninim MT" "Osaka" "Raanana"
    "STHeiti" "Symbol" "Times" "Apple Braille" "Apple LiGothic" "Apple LiSung"
    "Apple Symbols" "AppleGothic" "AppleMyungjo" "#GungSeo" "#HeadLineA" "#PCMyungjo"
    "#PilGi")
  "The families whose average character width a text field does not use
(Chrome's kFontFamiliesWithInvalidCharWidth, compared case-sensitively with
the first family that font-family names).")

(defun control-character-width (font)
  "The width of a character of FONT that the size of a text field counts
in: the average (OS/2 xAvgCharWidth, as rounded when that makes it larger),
or the width of \"0\" for fonts whose average is that of full-width
characters (CJK fonts) and the families that Chrome lists in
*families-without-average-width*.  The second value is true for the
average; the third, the scale of the font's units."
  (let* ((face (sized-face-face (first (font-data-faces (font-data font)))))
         (pointer (face-pointer face))
         (os2 (%ft-get-sfnt-table pointer 2))
         (scale (/ (font-size font) (face-units-per-em face)))
         (zero (char-width font #\0))
         (average (if (and (not (cffi:null-pointer-p os2))
                           (plusp (cffi:mem-ref os2 :int16 2)))
                      (* scale (cffi:mem-ref os2 :int16 2))
                      0d0)))
    (if (or (not (face-scalable face)) (zerop average)
            (and (plusp zero) (> average (* 1.7d0 zero)))
            (let ((family (first (font-families font))))
              (and (stringp family)
                   (member family *families-without-average-width* :test #'string=))))
        (values zero nil scale)
        (values (max average (fround average)) t scale))))

(defun text-control-width (font size)
  "The content width in px of a one-line text field that shows SIZE
characters of FONT, as Chrome sizes it: SIZE average characters
(CONTROL-CHARACTER-WIDTH) and the difference between the widest and the
average one (the head table's xMax - xMin, rounded), rounded up to a whole
px (Chrome's widths at each font size from 8 to 40px fit this).  Without
the average, SIZE times the width of \"0\"."
  (multiple-value-bind (average averagep scale) (control-character-width font)
    (if (not averagep)
        (fceiling (* size average))
        (let* ((pointer (face-pointer (sized-face-face
                                       (first (font-data-faces (font-data font))))))
               (widest (fround (* scale (- (cffi:mem-ref pointer :long 120)
                                           (cffi:mem-ref pointer :long 104))))))
          (fceiling (- (if (plusp widest)
                           (+ (* (1- size) average) widest)
                           (* size average))
                       1d-4))))))

(defun text-area-width (font cols)
  "The content width in px of a textarea of COLS columns of FONT, as
Chrome sizes it: COLS characters (CONTROL-CHARACTER-WIDTH), rounded up,
and the room of a scroll bar."
  (+ (fceiling (- (* cols (control-character-width font)) 1d-4)) 15d0))

(defun text-extent (font string &optional (start 0) (end (length string)))
  "How far the glyphs of STRING[START,END) reach above and below the
baseline: the largest ascent and descent of the faces that draw it (the
font's own, unless fallback faces are used)."
  (let ((ascent (font-ascent font)) (descent (font-descent font))
        (primary (first (font-data-faces (font-data font))))
        (seen '()))
    (dolist (shaped (shape-text font string start end))
      (let ((sized (shaped-sized shaped)))
        (unless (or (eq sized primary) (member sized seen))
          (push sized seen)
          (multiple-value-bind (a d) (face-vertical-metrics (sized-face-face sized)
                                                            (sized-face-size sized))
            (setf ascent (max ascent (fround a))
                  descent (max descent (fround d)))))))
    (values ascent descent)))
