;;;; Inline layout: the inline content of a block container is cut into
;;;; segments (unbreakable units), the segments are put on lines, and each
;;;; line is aligned.

(defpackage :clairn/layout/inline
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:box #:box-baseline #:box-border-bottom #:box-border-left
                #:box-border-right #:box-border-top #:box-children #:box-content-x #:box-content-y
                #:box-font #:box-fragments #:box-height #:box-kind #:box-lines #:box-margin-bottom
                #:box-margin-left #:box-margin-right #:box-margin-top #:box-node
                #:box-padding-bottom #:box-padding-left #:box-padding-right #:box-padding-top
                #:box-parent #:box-plist #:box-pseudo #:box-style #:box-text #:box-width #:box-x
                #:box-y #:copy-frag #:copy-line #:font-line-height #:frag #:frag-baseline
                #:frag-box #:frag-end #:frag-first-p #:frag-font #:frag-height #:frag-kind
                #:frag-last-p #:frag-level #:frag-start #:frag-text #:frag-trim #:frag-width
                #:frag-x #:frag-y #:inline-level-p #:line #:line-baseline #:line-fragments
                #:line-height #:line-width #:line-x #:line-y #:make-frag #:make-line #:sref
                #:style-font)
  (:import-from :clairn/layout/tree #:*quirks* #:anonymous-style #:control-input-type
                #:html-element-named #:listbox-rows #:make-box #:out-of-flow-p)
  (:import-from :clairn/layout/sizing #:*in-vertical-layout* #:cjk-char-p #:nested-root-p
                #:pair-kerning #:px #:resolve-edges #:vertical-style-p #:vertical-text-width)
  (:import-from :clairn/layout/intrinsic #:*inline-intrinsic-widths* #:*layout-ruby*
                #:outer-intrinsic-width)
  (:import-from :clairn/layout/block #:*inline-templates* #:*last-template* #:*layout-inline-content*
                #:*line-clamp* #:*verify-inline-templates* #:box-first-baseline #:clear-edges
                #:copy-float-context #:copy-text-template #:float-edges #:in-flow-block-p #:inline-content-state
                #:layout-block-level #:layout-float #:layout-independent #:make-text-template
                #:next-float-bottom #:note-positioned #:place-float #:plain-text-box
                #:shift-cell-contents #:tt-available #:tt-container-style #:tt-content-width
                #:tt-content-x #:tt-content-y #:tt-cx #:tt-font #:tt-height #:tt-line #:tt-quirks
                #:tt-usable)
  (:import-from :clairn/css #:+-webkit-line-clamp+ #:+direction+ #:+float+ #:+font-size+
                #:+font-variant-caps+ #:+hyphens+ #:+letter-spacing+ #:+line-break+ #:+line-height+
                #:+margin-top+ #:+overflow-wrap+ #:+overflow-x+ #:+text-align+ #:+text-autospace+
                #:+text-box-edge+ #:+text-box-trim+ #:+text-combine-upright+ #:+text-indent+
                #:+text-orientation+ #:+text-overflow+ #:+text-spacing-trim+ #:+text-transform+
                #:+text-wrap-mode+ #:+text-wrap-style+ #:+unicode-bidi+ #:+vertical-align+ #:+white-space+
                #:+word-break+ #:+word-spacing+ #:pct-p #:pct-value)
  (:import-from :clairn/bidi #:bidi-levels #:bidi-rtl-free-p #:bidi-visual-order)
  (:import-from :clairn/dom #:element-local-name #:element-p #:name-member #:text-data #:text-p)
  (:import-from :clairn/platform)
  (:export #:segment))
(in-package :clairn/layout/inline)

;;; A SEGMENT is something that is not broken across lines; a PART is a
;;; piece of it: a run of text of one text box, the start or end edge of an
;;; inline box, or an atomic inline box.

(defstruct (part (:constructor make-part (kind box &optional (start 0) (end 0) (width 0d0))))
  (kind :text :type keyword) ; :text :open :close :atomic
  box
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (width 0d0 :type double-float)
  ;; of a text part drawn with fallback fonts whose metrics differ: the
  ;; extent of its glyphs above and below the baseline
  (ascent nil)
  (descent nil)
  ;; of a fullwidth bracket or comma set half-width next to another one
  ;; (text-spacing-trim): :open (drawn half an em to the left) or :close;
  ;; :combine: of digits set across a vertical line in 1em
  ;; (text-combine-upright: digits)
  (trim nil)
  ;; of the hyphen shown where a line breaks at a soft hyphen: the string
  ;; drawn (START = END)
  (text nil)
  ;; of a text or atomic part: its bidi embedding level
  (level 0 :type fixnum)
  ;; of a text part: the space that text-autospace adds after it (between
  ;; an ideograph and a letter), which its width includes
  (autospace 0d0 :type double-float)
  ;; true when that space is between two characters of the same text: it
  ;; is dropped where a line breaks after the part
  (autospace-inner nil)
  ;; of a text part drawn in another font than its box's: the smaller font
  ;; of the lowercase letters in synthesized small capitals
  (font nil))

(declaim (inline text-part-font))
(defun text-part-font (part)
  "The font the text PART is measured and drawn with."
  (or (part-font part) (box-font (part-box part))))

(defstruct (segment (:conc-name seg-))
  (kind :word :type keyword) ; :word :space :break :float :positioned :block :marker
  (parts '())
  (width 0d0 :type double-float)
  (box nil)                  ; of :float :positioned :block
  (breakable t)              ; a line may end before this segment
  (wrap t)                   ; NIL in white-space: nowrap / pre
  (preserve nil)             ; a space that is kept at the ends of lines
  (splittable nil))          ; may be split anywhere when it does not fit:
                             ; T or :OVERFLOW (overflow-wrap) only when
                             ; the line has no other place to break, :FILL
                             ; (line-break: anywhere) filling the line

;;; ---- characters

(defun autospace-class (code)
  "For text-autospace: :IDEOGRAPH (Han, kana) or :LETTER (letters and
digits of the scripts that are not ideographic and not fullwidth), or NIL."
  (declare (fixnum code))
  (cond ((< code #x80)
         (and (or (<= 48 code 57) (<= 65 code 90) (<= 97 code 122)) :letter))
        ((or (<= #xC0 code #x24F) (<= #x370 code #x52F) (<= #x1E00 code #x1FFF))
         (and (/= code #xD7) (/= code #xF7) (/= code #x37E) (/= code #x387) :letter))
        ((or (<= #x3041 code #x309F)              ; hiragana
             (and (<= #x30A1 code #x30FF) (/= code #x30FB)) ; katakana but the middle dot
             (<= #x31F0 code #x31FF)
             (<= #x2E80 code #x2FDF)              ; radicals
             (= code #x3005) (= code #x3007)
             (<= #x3021 code #x3029) (<= #x3038 code #x303B)
             (<= #x3400 code #x4DBF) (<= #x4E00 code #x9FFF)
             (<= #xF900 code #xFAFF) (<= #x20000 code #x3FFFF))
         :ideograph)
        (t nil)))

(defparameter *no-break-before*
  "、。，．・：；？！゛゜ヽヾゝゞ々」』）〕］｝〉》】〙〗〟’”»…‥〜～)]}!?,.:;/%‰℃"
  "A line does not start with these.")

(defparameter *no-break-before-strict*
  "ーぁぃぅぇぉっゃゅょゎゕゖァィゥェォッャュョヮヵヶㇰㇱㇲㇳㇴㇵㇶㇷㇸㇹㇺㇻㇼㇽㇾㇿ"
  "With line-break: strict, a line does not start with these either (the
small kana and the prolonged sound mark: class CJ of UAX #14, which is
like an ideograph otherwise).")

(defparameter *no-break-after* "「『（〔［｛〈《【〘〖〝‘“«([{$¥£＄￥"
  "A line does not end with these.")

(defparameter *trim-open* "「『（〔［｛〈《【〘〖〝"
  "Fullwidth opening punctuation, which is set half-width after another
fullwidth punctuation (text-spacing-trim: normal, as Chrome does).")

(defparameter *trim-close* "」』）〕］｝〉》】〙〗〟、。，．"
  "Fullwidth closing punctuation, which is set half-width before another.")

(defparameter *trim-before-open* "「『（〔［｛〈《【〘〖〝」』）〕］｝〉》】〙〗〟、。，．：；・　“‘"
  "The characters after which fullwidth opening punctuation is trimmed.")

(defparameter *trim-after-close* "」』）〕］｝〉》】〙〗〟、。，．：；・”’"
  "The characters before which fullwidth closing punctuation is trimmed.")

(defun punctuation-trim (font previous c next)
  "How the character C between PREVIOUS and NEXT (characters or NIL) is
set: :open or :close when it is fullwidth punctuation set half-width
next to other punctuation (text-spacing-trim: normal), else NIL."
  (let ((kind (cond ((and previous (find c *trim-open*) (find previous *trim-before-open*))
                     :open)
                    ((and next (find c *trim-close*) (find next *trim-after-close*))
                     :close)
                    (t nil))))
    ;; (only a glyph a full em wide: not a proportional one)
    (and kind
         (>= (clairn/platform:char-width font c) (* 0.9d0 (clairn/platform:font-size font)))
         kind)))

(defvar *fallback-extents* (make-hash-table :test 'eq)
  "font -> table: block of 256 character codes -> (ascent . descent) of
the text of that block drawn in the font, or :SAME when they are the
font's own.")

(defun fallback-extent (font string start end)
  "The ascent and descent of STRING[START,END) set in FONT when fonts of
other scripts draw some of it and reach further than FONT; else NIL.
(One character of each block of 256 codes is measured, once a font.)"
  (declare (string string) (fixnum start end))
  (let ((ascent nil) (descent nil) (table nil) (last-block -1))
    (declare (fixnum last-block))
    (loop for i from start below end
          do (let ((code (char-code (char string i))))
               (when (>= code #x250)
                 (let ((block (ash code -8)))
                   (unless (= block last-block)
                     (setf last-block block)
                     (unless table
                       (setf table (or (gethash font *fallback-extents*)
                                       (progn
                                         (when (> (hash-table-count *fallback-extents*) 500)
                                           (clrhash *fallback-extents*))
                                         (setf (gethash font *fallback-extents*)
                                               (make-hash-table))))))
                     (let ((entry (gethash block table)))
                       (unless entry
                         (setf entry
                               (multiple-value-bind (a d)
                                   (clairn/platform:text-extent font string i (1+ i))
                                 (if (and (<= a (clairn/platform:font-ascent font))
                                          (<= d (clairn/platform:font-descent font)))
                                     :same
                                     (cons a d))))
                         (setf (gethash block table) entry))
                       (when (consp entry)
                         (setf ascent (max (or ascent (clairn/platform:font-ascent font))
                                           (car entry))
                               descent (max (or descent (clairn/platform:font-descent font))
                                            (cdr entry))))))))))
    (values ascent descent)))

(defvar *hyphen-in-word* nil
  "True when the last character is a hyphen that follows a letter or a
digit other than an ideograph (\"2016-\", \"well-\"): a line may break
after it before a digit too, not after a minus sign (\" -1\") or an
ideograph (\"漢字-1\").")

(defvar *regional-odd* nil
  "True when the last character ends a run of an odd number of regional
indicators: it and the next one are one flag.")

(declaim (inline regional-indicator-p))
(defun regional-indicator-p (code)
  (declare (fixnum code))
  (<= #x1F1E6 code #x1F1FF))

(defun keep-all-letter-p (char)
  "True when CHAR is a letter or a digit for word-break: keep-all: the
letters and digits of every script, with the ideographs, kana, bopomofo,
hangul and their fullwidth and halfwidth forms (not the emoji, nor the
CJK punctuation and symbols)."
  (let ((code (char-code char)))
    (declare (fixnum code))
    (cond ((< code #x80) (ascii-alphanumeric-p char))
          ((< code #x1100) (alpha-char-p char))
          (t (or (<= #x1100 code #x11FF)       ; hangul jamo
                 (<= #x2E80 code #x2FDF)       ; radicals
                 (<= #x3005 code #x3007)       ; 々 〆 〇
                 (<= #x3041 code #x3096)       ; hiragana
                 (<= #x309D code #x309F)
                 (<= #x30A1 code #x30FA)       ; katakana
                 (<= #x30FC code #x30FF)
                 (<= #x3105 code #x312F)       ; bopomofo
                 (<= #x3131 code #x318E)       ; hangul compatibility jamo
                 (<= #x31A0 code #x31BF)
                 (<= #x31F0 code #x31FF)
                 (<= #x3400 code #x4DBF)       ; ideographs
                 (<= #x4E00 code #x9FFF)
                 (<= #xA960 code #xA97F)
                 (<= #xAC00 code #xD7FF)       ; hangul
                 (<= #xF900 code #xFAFF)
                 (<= #xFF10 code #xFF19)       ; fullwidth digits and letters
                 (<= #xFF21 code #xFF3A)
                 (<= #xFF41 code #xFF5A)
                 (<= #xFF66 code #xFFDC)       ; halfwidth kana and hangul
                 (<= #x20000 code #x3FFFF)
                 (and (< code #x2E80) (alpha-char-p char)))))))

(defun break-between-p (previous next word-break &optional strict)
  "True when a line may break between the characters PREVIOUS and NEXT
(neither is a space)."
  (let ((p (char-code previous)) (n (char-code next)))
    (cond ;; (the most pairs: letters and digits of ASCII)
          ((and (< p 128) (< n 128) (alphanumericp previous) (alphanumericp next)
                (not (eq word-break :break-all)))
           nil)
          ((= p #x200B) t)                        ; zero width space
          ((or (= p #xA0) (= n #xA0) (= n #x200B) (= p #x2060) (= n #x2060)) nil)
          ;; not inside an emoji sequence: after a ZWJ, before what
          ;; continues one (ZWJ, variation selectors, the keycap mark, skin
          ;; tones, tags), inside a flag (a pair of regional indicators:
          ;; a run of them breaks after every second one)
          ((or (= p #x200D) (= n #x200D) (<= #xFE00 n #xFE0F) (= n #x20E3)
               (<= #x1F3FB n #x1F3FF) (<= #xE0020 n #xE007F)
               (and *regional-odd* (regional-indicator-p p) (regional-indicator-p n)))
           nil)
          ((and (char= previous #\-) (char= next #\%)) t) ; (as Chrome)
          ((find next *no-break-before*) nil)
          ((and strict (find next *no-break-before-strict*)) nil)
          ((find previous *no-break-after*) nil)
          ((eq word-break :break-all) t)
          ((char= previous #\-)
           ;; after a hyphen (as Chrome, after any, and before another
           ;; hyphen too), but not before a currency sign, nor before a
           ;; digit after a minus sign or an ideograph
           (cond ((char= next #\$) nil)
                 ((char<= #\0 next #\9) *hyphen-in-word*)
                 (t t)))
          ;; not before a hyphen (UAX #14 LB21), after an ideograph too
          ((char= next #\-) nil)
          ((or (cjk-char-p p) (cjk-char-p n))
           ;; keep-all: as Chrome, ideographs, kana and hangul are letters
           ;; like the others, and no line breaks between letters or digits
           (not (and (eq word-break :keep-all)
                     (keep-all-letter-p previous) (keep-all-letter-p next))))
          ((and (= p #x2010)) t)
          ((or (= p #x2014) (= n #x2014)) t)      ; em dash
          ((= p #xAD) t)                          ; soft hyphen
          ((and (char= previous #\?) (ascii-alpha-p next)) t)
          (t nil))))

(defun transform-text (string transform)
  (case transform
    (:uppercase (string-upcase string)) ; unicode-case (text-transform)
    (:lowercase (string-downcase string)) ; unicode-case
    (:capitalize
     (let ((result (copy-seq string)) (start t))
       (dotimes (i (length result) result)
         (let ((c (char result i)))
           (cond ((alpha-char-p c)
                  (when start (setf (char result i) (char-upcase c))) ; unicode-case
                  (setf start nil))
                 ((or (ascii-whitespace-p c) (char= c (code-char #xA0))) (setf start t))
                 (t nil))))))
    (t string)))

;;; ---- collecting the segments

(defvar *measuring-only* nil
  "True while segments are collected for the intrinsic widths alone: the
boxes may be laid out already (a part laid out again is measured for the
box around it, RELAYOUT-PARTS), and keep their fragments.")
(defvar *segments* nil "The segments collected so far, newest first.")
(defvar *word-parts* nil "Parts of the word being collected, newest first.")
(defvar *word-has-text* nil)
(defvar *last-char* nil "The last text character collected, for break rules.")
(defvar *last-autospace* nil
  "The class (AUTOSPACE-CLASS) of the last text character collected, or
NIL.  (Whatever its text-autospace, as Chrome: only where a space would go
does the property count.)")
(defvar *autospace-box* nil
  "The text box of the last text character collected.")
(defvar *autospace-off* nil
  "True when the text-autospace of that box is not normal.")
(defvar *autospace-item* nil
  "The text box where the space of text-autospace was last decided (where
Chrome's applier of the spaces stands), or NIL before the first one.  The
space between two boxes goes at the end of the first when that is this
box, else at the start of the second.")
(defvar *after-space* nil
  "True when the last thing collected was a collapsible space (or nothing).")
(defvar *word-wrap* t)
(defvar *previous-text-depth* nil
  "How deeply the text collected last is nested in inline boxes, or NIL.")
(defvar *previous-text-wrap* t "Whether that text may wrap.")
(defvar *previous-content-box* nil
  "The text or atomic box collected last, or NIL.")

(defun style-wraps-p (style)
  (and (not (member (sref style +white-space+) '(:nowrap :pre)))
       (not (eq (sref style +text-wrap-mode+) :nowrap))))

(defun wrap-between-p (previous box default)
  "May a line break between the boxes PREVIOUS and BOX (text or atomic
inlines)?  The white-space of their nearest common ancestor decides.
DEFAULT when there is no PREVIOUS."
  (if (null previous)
      default
      (do ((b (box-parent box) (box-parent b)))
          ((null b) default)
        (when (do ((a (box-parent previous) (box-parent a)))
                  ((null a) nil)
                (when (eq a b) (return t)))
          (return (or (null (box-style b)) (style-wraps-p (box-style b))))))))
(defvar *word-splittable* nil)
(defvar *word-breakable* t)

(defun flush-word (&optional carry-opens)
  "End the word being collected.  CARRY-OPENS: a line may break here, in
front of text; the inline boxes that were entered since the last text
begin with that text, in the next word."
  (when *word-parts*
    (let ((carried '()))
      (when (and carry-opens *word-has-text*)
        (loop while (and *word-parts* (eq (part-kind (first *word-parts*)) :open))
              do (push (pop *word-parts*) carried)))
      (when *word-parts*
        (let ((parts (nreverse *word-parts*)) (width 0d0))
          (dolist (p parts) (incf width (part-width p)))
          (push (make-segment :kind :word :parts parts :width width
                              :breakable *word-breakable* :wrap *word-wrap*
                              :splittable *word-splittable*)
                *segments*)))
      ;; (CARRIED is oldest first; the parts are kept newest first)
      (setf *word-parts* (reverse carried) *word-has-text* nil *word-breakable* t))))

(defun inline-edge-widths (box cb-width)
  "Resolve the edges of the inline BOX; returns the widths of its start
and end edges (margin + border + padding)."
  (resolve-edges box cb-width)
  (let ((left (+ (box-margin-left box) (box-border-left box) (box-padding-left box)))
        (right (+ (box-margin-right box) (box-border-right box) (box-padding-right box))))
    ;; (a right-to-left box starts on the right)
    (if (eq (sref (box-style box) +direction+) :rtl)
        (values right left)
        (values left right))))

(defun following-char (box)
  "The first character of the text after the text BOX in its line, in the
text boxes after it (also inside inline boxes); NIL when another box
(an atomic inline, a line break) or nothing comes first."
  (flet ((first-char (top)
           ;; a character, :stop, or NIL when TOP has nothing (an explicit
           ;; stack: inline boxes may nest deeply)
           (let ((stack (list top)))
             (loop while stack
                   do (let ((b (pop stack)))
                        (case (box-kind b)
                          (:text (let ((text (box-text b)))
                                   (when (and text (plusp (length text)))
                                     (return (char text 0)))))
                          (:inline (setf stack (append (box-children b) stack)))
                          (t (return :stop))))))))
    (do ((b box (box-parent b)))
        ((or (null b) (null (box-parent b))
             (not (member (box-kind b) '(:text :inline))))
         nil)
      (dolist (sibling (cdr (member b (box-children (box-parent b)))))
        (let ((r (first-char sibling)))
          (when r
            (return-from following-char (and (characterp r) r))))))))

(defun collect-text (box)
  "Cut the text of the text BOX into parts and segments, collapsing
white space as its white-space property says."
  (let* ((style (box-style box))
         (white-space (sref style +white-space+))
         (collapse (member white-space '(:normal :nowrap :pre-line)))
         (preserve-newlines (member white-space '(:pre :pre-wrap :pre-line :break-spaces)))
         (wrap (and (not (member white-space '(:nowrap :pre)))
                    (not (eq (sref style +text-wrap-mode+) :nowrap))))
         (word-break (sref style +word-break+))
         (spacing-trim (sref style +text-spacing-trim+))
         (autospace (eq (sref style +text-autospace+) :normal))
         (autospace-skip nil)
         ;; hyphens: none: a soft hyphen is no place to break
         (soft-hyphens (not (eq (sref style +hyphens+) :none)))
         ;; T: may be split anywhere; :OVERFLOW: only when it does not
         ;; fit otherwise, which the min-content width does not count
         ;; (overflow-wrap: break-word); :FILL: line-break: anywhere, a
         ;; break opportunity between any two characters, so the line is
         ;; filled before the word is cut
         (anywhere (cond ((eq (sref style +line-break+) :anywhere) :fill)
                         ((or (eq (sref style +overflow-wrap+) :anywhere)
                              (member word-break '(:break-word :break-all)))
                          t)
                         ((eq (sref style +overflow-wrap+) :break-word) :overflow)
                         (t nil)))
         (raw (let ((node (box-node box)))
                (transform-text (if (and node (text-p node) (null (box-pseudo box)))
                                    (clairn/dom:text-data node)
                                    ;; the text given to the box (generated
                                    ;; content, the value of a form control):
                                    ;; BOX-TEXT becomes the text after
                                    ;; white-space processing below, and the
                                    ;; box may be laid out again (a flex item
                                    ;; measured, a partial layout), so the
                                    ;; given text is kept (else the line
                                    ;; breaks of a textarea went)
                                    (let ((plist (box-plist box)))
                                      (or (getf plist :source-text)
                                          (setf (getf (box-plist box) :source-text)
                                                (or (box-text box) "")))))
                                (sref style +text-transform+))))
         (font (style-font style))
         ;; font-variant-caps: small capitals, synthesized as Chrome does
         ;; for a font without them: the letters that are made uppercase
         ;; are drawn 0.7 times the size (all-small-caps: every letter)
         (caps (case (sref style +font-variant-caps+)
                 ((:small-caps :petite-caps) :small)
                 ((:all-small-caps :all-petite-caps) :all)
                 (t nil)))
         (small-font (and caps (style-font style 0.7d0)))
         ;; in a vertical line (VERTICAL.LISP): text-orientation: upright
         ;; advances each character 1em; text-combine-upright: all sets
         ;; the whole text in 1em
         ;; (sideways-rl, sideways-lr: every character turned, as on a
         ;; horizontal line)
         (sideways (eq (sref style +text-orientation+) :sideways))
         (vertical-advance
           (cond ((eq (sref style +text-combine-upright+) :vertical-all) :combine)
                 ((eq (sref style +text-orientation+) :vertical-upright)
                  (clairn/platform:font-size font))))
         ;; text-combine-upright: digits N in a vertical line: a run of at
         ;; most N ASCII digits is a part of its own, set in 1em
         (combine-digits (let ((v (sref style +text-combine-upright+)))
                           (and (consp v) (eq (car v) :vertical-digits) (cdr v))))
         (combine-end nil)              ; the end of the run of digits being combined
         (small nil)                    ; the current part is in SMALL-FONT
         (letter-spacing (px (sref style +letter-spacing+) 0d0))
         (word-spacing (px (sref style +word-spacing+) 0d0))
         (out (make-array (length raw) :element-type 'character :fill-pointer 0))
         (depth (let ((d 0))
                  (do ((b (box-parent box) (box-parent b)))
                      ((or (null b) (not (eq (box-kind b) :inline))) d)
                    (incf d))))
         (part-start 0)
         (n (length raw)))
    (declare (string raw) (fixnum n part-start))
    (setf (box-font box) font)
    (unless *measuring-only*
      (setf (box-fragments box) '()))
    (labels ((end-part (&optional next trim)
               ;; the characters of OUT from PART-START are one text part;
               ;; NEXT: the character that follows it in the same text;
               ;; TRIM: the part is one punctuation character set half-width
               (let ((end (length out))
                     (font (if small small-font font)))
                 (when (> end part-start)
                   (let ((width (cond
                                  ((eq trim :combine)
                                   (+ (clairn/platform:font-size font) letter-spacing))
                                  ((eq vertical-advance :combine)
                                   (/ (* (clairn/platform:font-size font) (- end part-start))
                                      (max 1 (length (string-trim " " raw)))))
                                  (vertical-advance
                                   ;; (a punctuation set half-width: half its em)
                                   (- (* (- end part-start) (+ vertical-advance letter-spacing))
                                      (if trim (* 0.5d0 vertical-advance) 0d0)))
                                  (t
                                   (+ (if (and *in-vertical-layout* (not sideways))
                                          (vertical-text-width font out part-start end)
                                          (clairn/platform:text-width font out part-start end))
                                   (* letter-spacing (- end part-start))
                                   ;; the font may kern the two characters
                                   ;; that the parts are split between (kana;
                                   ;; not down a vertical line)
                                   (if (and next (zerop letter-spacing) (not trim)
                                            (not (and *in-vertical-layout* (not sideways)
                                                      (or (cjk-char-p (char-code next))
                                                          (cjk-char-p
                                                           (char-code (char out (1- end))))))))
                                       (pair-kerning font (char out (1- end)) next)
                                       0d0)
                                   (if trim
                                       (* -0.5d0 (clairn/platform:char-width
                                                  font (char out part-start)))
                                       0d0)))))
                         (part nil))
                     (setf part (make-part :text box part-start end width))
                     (setf (part-trim part) trim)
                     (when small (setf (part-font part) small-font))
                     ;; text of other scripts may be drawn with fonts that
                     ;; are taller: with line-height normal the line grows
                     (when (and (eq (sref style +line-height+) :normal)
                                (not *primary-font-only*))
                       (multiple-value-bind (ascent descent)
                           (fallback-extent font out part-start end)
                         (when ascent
                           (setf (part-ascent part) ascent
                                 (part-descent part) descent))))
                     (push part *word-parts*)
                     ;; whether a line may end before the word is decided
                     ;; where the word starts
                     (unless *word-has-text*
                       (setf *word-wrap* (boundary-wrap)))
                     (note-text-context)
                     (setf *word-has-text* t
                           *word-splittable* anywhere))
                   (setf part-start end))))
             (add-autospace ()
               ;; to the newest text part (of this box or of the one before)
               (let ((part (find :text *word-parts* :key #'part-kind)))
                 (when part
                   (setf (part-autospace-inner part) (eq (part-box part) box))
                   (let ((space (/ (clairn/platform:font-size (box-font (part-box part))) 8)))
                     (incf (part-width part) space)
                     (incf (part-autospace part) space)))))
             (boundary-wrap ()
               ;; May a line break between the previous text and this box's?
               ;; The white-space of their common ancestor decides: that of
               ;; the box that is less deeply nested.
               (wrap-between-p *previous-content-box* box wrap))
             (note-text-context ()
               (setf *previous-text-depth* depth *previous-text-wrap* wrap
                     *previous-content-box* box))
             (emit-space (preserved)
               (end-part)
               (flush-word)
               (note-text-context)
               (vector-push-extend #\Space out)
               (let ((end (length out))
                     (width (+ (if (realp vertical-advance)
                                   vertical-advance
                                   (clairn/platform:font-space-width font))
                               letter-spacing word-spacing)))
                 (push (make-segment
                        :kind :space
                        :parts (list (make-part :text box (1- end) end width))
                        :width width
                        :wrap wrap :preserve preserved)
                       *segments*)
                 (setf part-start end)))
             (emit-break ()
               (end-part)
               (flush-word)
               (push (make-segment :kind :break :box box) *segments*)
               (setf *after-space* t *last-char* nil))
             (emit-tab ()
               (end-part)
               (flush-word)
               (vector-push-extend #\Space out)
               (let ((end (length out)))
                 (push (make-segment
                        :kind :tab
                        :parts (list (make-part :text box (1- end) end 0d0))
                        :width (* 8 (clairn/platform:font-space-width font))
                        :wrap wrap :preserve t)
                       *segments*)
                 (setf part-start end))))
      (dotimes (i n)
        (let* ((c (char raw i)) (code (char-code c)))
          (cond
            ((and (= code 13) (< (1+ i) n) (char= (char raw (1+ i)) #\Newline)))
            ((or (= code 10) (= code 13))
             (cond (preserve-newlines (emit-break))
                   (collapse
                    (unless *after-space*
                      (emit-space nil)
                      (setf *after-space* t *last-char* nil)))
                   (t (emit-break))))
            ((or (= code 32) (= code 9) (= code 12))
             (cond (collapse
                    (unless *after-space*
                      (emit-space nil)
                      (setf *after-space* t *last-char* nil)))
                   ((= code 9) (emit-tab) (setf *last-char* nil *after-space* nil))
                   (t (emit-space t) (setf *last-char* nil *after-space* nil))))
            (t
             (let* ((next (if (< (1+ i) n)
                              (char raw (1+ i))
                              ;; (a closing one before the text of the next
                              ;; box, as Chrome)
                              (and (find c *trim-close*) (following-char box))))
                    (trim (and (>= code #x3000) (not (eq spacing-trim :space-all))
                               (punctuation-trim font *last-char* c next)))
                    (class (and (not autospace-skip) (autospace-class code)))
                    (lead nil))
               ;; text-autospace: 1/8 em between the previous character and
               ;; this one, when one of the two is an ideograph and the
               ;; other a letter, and both boxes have normal
               (when (and class *last-char* *last-autospace*
                          (not (eq class *last-autospace*)))
                 (let ((previous *autospace-box*) (item *autospace-item*))
                   (setf *autospace-item* (if (and (null item) *autospace-off*) previous box))
                   (cond ((not autospace)
                          ;; (Chrome then passes over the rest of the text)
                          (setf autospace-skip t class nil))
                         (*autospace-off*)
                         ((or (eq previous box) (null item) (eq item previous))
                          (end-part)
                          (add-autospace))
                         (t (setf lead t)))))
               ;; a break opportunity between the previous character and this one
               ;; (no kerning of a punctuation that is trimmed with another
               ;; one: a font with the chws feature, as the canvas of clysm
               ;; applies it, would trim the pair once more; but a letter or
               ;; kana before it is kerned, as す。)
               (when (and *last-char*
                          (or soft-hyphens (/= (char-code *last-char*) #xAD))
                          (break-between-p *last-char* c word-break
                                           (eq (sref style +line-break+) :strict)))
                 (end-part (and (or (not trim) (autospace-class (char-code *last-char*))) c))
                 (flush-word t))
               (when lead
                 ;; the space at the start of this box: a part of no characters
                 (end-part)
                 (let ((space (/ (clairn/platform:font-size font) 8))
                       (at (length out)))
                   (let ((part (make-part :text box at at space)))
                     (setf (part-autospace part) space)
                     (push part *word-parts*))))
               (when caps
                 ;; a lowercase letter is drawn as a smaller uppercase one,
                 ;; in a part of its own font
                 (let ((smaller (if (eq caps :all) (both-case-p c) (lower-case-p c))))
                   (unless (eq smaller small)
                     (end-part)
                     (setf small smaller))
                   (setf c (char-upcase c)))) ; unicode-case (font-variant-caps)
               (when (and combine-digits (null combine-end) (ascii-digit-p c)
                          (not (and (> i 0) (ascii-digit-p (char raw (1- i))))))
                 (let ((run-end (or (position-if-not #'ascii-digit-p raw :start i) n)))
                   (when (<= (- run-end i) combine-digits)
                     (end-part)
                     (setf combine-end run-end))))
               (cond (trim
                      ;; the character is a part of its own, in the same word
                      (end-part (and *last-char* (autospace-class (char-code *last-char*)) c))
                      (vector-push-extend c out)
                      (end-part next trim))
                     (t (vector-push-extend c out)))
               (when (and combine-end (= (1+ i) combine-end))
                 (end-part nil :combine)
                 (setf combine-end nil))
               (setf *last-autospace* class))
             (setf *hyphen-in-word* (and (char= c #\-) *last-char*
                                         (let ((last *last-char*))
                                           (or (ascii-alphanumeric-p last)
                                               (and (>= (char-code last) #x80)
                                                    (not (cjk-char-p (char-code last)))
                                                    (alpha-char-p last)))))
                   *regional-odd* (and (regional-indicator-p code)
                                       (not (and *last-char* *regional-odd*))))
             (setf *last-char* c *after-space* nil
                   *autospace-box* box
                   *autospace-off* (not autospace))))))
      (end-part))
    (setf (box-text box) (coerce out 'simple-string))))

(defun inside-symbol-marker-width (font)
  "The advance of an inside disc, circle or square marker in FONT, as
Chrome: the bullet is (ascent * 2/3 + 1) / 2 + 2 wide (in whole pixels),
with a margin of -1px before it and 1em after it."
  (let ((ascent (round (clairn/platform:font-ascent font))))
    (+ -1 (+ (floor (+ (floor (* ascent 2) 3) 1) 2) 2)
       (clairn/platform:font-size font))))

(defun collect-inline (box cb-width)
  "Collect the segments of the inline-level BOX and its descendants."
  (ecase (box-kind box)
    (:text (collect-text box))
    (:br
     (flush-word)
     (setf (box-font box) (style-font (box-style box)))
     (push (make-segment :kind :break :box box) *segments*)
     (setf *after-space* t *last-char* nil))
    (:marker
     ;; an inside marker is text at the start of the line
     (when (getf (box-plist box) :inside)
       (let* ((font (style-font (box-style box)))
              (width (if (getf (box-plist box) :symbol)
                         (inside-symbol-marker-width font)
                         (clairn/platform:text-width font (box-text box)))))
         (setf (box-font box) font)
         (push (make-part :text box 0 (length (box-text box)) width) *word-parts*)
         (setf *word-has-text* t *last-char* #\Space *last-autospace* nil
               *after-space* t))))
    (:inline
     (cond
       ((out-of-flow-p box) (collect-out-of-flow box))
       (t
        (unless *measuring-only*
          (setf (box-fragments box) '()))
        (multiple-value-bind (start-width end-width) (inline-edge-widths box cb-width)
          (push (make-part :open box 0 0 start-width) *word-parts*)
          (when (html-element-named (box-node box) "wbr")
            (flush-word))
          (dolist (child (box-children box))
            (collect-inline-child child cb-width))
          (push (make-part :close box 0 0 end-width) *word-parts*)))))
    ((:inline-block :inline-replaced :inline-table :inline-flex :inline-grid :ruby)
     (cond
       ((out-of-flow-p box) (collect-out-of-flow box))
       (t
        ;; an atomic inline: break opportunities before and after it
        (when (and *last-char* (not (char= *last-char* (code-char #xA0))))
          ;; (the inline boxes entered since the last content begin with
          ;; this box, on its line)
          (flush-word t))
        (push (make-part :atomic box) *word-parts*)
        ;; whether a line may end before it depends on where it is, not on
        ;; its own white-space
        (let* ((parent (box-parent box))
               (wrap (or (null parent) (null (box-style parent))
                         (and (not (member (sref (box-style parent) +white-space+)
                                           '(:nowrap :pre)))
                              (not (eq (sref (box-style parent) +text-wrap-mode+) :nowrap)))))
               (depth (let ((d 0))
                        (do ((b parent (box-parent b)))
                            ((or (null b) (not (eq (box-kind b) :inline))) d)
                          (incf d)))))
          (unless *word-has-text*
            (setf *word-wrap* (wrap-between-p *previous-content-box* box wrap)))
          (setf *previous-text-depth* depth *previous-text-wrap* wrap
                *previous-content-box* box))
        (setf *word-has-text* t
              *last-char* (code-char #x3042)   ; behaves like an ideograph
              *last-autospace* nil
              *after-space* nil))))
    (:ruby-text nil)))

(defun collect-out-of-flow (box)
  (flush-word)
  (push (make-segment :kind (if (eq (sref (box-style box) +float+) :none)
                                :positioned
                                :float)
                      :box box)
        *segments*))

(defun collect-inline-child (child cb-width)
  (cond ((out-of-flow-p child) (collect-out-of-flow child))
        ((inline-level-p child) (collect-inline child cb-width))
        ((eq (box-kind child) :marker) (collect-inline child cb-width))
        (t
         ;; a block inside an inline box
         (flush-word)
         (push (make-segment :kind :block :box child) *segments*)
         (setf *after-space* t *last-char* nil))))

(defvar *primary-font-only* nil
  "True while the segments of a drop-down list are collected: as Chrome,
glyphs of fallback fonts do not make its line taller.")

(defun collect-segments (box cb-width)
  "The segments of the inline content of the block container BOX."
  (let ((*primary-font-only* (and (null (box-pseudo box))
                                  (html-element-named (box-node box) "select")
                                  (not (listbox-rows (box-node box)))))
        (*segments* '()) (*word-parts* nil) (*word-has-text* nil) (*last-char* nil)
        (*last-autospace* nil) (*autospace-box* nil) (*autospace-off* nil)
        (*autospace-item* nil) (*hyphen-in-word* nil) (*regional-odd* nil)
        (*after-space* t) (*word-wrap* t) (*word-splittable* nil) (*word-breakable* t)
        (*previous-text-depth* nil) (*previous-text-wrap* t) (*previous-content-box* nil))
    (dolist (child (box-children box))
      (collect-inline-child child cb-width))
    (flush-word)
    (assign-bidi-levels box (nreverse *segments*))))

;;; ---- bidi levels

(defun bidi-controls (style)
  "The code points that open and close (two values) the embedding or
isolate that unicode-bidi in STYLE makes, as UAX #9 does with controls."
  (let ((rtl (eq (sref style +direction+) :rtl)))
    (case (sref style +unicode-bidi+)
      (:embed (values (list (if rtl #x202B #x202A)) (list #x202C)))
      (:isolate (values (list (if rtl #x2067 #x2066)) (list #x2069)))
      (:bidi-override (values (list (if rtl #x202E #x202D)) (list #x202C)))
      (:isolate-override (values (list (if rtl #x2067 #x2066) (if rtl #x202E #x202D))
                                 (list #x202C #x2069)))
      (:plaintext (values (list #x2068) (list #x2069)))
      (t (values nil nil)))))

(defun assign-bidi-levels (container segments)
  "Give the text and atomic parts of SEGMENTS (the inline content of the
block container CONTAINER) their bidi embedding levels, splitting the text
parts where the level changes.  Notes the paragraph level in CONTAINER's
plist (:BIDI-LEVEL) when the lines need reordering.  Returns SEGMENTS."
  (let* ((style (box-style container))
         (rtl (eq (sref style +direction+) :rtl))
         (unicode-bidi (sref style +unicode-bidi+))
         ;; (without right-to-left text, controls and embeddings: the
         ;; levels are even, and the lines are in logical order)
         (need rtl)
         (codes (make-array 64 :adjustable t :fill-pointer 0))
         (entries '())          ; (part . index of its first code), newest first
         (controlled '()))      ; inline boxes open with controls, innermost first
    (setf (getf (box-plist container) :bidi-level) nil)
    (flet ((add (code) (vector-push-extend code codes)))
      (when (member unicode-bidi '(:bidi-override :isolate-override))
        (add (if rtl #x202E #x202D)))
      (dolist (segment segments)
        (case (seg-kind segment)
          ((:word :space :tab)
           (dolist (part (seg-parts segment))
             (push (cons part (fill-pointer codes)) entries)
             (ecase (part-kind part)
               (:text
                (if (eq (seg-kind segment) :tab)
                    (add 9)
                    (let ((text (box-text (part-box part))))
                      (when text
                        (loop for i from (part-start part) below (part-end part)
                              do (add (char-code (char text i))))))))
               (:open
                (let ((open (bidi-controls (box-style (part-box part)))))
                  ;; (its start edge is on the right)
                  (when (eq (sref (box-style (part-box part)) +direction+) :rtl)
                    (setf need t))
                  (when open
                    (push (part-box part) controlled)
                    (mapc #'add open))))
               (:close
                (when (member (part-box part) controlled)
                  (setf controlled (remove (part-box part) controlled))
                  (mapc #'add (nth-value 1 (bidi-controls (box-style (part-box part)))))))
               (:atomic (add #xFFFC)))))
          ((:break :block)
           ;; a paragraph separator: the embeddings are closed before it and
           ;; opened again after it (as in Chrome)
           (dolist (box controlled)
             (mapc #'add (nth-value 1 (bidi-controls (box-style box)))))
           (add #x2029)
           (dolist (box (reverse controlled))
             (mapc #'add (bidi-controls (box-style box))))))))
    (when (or need (not (bidi-rtl-free-p codes)))
      (multiple-value-bind (levels paragraph-levels)
          (bidi-levels codes (if (eq unicode-bidi :plaintext) nil (if rtl 1 0)))
        (setf (getf (box-plist container) :bidi-level)
              (if (plusp (length paragraph-levels)) (svref paragraph-levels 0) (if rtl 1 0)))
        (let ((split (make-hash-table :test 'eq)))
          (dolist (entry entries)
            (let ((part (car entry)) (index (cdr entry)))
              (case (part-kind part)
                (:atomic (setf (part-level part) (svref levels index)))
                (:text
                 (let ((n (- (part-end part) (part-start part))))
                   (cond
                     ((or (part-text part) (<= n 1)
                          (null (box-text (part-box part))))
                      (when (< index (length levels))
                        (setf (part-level part) (svref levels index))))
                     ((loop for i from 1 below n
                            always (= (svref levels (+ index i)) (svref levels index)))
                      (setf (part-level part) (svref levels index)))
                     (t
                      ;; pieces of one level each
                      (let* ((box (part-box part))
                             (font (text-part-font part))
                             (text (box-text box))
                             (letter-spacing (px (sref (box-style box) +letter-spacing+) 0d0))
                             (pieces '())
                             (start (part-start part)))
                        (loop for i from 1 to n
                              do (when (or (= i n)
                                           (/= (svref levels (+ index i))
                                               (svref levels (+ index i -1))))
                                   (let* ((end (+ (part-start part) i))
                                          (piece (make-part
                                                  :text box start end
                                                  (+ (clairn/platform:text-width
                                                      font text start end)
                                                     (* letter-spacing (- end start))))))
                                     (setf (part-level piece) (svref levels (+ index i -1))
                                           (part-font piece) (part-font part)
                                           (part-ascent piece) (part-ascent part)
                                           (part-descent piece) (part-descent part))
                                     (push piece pieces)
                                     (setf start end))))
                        (setf (gethash part split) (nreverse pieces))))))))))
          (when (plusp (hash-table-count split))
            (dolist (segment segments)
              (when (some (lambda (p) (gethash p split)) (seg-parts segment))
                (setf (seg-parts segment)
                      (loop for p in (seg-parts segment)
                            append (or (gethash p split) (list p))))
                (setf (seg-width segment)
                      (let ((w 0d0))
                        (dolist (p (seg-parts segment) w) (incf w (part-width p))))))))))))
  segments)

;;; ---- atomic inlines

(defun layout-atomic (box cb-width cb-height)
  "Lay out the atomic inline BOX (not its position)."
  (case (box-kind box)
    (:ruby (layout-ruby box cb-width))
    (t (layout-independent box cb-width cb-height)))
  box)

(defun atomic-baseline (box)
  "Distance from the top margin edge of the atomic inline BOX to its baseline."
  (let ((margin-top (box-margin-top box)))
    (cond
      ((or (nested-root-p box)
           (and *in-vertical-layout* (null (box-pseudo box))
                (or (getf (box-plist box) :field-size)
                    (html-element-named (box-node box) "button" "select")
                    (and (html-element-named (box-node box) "input")
                         (member (control-input-type (box-node box))
                                 '("button" "submit" "reset")
                                 :test #'string=)))))
       ;; a horizontal writing mode, or a form control (a text field, a
       ;; textarea, a button, a select), in a vertical line: its middle on
       ;; the central baseline of the line (as Chrome)
       (let ((font (style-font (box-style (box-parent box)))))
         (+ margin-top (/ (box-height box) 2)
            (/ (- (clairn/platform:font-ascent font) (clairn/platform:font-descent font)) 2))))
      ((eq (box-kind box) :ruby)
       (+ margin-top (or (box-baseline box) (box-height box))))
      ((and (null (box-pseudo box)) (html-element-named (box-node box) "input")
            (member (control-input-type (box-node box)) '("checkbox" "radio" "color" "range")
                    :test #'string=))
       ;; as Chrome: a checkbox, a radio button or a range sits on the baseline
       ;; (not its margin), a color input on the bottom of its swatch
       (+ margin-top (box-height box)
          (if (string= (control-input-type (box-node box)) "color")
              (- (+ (box-border-bottom box) (box-padding-bottom box) 4d0))
              0d0)))
      ((and (member (box-kind box) '(:inline-block))
            ;; (an orthogonal flow has no baseline here: its bottom)
            (or *in-vertical-layout* (not (vertical-style-p (box-style box))))
            ;; (as Chrome: a textarea sits on its bottom margin edge)
            (not (and (null (box-pseudo box)) (html-element-named (box-node box) "textarea")))
            ;; (overflow: clip makes no scroll container: as visible)
            (or (member (sref (box-style box) +overflow-x+) '(:visible :clip))
                ;; a form control sits on the baseline of its text
                (html-element-named (box-node box) "input" "button" "select"))
            (last-baseline-of box))
       (+ margin-top (last-baseline-of box)))
      ((and (eq (box-kind box) :inline-block) (null (box-pseudo box))
            (or (html-element-named (box-node box) "button")
                (and (html-element-named (box-node box) "input")
                     (member (control-input-type (box-node box)) '("button" "submit" "reset")
                             :test #'string=))))
       ;; as Chrome: a button with no line (here, or vertical in a
       ;; horizontal line) sits on the bottom of its content box
       (+ margin-top (- (box-height box) (box-border-bottom box) (box-padding-bottom box))))
      ((and (member (box-kind box) '(:inline-table :inline-flex :inline-grid))
            (box-baseline box))
       (+ margin-top (box-baseline box)))
      (t (+ margin-top (box-height box) (box-margin-bottom box))))))

(defun last-baseline-of (box)
  "The y of the last line's baseline inside BOX, in BOX's coordinates, or NIL."
  (cond ((box-lines box)
         (line-baseline (lastcar (box-lines box))))
        (t
         ;; (as Chrome: a flex, grid or table child gives its baseline, a
         ;; block child that clips its overflow its bottom margin edge)
         (dolist (child (reverse (box-children box)) nil)
           (when (in-flow-block-p child)
             (let ((inner (case (box-kind child)
                            (:block
                             (if (member (sref (box-style child) +overflow-x+)
                                         '(:visible :clip))
                                 (last-baseline-of child)
                                 (+ (box-height child) (box-margin-bottom child))))
                            ((:flex :grid :table)
                             (or (box-baseline child) (box-first-baseline child))))))
               (when inner (return (+ (box-y child) inner)))))))))

;;; ---- ruby

(defun single-line-content (box)
  "Lay the inline content of BOX on one line starting at x 0; returns the
line (or NIL when it is empty)."
  (let* ((segments (remove-if (lambda (s) (member (seg-kind s) '(:float :positioned :block)))
                              (collect-segments box 0d0)))
         (lines (progn
                  (layout-atomics segments 0d0 nil)
                  (build-lines box segments 1d9 nil nil 0d0 0d0 :nowrap t))))
    (first lines)))

(defun layout-ruby (box cb-width)
  "A ruby box: the base on one line, the annotation centered above it."
  (declare (ignorable cb-width))
  (clear-edges box)
  (unless (getf (box-plist box) :ruby-siblings)
    ;; what is before and after this ruby in its parent: (:ruby . :ruby), ...
    (let* ((siblings (and (box-parent box) (box-children (box-parent box))))
           (position (position box siblings))
           (before (and position (plusp position) (nth (1- position) siblings)))
           (after (and position (nth (1+ position) siblings))))
      (setf (getf (box-plist box) :ruby-siblings)
            (cons (if before (box-kind before) :ruby)
                  (if after (box-kind after) :ruby)))))
  (let* ((children (if (getf (box-plist box) :base)
                       (append (box-children (getf (box-plist box) :base))
                               (rest (box-children box)))
                       (box-children box)))
         (annotations (remove-if-not (lambda (c) (eq (box-kind c) :ruby-text)) children))
         (base-children (remove-if (lambda (c) (member (box-kind c) '(:ruby-text))) children))
         (style (box-style box))
         (font (style-font style))
         ;; the base: an anonymous block holding the base content
         (base (or (getf (box-plist box) :base)
                   (setf (getf (box-plist box) :base)
                         (make-box :block nil (anonymous-style style)))))
         (base-line nil) (width 0d0)
         (ascent (clairn/platform:font-ascent font))
         (descent (clairn/platform:font-descent font)))
    (setf (box-children base) base-children
          (box-parent base) box)
    (dolist (c base-children) (setf (box-parent c) base))
    (setf base-line (single-line-content base))
    (let ((base-width (if base-line (line-width base-line) 0d0))
          (annotation-height 0d0)
          (annotation-lines '()))
      (setf width base-width)
      (dolist (rt annotations)
        (clear-edges rt)
        (let ((line (single-line-content rt)))
          (push (cons rt line) annotation-lines)
          (when line
            (setf width (max width (line-width line)))
            (setf annotation-height (max annotation-height (line-height line))))))
      ;; Geometry (as Chrome does it): the box is the box of the base's
      ;; glyphs, so that in a line it is like text of the base's font.  The
      ;; annotation is above it, outside of the box: the lines keep the
      ;; room for it (:ANNOTATION-OVER, see BUILD-LINES).
      (let ((glyphs (+ ascent descent)))
        (let ((height glyphs)
               (above ascent))
          (setf (box-width box) width
                (box-height box) height
                (box-baseline box) above)
          (setf (box-lines base) (and base-line (list base-line))
                (box-width base) base-width
                (box-height base) (if base-line (line-height base-line) glyphs)
                (box-x base) (/ (- width base-width) 2)
                (box-y base) (- above (if base-line (line-baseline base-line) ascent)))
          (dolist (entry annotation-lines)
            (let* ((rt (car entry)) (line (cdr entry))
                   (rt-font (style-font (box-style rt)))
                   (rt-ascent (clairn/platform:font-ascent rt-font))
                   (rt-descent (clairn/platform:font-descent rt-font))
                   ;; the box of the annotation is the box of its glyphs
                   ;; (whatever its line-height); it ends where the em box
                   ;; of the base begins (5 px below the top of the base's
                   ;; glyphs at 16 px: CJK glyphs have no ink there)
                   (rt-height (+ rt-ascent rt-descent))
                   (em-top (- ascent (fround (* 0.88d0 (clairn/platform:font-size font)))))
                   (rt-y (- em-top rt-height)))
              ;; (the line was just made, starting at x 0 with its own
              ;; line-height: it is centered, its baseline at the ascent)
              (when line
                (let ((dx (/ (- width (line-width line)) 2))
                      (dy (- rt-ascent (line-baseline line))))
                  (incf (line-x line) dx)
                  (incf (line-y line) dy)
                  (incf (line-baseline line) dy)
                  (dolist (f (line-fragments line))
                    (incf (frag-x f) dx)
                    (incf (frag-y f) dy)
                    (incf (frag-baseline f) dy)
                    (when (eq (frag-kind f) :atomic)
                      (incf (box-x (frag-box f)) dx)
                      (incf (box-y (frag-box f)) dy)))))
              (setf (box-lines rt) (and line (list line))
                    (box-width rt) width
                    (box-height rt) rt-height
                    (box-x rt) 0d0
                    (box-y rt) rt-y)))
          ;; How far above the box the lines keep room for the annotations:
          ;; up to the top of the annotation's em box, which sits on the em
          ;; box of the base (measured in Chrome: the font size of the
          ;; annotation, less what the base's ascent is taller than its em).
          (setf (getf (box-plist box) :annotation-over)
                (let ((over 0d0))
                  (dolist (entry annotation-lines over)
                    (setf over
                          (max over
                               (- (clairn/platform:font-size
                                   (style-font (box-style (car entry))))
                                  (- ascent (clairn/platform:font-size font))))))))))
      ;; A wide annotation may hang over the neighbouring text (not over
      ;; another ruby): negative margins let the neighbours come closer.
      (let* ((excess (/ (- width base-width) 2))
             (rt (first annotations))
             (limit (if rt
                        (/ (clairn/platform:font-size (style-font (box-style rt))) 2)
                        0d0))
             ;; the base is set with space around its characters (half a
             ;; space at each end): that much may hang over the neighbours
             (characters (let ((n 0))
                           (when base-line
                             (dolist (f (line-fragments base-line))
                               (when (eq (frag-kind f) :text)
                                 (incf n (- (frag-end f) (frag-start f))))))
                           (max n 1)))
             (overhang (max 0d0 (min (/ excess characters) limit)))
             (siblings (getf (box-plist box) :ruby-siblings)))
        (when (plusp overhang)
          (unless (eq (car siblings) :ruby) (setf (box-margin-left box) (- overhang)))
          (unless (eq (cdr siblings) :ruby) (setf (box-margin-right box) (- overhang)))))
      ;; keep the base box reachable for painting
      (setf (box-children box) (cons base annotations))))
  box)
(setf *layout-ruby* #'layout-ruby)

;;; ---- building lines

(defstruct (pending-line (:conc-name pl-))
  (segments '())             ; newest first
  (width 0d0 :type double-float)
  ;; the absolutely positioned boxes met on the line, with the width of
  ;; the line before them: (box . width), newest first
  (positioned '()))

(defun trailing-space-width (segments)
  "Width of the collapsible spaces at the end of SEGMENTS (newest first)."
  (let ((width 0d0))
    (dolist (s segments width)
      (if (and (eq (seg-kind s) :space) (not (seg-preserve s)))
          (incf width (seg-width s))
          (return width)))))

(defun box-edges-only-p (segment)
  "True when the word SEGMENT holds only starts and ends of inline boxes."
  (and (eq (seg-kind segment) :word)
       (seg-parts segment)
       (every (lambda (part) (member (part-kind part) '(:open :close)))
              (seg-parts segment))))

(defun trailing-autospace (segment)
  "The space that text-autospace adds at the end of the word SEGMENT."
  (let ((last (find :text (seg-parts segment) :key #'part-kind :from-end t)))
    (if last (part-autospace last) 0d0)))

(defun trim-line-start (segment soft)
  "SEGMENT, a word at the start of a line, with its fullwidth opening
punctuation set half-width when text-spacing-trim says so: trim-start at
the start of every line, space-first only when SOFT (the line follows a
soft wrap: not the first line, nor one after a forced break)."
  (let ((part (find :text (seg-parts segment) :key #'part-kind)))
    (if (or (null part) (part-trim part) (part-text part)
            (>= (part-start part) (part-end part))
            (not (case (sref (box-style (part-box part)) +text-spacing-trim+)
                   (:trim-start t)
                   (:space-first soft)
                   (t nil))))
        segment
        (let* ((box (part-box part))
               (font (text-part-font part))
               (text (box-text box))
               (start (part-start part))
               (end (part-end part))
               (c (char text start))
               (width (clairn/platform:char-width font c)))
          (if (or (not (find c *trim-open*))
                  (< width (* 0.9d0 (clairn/platform:font-size font))))
              segment
              (let* ((letter-spacing (px (sref (box-style box) +letter-spacing+) 0d0))
                     (half (make-part :text box start (1+ start)
                                      (+ (* 0.5d0 width) letter-spacing)))
                     (pieces (list half)))
                (setf (part-trim half) :open
                      (part-font half) (part-font part)
                      (part-level half) (part-level part)
                      (part-ascent half) (part-ascent part)
                      (part-descent half) (part-descent part))
                (when (< (1+ start) end)
                  ;; the rest keeps what the part's width adds to its
                  ;; shaped text (kerning with the next part)
                  (let ((rest (make-part :text box (1+ start) end
                                         (+ (clairn/platform:text-width font text (1+ start) end)
                                            (* letter-spacing (- end start 1))
                                            (- (part-width part)
                                               (clairn/platform:text-width font text start end)
                                               (* letter-spacing (- end start)))))))
                    (setf (part-level rest) (part-level part)
                          (part-font rest) (part-font part)
                          (part-autospace rest) (part-autospace part)
                          (part-ascent rest) (part-ascent part)
                          (part-descent rest) (part-descent part))
                    (setf pieces (list half rest))))
                (let ((trimmed (copy-segment segment))
                      (parts (loop for p in (seg-parts segment)
                                   if (eq p part) append pieces
                                   else collect p)))
                  (setf (seg-parts trimmed) parts
                        (seg-width trimmed) (let ((w 0d0))
                                              (dolist (p parts w) (incf w (part-width p)))))
                  trimmed)))))))

(defun split-segment (segment available &optional (at-least-one t))
  "Split the word SEGMENT so that its first piece fits in AVAILABLE px.
Returns the two pieces, or NIL when not even one character fits.  With
AT-LEAST-ONE (the line is empty), the first character is taken even when
it does not fit."
  (let ((used 0d0) (head '()) (rest (seg-parts segment)))
    (loop
      (let ((part (first rest)))
        (when (null part) (return))
        (cond
          ((and (eq (part-kind part) :text) (> (+ used (part-width part)) available))
           ;; cut this text part
           (let* ((box (part-box part))
                  (font (text-part-font part))
                  (text (box-text box))
                  (letter-spacing (px (sref (box-style box) +letter-spacing+) 0d0))
                  (start (part-start part))
                  (end (part-end part))
                  (cut start)
                  (w 0d0))
             (flet ((width-to (i)
                      ;; the shaped width of the characters before I: the
                      ;; font may kern or join them, so it is less than the
                      ;; sum of the characters' widths
                      (+ (clairn/platform:text-width font text start i)
                         (* letter-spacing (- i start))))
                    (fits (width) (<= (+ used width) (+ available 0.01d0))))
               ;; first guess from the characters' widths, then the shaped
               ;; width decides
               (loop for i from start below end
                     do (let ((cw (+ (clairn/platform:char-width font (char text i))
                                     letter-spacing)))
                          (when (> (+ used w cw) available) (return))
                          (incf w cw)
                          (setf cut (1+ i))))
               (setf w (width-to cut))
               (loop while (and (< cut end) (fits (width-to (1+ cut))))
                     do (incf cut)
                        (setf w (width-to cut)))
               (loop while (and (> cut start) (not (fits w)))
                     do (decf cut)
                        (setf w (width-to cut))))
             (when (and at-least-one (= cut (part-start part))
                        (null (remove :open head :key #'part-kind)))
               ;; nothing fits: take one character anyway
               (setf cut (1+ (part-start part))
                     w (+ (clairn/platform:char-width font (char text (part-start part)))
                          letter-spacing)))
             (when (= cut (part-start part))
               (return))
             (let ((first-piece (if (= cut (part-end part))
                                    part     ; (a punctuation set half-width)
                                    (make-part :text box (part-start part) cut w)))
                   ;; the rest is shaped on its own; what the part's width
                   ;; adds to its shaped text (kerning with the next part)
                   ;; stays with it
                   (second-piece
                     (make-part :text box cut end
                                (+ (clairn/platform:text-width font text cut end)
                                   (* letter-spacing (- end cut))
                                   (- (part-width part)
                                      (clairn/platform:text-width font text start end)
                                      (* letter-spacing (- end start)))))))
               (setf (part-level first-piece) (part-level part)
                     (part-level second-piece) (part-level part)
                     (part-font first-piece) (part-font part)
                     (part-font second-piece) (part-font part)
                     (part-autospace second-piece) (part-autospace part))
               (push first-piece head)
               (setf rest (if (< cut (part-end part))
                              (cons second-piece (rest rest))
                              (rest rest)))
               (return))))
          (t
           (incf used (part-width part))
           (push part head)
           (pop rest)))))
    (if (or (null rest)
            ;; (the start of an element is not a piece of the word)
            (null (remove :open head :key #'part-kind)))
        nil
        (flet ((piece (parts)
                 (let ((w 0d0))
                   (dolist (p parts) (incf w (part-width p)))
                   (make-segment :kind :word :parts parts :width w
                                 :wrap (seg-wrap segment)
                                 :splittable (seg-splittable segment)))))
          (values (piece (nreverse head)) (piece rest))))))

(defun make-room-for-annotations (line previous content-y em-descent)
  "Move LINE down when the ruby annotations on it would reach into the
text of the line PREVIOUS (they may use the room under its baseline).
Nothing is kept above the first line of a block.  EM-DESCENT: how far
the em box of the text reaches under a baseline.  (The y of a line is
relative to the content box at CONTENT-Y; its fragments are not.)"
  (when previous
    (let ((top nil))
      (dolist (f (line-fragments line))
        (when (and (eq (frag-kind f) :atomic) (eq (box-kind (frag-box f)) :ruby))
          (let* ((box (frag-box f))
                 (over (getf (box-plist box) :annotation-over 0d0))
                 (annotation-top (- (box-y box) over)))
            (setf top (if top (min top annotation-top) annotation-top)))))
      (when top
        (let* ((line-top (+ content-y (line-y line)))
               ;; the room under the em box of the text of the line before
               (limit (min line-top (+ (line-baseline previous) em-descent)))
               (shift (- limit top)))
          (when (> shift 0.01d0)
            (incf (line-y line) shift)
            (incf (line-baseline line) shift)
            (dolist (f (line-fragments line))
              (incf (frag-y f) shift)
              (incf (frag-baseline f) shift)
              (when (eq (frag-kind f) :atomic)
                (incf (box-y (frag-box f)) shift)))))))))

(defun soft-hyphen-end (segment)
  "When the word SEGMENT ends with a soft hyphen (its last text does), the
hyphen part to show after it at the end of a line, or NIL."
  (when (eq (seg-kind segment) :word)
    (let ((text (find :text (seg-parts segment) :key #'part-kind :from-end t)))
      (when text
        (let* ((box (part-box text))
               (string (box-text box))
               (end (part-end text)))
          (when (and string (> end (part-start text))
                     (= (char-code (char string (1- end))) #xAD))
            (let* ((font (text-part-font text))
                   (hyphen (string (code-char #x2010)))
                   (part (make-part :text box end end
                                    (+ (clairn/platform:text-width font hyphen)
                                       (px (sref (box-style box) +letter-spacing+) 0d0)))))
              (setf (part-text part) hyphen
                    (part-font part) (part-font text)
                    (part-level part) (part-level text))
              part)))))))

(defun place-static-positions (line positioned rtl)
  "Set the static positions of the absolutely positioned boxes POSITIONED,
met on LINE ((box . width of the line before it)), now that LINE is
aligned: in a right-to-left line, the start (the right edge of the box)
is that far left of the line's right end."
  (loop for (box . before) in positioned
        do (setf (getf (box-plist box) :static-x)
                 (if rtl
                     (- (+ (line-x line) (line-width line)) before)
                     (+ (line-x line) (min before (line-width line)))))))

(defun build-lines (box segments content-width fctx definite-height cx cy
                    &key nowrap ruby room count)
  "Put SEGMENTS on lines for the block container BOX, whose content box
is CONTENT-WIDTH wide and starts at CX, CY in the coordinates of FCTX.
Returns the lines; their coordinates are relative to the content box.
ROOM narrows the lines before the first forced break (text-wrap-style:
balance): a width for each of them (with the text-indent), or a list of
the widths of the first lines (after the text-indent); the lines are
still aligned in the whole width.  With COUNT, no line is made: returns
the number of lines before the first forced break (up to COUNT + 1), the
sum of their widths and whether a word is wider than its line (or is cut
by overflow-wrap)."
  (declare (ignorable definite-height ruby))
  (let* ((style (box-style box))
         (strut-font (style-font style))
         (strut-height (font-line-height style strut-font))
         (text-indent (px (sref style +text-indent+) content-width))
         (lines '())
         (y 0d0)
         (current (make-pending-line))
         (first-line t)
         (after-forced nil)       ; the previous line ended at a forced break
         (queue segments)
         (content-x (box-content-x box))
         (content-y (box-content-y box))
         (rtl (eq (sref style +direction+) :rtl))
         (room room)
         (counted 0)
         (counted-width 0d0)
         (overflowed nil))
    (declare (fixnum counted) (double-float counted-width))
    (labels ((available-edges ()
               ;; left and right edge of the line at Y, relative to the content box
               (if fctx
                   (multiple-value-bind (l r)
                       (float-edges fctx (+ cy y) strut-height cx (+ cx content-width))
                     (values (- l cx) (- r cx)))
                   (values 0d0 content-width)))
             (available-width ()
               (multiple-value-bind (l r) (available-edges)
                 (let ((width (- r l (if first-line text-indent 0d0))))
                   (cond ((null room) width)
                         ((consp room) (min width (first room)))
                         (t (min width (- room (if first-line text-indent 0d0))))))))
             (line-empty-p ()
               (every (lambda (s) (and (eq (seg-kind s) :space) (not (seg-preserve s))))
                      (pl-segments current)))
             (finish-line (forced)
               (unless forced (hyphenate-line-end))
               (when count
                 (count-line forced)
                 (return-from finish-line))
               (multiple-value-bind (left right) (available-edges)
                 (let ((line (make-line-from-segments
                              box (reverse (pl-segments current))
                              ;; the indent is on the start side: the
                              ;; right in a right-to-left block
                              (+ left (if (and first-line (not rtl)) text-indent 0d0))
                              y (- right left (if first-line text-indent 0d0))
                              strut-font strut-height
                              (and (not forced) (not (null queue))))))
                   (place-static-positions line (pl-positioned current) rtl)
                   (make-room-for-annotations
                    line (first lines) content-y
                    (fround (* 0.12d0 (clairn/platform:font-size strut-font))))
                   (push line lines)
                   (setf y (+ (line-y line) (line-height line)))))
               (next-room forced)
               (setf current (make-pending-line) first-line nil after-forced forced))
             (next-room (forced)
               (setf room (cond (forced nil) ((consp room) (rest room)) (t room))))
             (count-line (forced)
               ;; (a line of the same height as the strut: the lines are
               ;; not made)
               (incf counted)
               (incf counted-width (- (pl-width current)
                                      (trailing-space-width (pl-segments current))))
               (when (or forced (> counted count))
                 (return-from build-lines (values counted counted-width overflowed)))
               (setf y (+ y strut-height))
               (next-room forced)
               (setf current (make-pending-line) first-line nil after-forced forced))
             (add (segment)
               (push segment (pl-segments current))
               (incf (pl-width current) (seg-width segment)))
             (hyphenate-line-end ()
               ;; a line that breaks at a soft hyphen ends with a hyphen;
               ;; when the hyphen does not fit, the line breaks earlier
               (loop
                 (let* ((last (first (pl-segments current)))
                        (hyphen (and last (soft-hyphen-end last))))
                   (unless hyphen (return))
                   (cond ((or (<= (+ (pl-width current) (part-width hyphen))
                                  (+ (available-width) 0.01d0))
                              (notany (lambda (s) (eq (seg-kind s) :word))
                                      (rest (pl-segments current))))
                          (let ((hyphenated (copy-segment last)))
                            (setf (seg-parts hyphenated) (append (seg-parts last) (list hyphen)))
                            (incf (seg-width hyphenated) (part-width hyphen))
                            (incf (pl-width current) (part-width hyphen))
                            (setf (first (pl-segments current)) hyphenated))
                          (return))
                         (t
                          (push (pop (pl-segments current)) queue)
                          (decf (pl-width current) (seg-width (first queue)))))))))
      (loop
        (when (null queue) (return))
        (let ((segment (pop queue)))
          (ecase (seg-kind segment)
            (:break
             (when (and (null (pl-segments current)) (seg-box segment)
                        (eq (box-kind (seg-box segment)) :br))
               ;; an empty line still has the height of its font
               nil)
             (push segment (pl-segments current))
             (finish-line t))
            ((:space :tab)
             (cond ((and (line-empty-p) (not (seg-preserve segment)))
                    ;; collapsible space at the start of a line is dropped
                    nil)
                   (t
                    (when (eq (seg-kind segment) :tab)
                      ;; advance to the next tab stop
                      (let ((stop (seg-width segment))
                             (position (pl-width current)))
                        (setf segment (copy-segment segment))
                        (setf (seg-width segment)
                              (if (plusp stop)
                                  (- (* stop (1+ (ffloor position stop))) position)
                                  0d0))
                        (setf (part-width (first (seg-parts segment))) (seg-width segment))))
                    (add segment))))
            (:word
             ;; the ends of inline boxes after a space stay on the line,
             ;; before the break: `<a>x </a><a>y` (the space hangs)
             (let ((closes (and (pl-segments current)
                                (if (box-edges-only-p segment)
                                    ;; (an empty inline box too)
                                    (seg-parts segment)
                                    (loop for part in (seg-parts segment)
                                          while (eq (part-kind part) :close)
                                          collect part)))))
               (when closes
                 (let ((head (copy-segment segment))
                       (rest (nthcdr (length closes) (seg-parts segment))))
                   (setf (seg-parts head) closes
                         (seg-width head) (reduce #'+ closes :key #'part-width)
                         (seg-wrap head) nil)
                   (add head)
                   (cond ((null rest) (setf segment nil))
                         (t (setf segment (copy-segment segment))
                            (setf (seg-parts segment) rest)
                            (decf (seg-width segment) (seg-width head)))))))
             (when (and segment (line-empty-p))
               (setf segment (trim-line-start segment (not (or first-line after-forced)))))
             (let ((available (available-width)))
               (cond
                 ((null segment))
                 ((or nowrap
                      ;; (the space of text-autospace at its end may hang
                      ;; at the end of the line)
                      (<= (+ (pl-width current) (seg-width segment)
                             (- (trailing-autospace segment)))
                          (+ available 0.01d0)))
                  (add segment))
                 ((and (not (seg-wrap segment))
                       (not (let ((previous (first (pl-segments current))))
                              (and previous
                                   (member (seg-kind previous) '(:space :tab))
                                   (seg-wrap previous)))))
                  ;; a word that may not wrap stays with what is before it:
                  ;; the line breaks at the last place where it may, if any:
                  ;; after a space, or before a word that may wrap
                  (let* ((found (member-if (lambda (s)
                                             (and (member (seg-kind s) '(:space :tab :word))
                                                  (seg-wrap s)))
                                           (pl-segments current)))
                         (tail (if (and found (eq (seg-kind (first found)) :word))
                                   (rest found)
                                   found)))
                    (cond ((and tail (some (lambda (s) (eq (seg-kind s) :word))
                                           (if (eq tail found) (rest tail) tail)))
                           (push segment queue)
                           (dolist (s (ldiff (pl-segments current) tail))
                             (push s queue)
                             (decf (pl-width current) (seg-width s)))
                           (setf (pl-segments current) tail)
                           (finish-line nil))
                          (t (add segment)))))
                 ((not (line-empty-p))
                  ;; does not fit: end the line and try again
                  (cond ((and (eq (seg-splittable segment) :fill)
                              (> (seg-width segment) available))
                         ;; a word longer than a whole line that may break
                         ;; anywhere (line-break: anywhere): fill this line
                         ;; first; overflow-wrap cuts a word only when the
                         ;; line has no other place to break, so such a word
                         ;; starts the next line
                         (multiple-value-bind (head tail)
                             (split-segment segment (- available (pl-width current)) nil)
                           (cond (head (add head) (push tail queue) (finish-line nil))
                                 (t (push segment queue) (finish-line nil)))))
                        (t (push segment queue) (finish-line nil))))
                 ;; the line is empty
                 ((and fctx
                       (multiple-value-bind (l r) (available-edges)
                         (or (> l 0.01d0) (< r (- content-width 0.01d0))))
                       (let ((next (next-float-bottom fctx (+ cy y))))
                         (and next (> next (+ cy y))
                              (progn (setf y (- next cy)) t))))
                  ;; too wide beside a float: move below it and try again
                  (push segment queue))
                 ((seg-splittable segment)
                  (unless (eq (seg-splittable segment) :fill)
                    (setf overflowed t))
                  (multiple-value-bind (head tail) (split-segment segment available)
                    (cond (head (add head) (push tail queue) (finish-line nil))
                          (t (add segment)))))
                 (t (setf overflowed t)
                    (add segment)))))
            (:float
             (let ((float (seg-box segment)))
               ;; (when lines are only counted, the float has been laid out)
               (unless count
                 (layout-float float content-width definite-height))
               (cond
                 ((null fctx)
                  (setf (box-x float) (+ content-x (box-margin-left float))
                        (box-y float) (+ content-y y (box-margin-top float))))
                 (t
                  (let* ((outer (+ (box-width float) (box-margin-left float)
                                   (box-margin-right float)))
                         (fits (or (line-empty-p)
                                   (<= (+ (pl-width current) outer)
                                       (+ (available-width) 0.01d0)))))
                    (place-float float fctx
                                 (+ cy y (if fits 0d0 strut-height))
                                 cx (+ cx content-width)
                                 (- cx content-x) (- cy content-y)))))))
            (:positioned
             ;; (where the line ends up, LINE-STATIC-POSITIONS moves it to)
             (unless count
               (multiple-value-bind (left right) (available-edges)
                 (push (cons (seg-box segment) (pl-width current)) (pl-positioned current))
                 (note-positioned (seg-box segment)
                                  ;; (after the text-indent of the first line,
                                  ;; also when no line is made)
                                  (if rtl
                                      (- (+ content-x right) (pl-width current)
                                         (if first-line text-indent 0d0))
                                      (+ content-x left (pl-width current)
                                         (if first-line text-indent 0d0)))
                                  (+ content-y y))
                 (setf (getf (box-plist (seg-box segment)) :static-right) rtl))))
            (:block
             ;; a block-level box inside inline content takes its own lines
             (when count
               (return-from build-lines
                 (values (if (line-empty-p) counted (1+ counted)) counted-width overflowed)))
             (unless (line-empty-p) (finish-line t))
             (setf current (make-pending-line) after-forced t)
             (let* ((child (seg-box segment))
                    (shift (layout-block-level child content-width definite-height fctx
                                               cx (+ cy y (box-margin-top-of child
                                                                             content-width)))))
               (setf (box-x child) (+ content-x (box-x child))
                     (box-y child) (+ content-y y shift (box-margin-top child)))
               (push (make-line :x 0d0 :y y :width (box-width child)
                                :height (+ (box-height child) (box-margin-top child)
                                           (box-margin-bottom child) shift)
                                :baseline (+ y (box-height child)))
                     lines)
               (setf y (+ y shift (box-margin-top child) (box-height child)
                          (box-margin-bottom child))))))))
      (when (pl-segments current)
        (unless (and (line-empty-p) (or lines (plusp counted)))
          (finish-line t))))
    (if count
        (values counted counted-width overflowed)
        (nreverse lines))))

(defun box-margin-top-of (box cb-width)
  (px (sref (box-style box) +margin-top+) cb-width))

;;; ---- one line

(defun vertical-align-shift (style font parent-font parent-style)
  "How far the baseline of an inline box with STYLE is raised above its
parent's baseline; or :top / :bottom."
  (let ((value (sref style +vertical-align+)))
    (cond ((eq value :baseline) 0d0)
          ((eq value :sub) (- (* 0.2d0 (sref parent-style +font-size+))))
          ((eq value :super) (* 0.34d0 (sref parent-style +font-size+)))
          ((eq value :top) :top)
          ((eq value :bottom) :bottom)
          ((eq value :middle)
           ;; midpoint of the box at the parent's baseline + half its x-height
           (+ (/ (clairn/platform:font-x-height parent-font) 2)
              (- (/ (- (clairn/platform:font-ascent font) (clairn/platform:font-descent font))
                    2))))
          ((eq value :text-top)
           (- (clairn/platform:font-ascent parent-font) (clairn/platform:font-ascent font)))
          ((eq value :text-bottom)
           (- (clairn/platform:font-descent font) (clairn/platform:font-descent parent-font)))
          ((pct-p value) (* (pct-value value) 0.01d0 (font-line-height style font)))
          ((realp value) (coerce value 'double-float))
          (t 0d0))))

(declaim (inline leading-over leading-under))
(defun leading-over (half)
  "The part of the leading (2 x HALF) above the glyphs: half of it, rounded
down to a whole px (as Chrome does it)."
  (ffloor half))

(defun leading-under (half)
  "The part of the leading (2 x HALF) under the glyphs: the rest."
  (- (* 2 half) (ffloor half)))

;;; ---- reordering a line (UAX #9 L2)

;;; A BUNIT is a piece of a line that is reordered as a whole: a text or
;;; atomic fragment, a tab (WIDTH px), or the place where an inline box
;;; begins on the line (ANCHOR; it makes the box have a place even when it
;;; is empty).
(defstruct bunit
  (frag nil)
  (anchor nil)
  (width 0d0 :type double-float)
  (level nil)
  (boxes '()))                  ; the inline boxes it is in, innermost first

(defun whitespace-unit-p (unit)
  (let ((frag (bunit-frag unit)))
    (cond ((null frag) (null (bunit-anchor unit)))     ; a tab
          ((not (eq (frag-kind frag) :text)) nil)
          (t (let ((text (box-text (frag-box frag))))
               (or (null text)
                   (loop for i from (frag-start frag) below (frag-end frag)
                         always (member (char text i) '(#\Space #\Tab)))))))))

;;; The maps box -> value of REORDER-LINE: a list (alist) when the line has
;;; few boxes (the most lines), else a hash table.

(defun make-line-map (big)
  (if big (make-hash-table :test 'eq) (list '())))

(defun line-map-get (map key)
  (if (consp map)
      (cdr (assoc key (car map) :test #'eq))
      (values (gethash key map))))

(defun (setf line-map-get) (value map key)
  (if (consp map)
      (let ((cell (assoc key (car map) :test #'eq)))
        (if cell
            (setf (cdr cell) value)
            (push (cons key value) (car map)))
        value)
      (setf (gethash key map) value)))

(defun reorder-line (units frags paragraph-level)
  "Place the fragments of the line in visual order: UNITS (in logical
order) have their levels; the inline boxes (their fragments are among
FRAGS) span their units, with their start edge on the right when they
are right to left.  Returns the width of the line."
  (let* ((vector (coerce units 'simple-vector))
         (n (length vector))
         (levels (make-array n))
         (big (> (length frags) 24))
         (inline-frags (make-line-map big))
         (remaining (make-line-map big))
         (pen 0d0))
    (dolist (f frags)
      (when (eq (frag-kind f) :inline)
        (setf (line-map-get inline-frags (frag-box f)) f)))
    ;; an anchor is where the first unit of its box is; an empty box is
    ;; next to the unit before it
    (dotimes (i n)
      (let ((u (svref vector i)))
        (setf (svref levels i)
              (or (bunit-level u)
                  (let ((box (bunit-anchor u)))
                    (or (loop for j from (1+ i) below n
                              for v = (svref vector j)
                              when (and (bunit-level v) (member box (bunit-boxes v)))
                                return (bunit-level v))
                        (loop for j from (1- i) downto 0
                              for v = (svref vector j)
                              when (bunit-level v) return (bunit-level v))
                        (loop for j from (1+ i) below n
                              for v = (svref vector j)
                              when (bunit-level v) return (bunit-level v))
                        paragraph-level))))))
    ;; L1: the white space at the end of the line is at the paragraph level
    (loop for i from (1- n) downto 0
          for u = (svref vector i)
          do (cond ((bunit-anchor u))
                   ((whitespace-unit-p u) (setf (svref levels i) paragraph-level))
                   (t (return))))
    (dotimes (i n)
      (dolist (box (bunit-boxes (svref vector i)))
        (setf (line-map-get remaining box) (1+ (or (line-map-get remaining box) 0)))))
    (let ((order (bidi-visual-order levels))
          (entered (make-line-map big)))
      (flet ((rtl-p (box) (eq (sref (box-style box) +direction+) :rtl))
             (frag-of (box) (line-map-get inline-frags box)))
        (dotimes (k n)
          (let* ((u (svref vector (svref order k)))
                 (boxes (bunit-boxes u)))
            ;; enter the boxes not entered yet, the outermost first
            (dolist (box (reverse boxes))
              (unless (line-map-get entered box)
                (setf (line-map-get entered box) t)
                (let* ((f (frag-of box))
                       (edge (and f (if (rtl-p box) (frag-last-p f) (frag-first-p f)))))
                  (when edge (incf pen (box-margin-left box)))
                  (when f (setf (frag-x f) pen))
                  (when edge (incf pen (+ (box-border-left box) (box-padding-left box)))))))
            (let ((frag (bunit-frag u)))
              (cond (frag (setf (frag-x frag) pen)
                          (incf pen (frag-width frag)))
                    (t (incf pen (bunit-width u)))))
            ;; leave the boxes whose units are all placed, the innermost first
            (dolist (box boxes)
              (when (zerop (setf (line-map-get remaining box)
                                 (1- (line-map-get remaining box))))
                (let* ((f (frag-of box))
                       (edge (and f (if (rtl-p box) (frag-first-p f) (frag-last-p f)))))
                  (when edge (incf pen (+ (box-padding-right box) (box-border-right box))))
                  (when f (setf (frag-width f) (- pen (frag-x f))))
                  (when edge (incf pen (box-margin-right box))))))))))
    pen))

(defun make-line-from-segments (container segments x y available strut-font strut-height
                                more-lines)
  "Make the LINE holding SEGMENTS at X, Y (relative to the content box of
CONTAINER): positions the fragments and aligns them."
  (let* ((style (box-style container))
         (content-x (box-content-x container))
         (content-y (box-content-y container))
         (pen 0d0)
         (frags '())               ; newest first; x relative to the line start, y to baseline
         (open '())                ; open inline boxes: (box start-x shift font . first-p)
         ;; extents above and below the baseline
         (strut-ascent (clairn/platform:font-ascent strut-font))
         (strut-descent (clairn/platform:font-descent strut-font))
         (half-leading (/ (- strut-height strut-ascent strut-descent) 2))
         ;; the line-height quirk: in quirks mode the strut and the inline
         ;; boxes count only when they have text of their own
         (above (if *quirks* 0d0 (+ strut-ascent (leading-over half-leading))))
         (below (if *quirks* 0d0 (+ strut-descent (leading-under half-leading))))
         (top-aligned '()) (bottom-aligned '())
         (root-text nil) (text-parents '())
         (has-content nil)
         (hyphen nil)
         (spaced nil)              ; the last text part ends with text-autospace
         ;; the paragraph's bidi level when the line may need reordering,
         ;; and the line's units (BUNIT), newest first
         (bidi-level (getf (box-plist container) :bidi-level))
         (units '()))
    ;; drop collapsible spaces at the end of the line
    (let* ((reversed (reverse segments))
           ;; also those before a forced break
           (break (and reversed (eq (seg-kind (first reversed)) :break) (pop reversed))))
      ;; (also before the ends of inline boxes: `<a>x </a>`)
      (let ((edges '()))
        (loop
          (cond ((and reversed (eq (seg-kind (first reversed)) :space)
                      (not (seg-preserve (first reversed))))
                 (pop reversed))
                ((and reversed (box-edges-only-p (first reversed)))
                 (push (pop reversed) edges))
                (t (return))))
        (setf reversed (revappend edges reversed)))
      ;; the space of text-autospace inside a text goes where the line
      ;; breaks after it
      (let* ((last (first reversed))
             (part (and last (eq (seg-kind last) :word)
                        (find :text (seg-parts last) :key #'part-kind :from-end t))))
        (when (and (null break) part (part-autospace-inner part)
                   (plusp (part-autospace part)))
          (let ((new (copy-part part)))
            (decf (part-width new) (part-autospace new))
            (setf (part-autospace new) 0d0)
            (setf (first reversed)
                  (let ((s (copy-segment last)))
                    (setf (seg-parts s) (substitute new part (seg-parts s))
                          (seg-width s) (- (seg-width s) (part-autospace part)))
                    s)))))
      (when break (push break reversed))
      (setf segments (nreverse reversed)))
    (labels ((current-shift ()
               (let ((shift 0d0))
                 (dolist (o open shift)
                   (when (realp (third o)) (incf shift (third o))))))
             (note-extent (ascent descent shift)
               ;; an inline box with half-leading, raised by SHIFT
               (setf above (max above (+ ascent shift))
                     below (max below (- descent shift))))
             (text-frag (part)
               (let* ((box (part-box part))
                      (font (box-font box))
                      (bstyle (box-style box))
                      (ascent (or (part-ascent part) (clairn/platform:font-ascent font)))
                      (descent (or (part-descent part) (clairn/platform:font-descent font)))
                      (lh (if (part-ascent part)
                              (+ ascent descent)
                              (font-line-height bstyle font)))
                      (half (/ (- lh ascent descent) 2))
                      (shift (current-shift))
                      (previous (first frags)))
                 (setf has-content t)
                 (if (and (box-parent box) (eq (box-kind (box-parent box)) :inline))
                     (pushnew (box-parent box) text-parents)
                     (setf root-text t))
                 (note-extent (+ ascent (leading-over half)) (+ descent (leading-under half)) shift)
                 (if (and previous (eq (frag-kind previous) :text)
                          (eq (frag-box previous) box)
                          (null (part-text part))
                          (null (frag-text previous))
                          (eq (frag-font previous) (text-part-font part))
                          ;; (punctuation set half-width is drawn alone)
                          (null (part-trim part))
                          (null (frag-trim previous))
                          ;; (nor after the space of text-autospace)
                          (not spaced)
                          (= (frag-end previous) (part-start part))
                          (= (frag-height previous) (+ ascent descent))
                          (= (frag-level previous) (part-level part))
                          (= (+ (frag-x previous) (frag-width previous)) pen))
                     ;; continue the previous fragment
                     (setf (frag-end previous) (part-end part)
                           (frag-width previous) (+ (frag-width previous) (part-width part)))
                     (let ((frag (make-frag :kind :text :box box :x pen
                                            :y (- (- shift) ascent)
                                            :width (part-width part)
                                            :height (+ ascent descent)
                                            :baseline (- shift)
                                            :start (part-start part) :end (part-end part)
                                            :font (text-part-font part)
                                            :trim (part-trim part)
                                            :text (part-text part)
                                            :level (part-level part))))
                       (push frag frags)
                       (note-unit frag nil 0d0 (part-level part))))
                 (setf spaced (plusp (part-autospace part)))
                 (incf pen (part-width part))))
             (open-box (box first-p)
               (let* ((bstyle (box-style box))
                      (font (style-font bstyle))
                      (parent-entry (first open))
                      (parent-font (if parent-entry (fourth parent-entry) strut-font))
                      (parent-style (if parent-entry (box-style (first parent-entry)) style))
                      (shift (vertical-align-shift bstyle font parent-font parent-style)))
                 (setf (box-font box) font)
                 (when first-p
                   (incf pen (box-margin-left box)))
                 (push (list* box pen shift font first-p) open)
                 (note-unit nil box 0d0 nil)
                 (when first-p
                   (incf pen (+ (box-border-left box) (box-padding-left box))))
                 ;; an inline box contributes its strut even when empty
                 (let* ((ascent (clairn/platform:font-ascent font))
                        (descent (clairn/platform:font-descent font))
                        (lh (font-line-height bstyle font))
                        (half (/ (- lh ascent descent) 2)))
                   (when (and (realp shift)
                              (or (not *quirks*)
                                  (plusp (+ (box-border-top box) (box-border-bottom box)
                                            (box-padding-top box) (box-padding-bottom box)))))
                     (note-extent (+ ascent (leading-over half)) (+ descent (leading-under half)) (current-shift))))))
             (close-box (box last-p)
               (let ((entry (find box open :key #'first)))
                 (when entry
                   (when last-p
                     (incf pen (+ (box-padding-right box) (box-border-right box))))
                   (destructuring-bind (b start shift font . first-p) entry
                     (declare (ignore b) (ignorable shift))
                     (let ((ascent (clairn/platform:font-ascent font))
                            (descent (clairn/platform:font-descent font))
                            (total-shift (progn
                                           ;; shift of this box: sum over itself and outer ones
                                           (current-shift))))
                       (push (make-frag :kind :inline :box box :x start
                                        :y (- (- total-shift) ascent (box-padding-top box)
                                              (box-border-top box))
                                        :width (- pen start)
                                        :height (+ ascent descent (box-padding-top box)
                                                   (box-border-top box) (box-padding-bottom box)
                                                   (box-border-bottom box))
                                        :baseline (- total-shift)
                                        :first-p first-p :last-p last-p :font font)
                             frags)))
                   (setf open (remove entry open))
                   (when last-p
                     (incf pen (box-margin-right box))))))
             (atomic (part)
               (let* ((box (part-box part))
                      (outer-width (+ (box-width box) (box-margin-left box)
                                      (box-margin-right box)))
                      (outer-height (+ (box-height box) (box-margin-top box)
                                       (box-margin-bottom box)))
                      (baseline (atomic-baseline box))
                      (bstyle (box-style box))
                      (parent-entry (first open))
                      (parent-font (if parent-entry (fourth parent-entry) strut-font))
                      (parent-style (if parent-entry (box-style (first parent-entry)) style))
                      (align (sref bstyle +vertical-align+))
                      (shift (current-shift))
                      (top nil))
                 (setf has-content t)
                 (cond ((eq align :top) (push box top-aligned))
                       ((eq align :bottom) (push box bottom-aligned))
                       ((eq align :middle)
                        (setf top (- (- shift) (/ (clairn/platform:font-x-height parent-font) 2)
                                     (/ outer-height 2))))
                       ((eq align :text-top)
                        (setf top (- (- shift) (clairn/platform:font-ascent parent-font))))
                       ((eq align :text-bottom)
                        (setf top (- (+ (- shift) (clairn/platform:font-descent parent-font))
                                     outer-height)))
                       ((eq align :sub)
                        (setf top (- (+ (- shift) (* 0.2d0 (sref parent-style +font-size+)))
                                     baseline)))
                       ((eq align :super)
                        (setf top (- (- (- shift) (* 0.34d0 (sref parent-style +font-size+)))
                                     baseline)))
                       ((realp align) (setf top (- (- shift) align baseline)))
                       ((pct-p align)
                        (setf top (- (- shift)
                                     (* (pct-value align) 0.01d0
                                        (font-line-height parent-style parent-font))
                                     baseline)))
                       (t (setf top (- (- shift) baseline))))
                 (when top
                   (if (eq (box-kind box) :ruby)
                       ;; a ruby is in the line like the text of its base:
                       ;; its line-height decides, not the box of its glyphs
                       (let ((half (/ (- (font-line-height bstyle (style-font bstyle))
                                         outer-height)
                                      2)))
                         (setf above (max above (- (leading-over half) top))
                               below (max below (+ top outer-height (leading-under half)))))
                       (setf above (max above (- top))
                             below (max below (+ top outer-height)))))
                 (let ((frag (make-frag :kind :atomic :box box :x pen :y (or top 0d0)
                                        :width outer-width :height outer-height
                                        :baseline 0d0 :level (part-level part))))
                   (push frag frags)
                   (note-unit frag nil 0d0 (part-level part)))
                 (incf pen outer-width)))
             (note-unit (frag anchor width level)
               (when bidi-level
                 (push (make-bunit :frag frag :anchor anchor :width width :level level
                                   :boxes (mapcar #'first open))
                       units))))
      ;; inline boxes that were opened on an earlier line continue here
      (dolist (box (reverse (getf (box-plist container) :open-inlines)))
        (open-box box nil))
      (dolist (segment segments)
        (ecase (seg-kind segment)
          (:break
           (let* ((box (seg-box segment))
                  (in-inline (and box (box-parent box)
                                  (eq (box-kind (box-parent box)) :inline)))
                  ;; quirk: a break after content has no height when the
                  ;; box it is in has no text on the line
                  (flat (and *quirks* has-content box
                             (not (if in-inline
                                      (member (box-parent box) text-parents)
                                      root-text)))))
             (cond (flat)
                   ((and *quirks* in-inline)
                    (let* ((pstyle (box-style (box-parent box)))
                           (font (style-font pstyle))
                           (ascent (clairn/platform:font-ascent font))
                           (descent (clairn/platform:font-descent font))
                           (half (/ (- (font-line-height pstyle font) ascent descent) 2)))
                      (note-extent (+ ascent (leading-over half)) (+ descent (leading-under half)) (current-shift))))
                   (t (setf root-text t)))
             (setf has-content t)
             (when (and box (eq (box-kind box) :br))
               ;; a fragment without text marks where the <br> is
               (let* ((font (or (box-font box) strut-font))
                      (ascent (if flat 0d0 (clairn/platform:font-ascent font)))
                      (descent (if flat 0d0 (clairn/platform:font-descent font))))
                 (setf (box-fragments box) '())
                 (let ((frag (make-frag :kind :text :box box :x pen :y (- ascent)
                                        :width 0d0 :height (+ ascent descent) :baseline 0d0
                                        :font font)))
                   (push frag frags)
                   (note-unit frag nil 0d0 (or bidi-level 0)))))))
          ((:word :space :tab)
           (dolist (part (seg-parts segment))
             (ecase (part-kind part)
               (:text (cond ((eq (seg-kind segment) :tab)
                             (setf has-content t root-text t)
                             (note-unit nil nil (part-width part) (part-level part))
                             (incf pen (part-width part)))
                            ;; (the hyphen at the end of the line is
                            ;; outside the inline boxes, as in Chrome)
                            ((part-text part) (setf hyphen part))
                            (t (text-frag part))))
               (:open (open-box (part-box part) t))
               (:close (close-box (part-box part) t))
               (:atomic (atomic part)))))))
      ;; inline boxes still open continue on the next line
      (let ((still-open (mapcar #'first open)))
        (dolist (box still-open) (close-box box nil))
        (when hyphen (text-frag hyphen))
        ;; (also after a forced break: more of them follows)
        (setf (getf (box-plist container) :open-inlines) still-open)))
    ;; right-to-left text: the units in visual order
    (when units
      (setf pen (reorder-line (nreverse units) frags bidi-level)))
    (when (and *quirks* root-text)
      (setf above (max above (+ strut-ascent (leading-over half-leading)))
            below (max below (+ strut-descent (leading-under half-leading)))))
    ;; boxes aligned to the top or bottom of the line may make it taller
    (let ((height (+ above below)))
      (dolist (box (append top-aligned bottom-aligned))
        (setf height (max height (+ (box-height box) (box-margin-top box)
                                    (box-margin-bottom box)))))
      (when (> height (+ above below))
        (setf below (- height above)))
      (unless has-content
        ;; a line with nothing in it (only edges of empty inline boxes)
        (when (or (null frags) (zerop pen))
          (setf height 0d0 above 0d0 below 0d0)
          ;; an inline box that only ends here (after a final line break)
          ;; has no fragment on this line
          (setf frags (delete-if (lambda (f)
                                   (and (eq (frag-kind f) :inline)
                                        (not (frag-first-p f))
                                        (zerop (frag-width f))))
                                 frags))
          ;; and the empty inline boxes on it have no height either
          (dolist (f frags)
            (when (and (eq (frag-kind f) :inline) (zerop (frag-width f)))
              (setf (frag-y f) 0d0 (frag-height f) 0d0)))))
      ;; horizontal alignment
      (let* ((align (sref style +text-align+))
             (free (max 0d0 (- available pen)))
             (rtl (eq (sref style +direction+) :rtl))
             (justified (and (eq align :justify) more-lines (> free 0)
                             (< free (* 0.4d0 available))))
             (offset (cond
                       (justified 0d0)
                       (t (case align
                            ((:center :-webkit-center) (/ free 2))
                            ((:right :-webkit-right) free)
                            ((:left :-webkit-left) 0d0)
                            (:end (if rtl 0d0 free))
                            (:match-parent
                             (let ((parent (box-parent container)))
                               (if (and parent (box-style parent)
                                        (eq (sref (box-style parent) +direction+) :rtl))
                                   free
                                   0d0)))
                            ;; start, and justify on the last line
                            (t (if rtl free 0d0))))))
             (line-x (+ x offset))
             (baseline-y (+ y above))
             (line (make-line :x line-x :y y :width pen :height height
                              :baseline (+ content-y baseline-y))))
        (when justified
          (justify-fragments frags segments free)
          (setf (line-width line) (+ pen free)))
        ;; make the fragments absolute (relative to the container's border box)
        (dolist (f frags)
          (setf (frag-x f) (+ content-x line-x (frag-x f)))
          (case (frag-kind f)
            (:atomic
             (let* ((box (frag-box f))
                    (outer-height (+ (box-height box) (box-margin-top box)
                                     (box-margin-bottom box)))
                    (top (cond ((member box top-aligned) (+ content-y y))
                               ((member box bottom-aligned)
                                (+ content-y y (- height outer-height)))
                               (t (+ content-y baseline-y (frag-y f))))))
               (setf (frag-y f) top
                     (frag-baseline f) (+ content-y baseline-y))
               (setf (box-x box) (+ (frag-x f) (box-margin-left box))
                     (box-y box) (+ top (box-margin-top box)))))
            (t
             (setf (frag-y f) (+ content-y baseline-y (frag-y f))
                   (frag-baseline f) (+ content-y baseline-y (frag-baseline f)))
             (push f (box-fragments (frag-box f))))))
        ;; LINE-X and LINE-BASELINE are relative to the container's border
        ;; box; LINE-Y stays relative to its content box until all the lines
        ;; are made (LAYOUT-INLINE-CONTENT converts it)
        (setf (line-fragments line) (nreverse frags)
              (line-x line) (+ content-x line-x)
              (line-y line) y)
        line))))

(defun justify-fragments (frags segments free)
  "Spread FREE px over the spaces of the line (FRAGS newest first)."
  (let ((spaces (count :space segments :key #'seg-kind)))
    (when (plusp spaces)
      (let ((extra (/ free spaces))
             ;; (left to right: the fragments of a reordered line by x)
             (ordered (if (some (lambda (f) (plusp (frag-level f))) frags)
                          (stable-sort (reverse frags) #'< :key #'frag-x)
                          (reverse frags)))
             (shift 0d0))
        ;; a fragment moves right by the space added before it
        (dolist (f ordered)
          (incf (frag-x f) shift)
          (when (eq (frag-kind f) :text)
            (let* ((text (box-text (frag-box f)))
                   (n (count #\Space text :start (frag-start f) :end (frag-end f))))
              (when (plusp n)
                (incf (frag-width f) (* n extra))
                (setf (getf (box-plist (frag-box f)) :justified) t)
                (incf shift (* n extra))))))))))

;;; ---- ellipsis

(defun note-cut-text (container string start end)
  "Remember that STRING[START,END) of CONTAINER's text is not shown (for
the `shown` command)."
  (when (and container string (< start end))
    (setf (getf (box-plist container) :clamped-text)
          (concat (or (getf (box-plist container) :clamped-text) "")
                  " " (subseq string start end)))))

(defun ellipsize-line (line right always &optional container)
  "Cut the text of LINE so that it ends at RIGHT (a x in the container's
coordinates) with an ellipsis.  ALWAYS: add the ellipsis even when the line
fits (the line is the last one shown of a clamped block)."
  (let* ((frags (line-fragments line))
         (last-text (find :text frags :key #'frag-kind :from-end t)))
    (when last-text
      (let* ((font (frag-font last-text))
             (ellipsis (string (code-char #x2026)))
             (ellipsis-width (clairn/platform:text-width font ellipsis))
             (limit (- right ellipsis-width)))
        (when (or always (> (+ (line-x line) (line-width line)) (+ right 0.5d0)))
          ;; drop the fragments that start beyond the limit, cut the one that crosses it
          (let ((kept '()) (end-x (line-x line)) (owner last-text))
            (dolist (f frags)
              (cond
                ((not (eq (frag-kind f) :text))
                 (when (<= (+ (frag-x f) (frag-width f)) limit)
                   (push f kept)
                   (setf end-x (max end-x (+ (frag-x f) (frag-width f))))))
                ((<= (+ (frag-x f) (frag-width f)) limit)
                 (push f kept)
                 (setf end-x (max end-x (+ (frag-x f) (frag-width f))) owner f))
                ((< (frag-x f) limit)
                 ;; cut: as many characters as fit
                 (let* ((box (frag-box f))
                        (text (box-text box))
                        (ffont (or (frag-font f) font))
                        (cut (frag-start f)) (width 0d0))
                   (when text
                     (loop for i from (frag-start f) below (frag-end f)
                           do (let ((w (clairn/platform:text-width ffont text (frag-start f)
                                                                   (1+ i))))
                                (when (> (+ (frag-x f) w) limit) (return))
                                (setf cut (1+ i) width w))))
                   (note-cut-text container text cut (frag-end f))
                   (setf (frag-end f) cut (frag-width f) width)
                   (push f kept)
                   (setf end-x (max end-x (+ (frag-x f) width)) owner f)))
                (t
                 (note-cut-text container (box-text (frag-box f)) (frag-start f) (frag-end f))
                 (setf (box-fragments (frag-box f))
                       (remove f (box-fragments (frag-box f)))))))
            (let ((dots (make-frag :kind :text :box (frag-box owner) :x end-x
                                   :y (frag-y owner) :width ellipsis-width
                                   :height (frag-height owner)
                                   :baseline (frag-baseline owner)
                                   :text ellipsis :font (frag-font owner))))
              (push dots kept)
              (setf (line-fragments line) (nreverse kept)
                    (line-width line) (- (+ end-x ellipsis-width) (line-x line))))))))))

;;; ---- the inline formatting context of a block container

(defun layout-atomics (segments content-width definite-height)
  "Lay out the atomic inline boxes of SEGMENTS and set the widths that
depend on them."
  (dolist (segment segments)
    (dolist (part (seg-parts segment))
      (when (eq (part-kind part) :atomic)
        (let ((atomic (part-box part)))
          (layout-atomic atomic content-width definite-height)
          (setf (part-width part)
                (+ (box-width atomic) (box-margin-left atomic) (box-margin-right atomic))))))
    (when (eq (seg-kind segment) :word)
      (let ((w 0d0))
        (dolist (part (seg-parts segment)) (incf w (part-width part)))
        (setf (seg-width segment) w)))))

;;; ---- one line of plain text
;;;
;;; Many block containers hold only a short ASCII text on one line (the
;;; items of a list, the cells of a table).  The first of them with a style
;;; and a width is laid out in full; the line it gets is kept as a
;;; template, and the next ones with the same styles and width get a copy
;;; of it where only the text and its width differ (the width is summed as
;;; the parts are: each word, then each space).

(defun plain-text-styles-p (container text content-width)
  "Whether the styles of the block container CONTAINER and of its text box
TEXT lay out a plain text (PLAIN-TEXT-P) that fits on one line as one
text fragment at the start of the line."
  (let ((style (box-style container))
        (tstyle (box-style text))
        (node (box-node container)))
    (and (member (sref tstyle +white-space+) '(:normal :nowrap :pre-line))
         (eq (sref tstyle +text-transform+) :none)
         (eq (sref tstyle +font-variant-caps+) :normal)
         (eq (sref tstyle +word-break+) :normal)
         (zerop (px (sref tstyle +letter-spacing+) 0d0))
         (zerop (px (sref tstyle +word-spacing+) 0d0))
         (eq (sref tstyle +direction+) :ltr)
         (eq (sref tstyle +unicode-bidi+) :normal)
         (eq (sref style +direction+) :ltr)
         (eq (sref style +unicode-bidi+) :normal)
         (member (sref style +text-align+) '(:start :left :-webkit-left :justify))
         (not (eq (sref style +text-overflow+) :ellipsis))
         (eq (sref style +text-box-trim+) :none)
         (not (integerp (sref style +-webkit-line-clamp+)))
         (zerop (px (sref style +text-indent+) content-width))
         (not (and (element-p node)
                   (clairn/dom:name-member (element-local-name node) '("select")))))))

(defun find-text-template (box text content-width cx)
  "The template of the lines of the containers like BOX of a text box with
the style of TEXT (made when there is none yet)."
  (let ((style (box-style box))
        (content-x (box-content-x box))
        (content-y (box-content-y box)))
    (or (find-if (lambda (tt)
                   (and (eq (tt-container-style tt) style)
                        (= (tt-content-width tt) content-width)
                        (= (tt-content-x tt) content-x)
                        (= (tt-content-y tt) content-y)
                        (eql (tt-cx tt) cx)
                        (eq (tt-quirks tt) *quirks*)))
                 (gethash (box-style text) *inline-templates*))
        (let ((tt (make-text-template :container-style style :content-width content-width
                                      :content-x content-x :content-y content-y
                                      :cx cx :quirks *quirks*)))
          (setf (tt-usable tt) (and (plain-text-styles-p box text content-width) t))
          (push tt (gethash (box-style text) *inline-templates*))
          tt))))

(defun note-text-template (tt box text content-width height)
  "Keep the line that the full layout gave BOX as the template TT when it
is one text fragment of all the text of TEXT."
  (let* ((lines (box-lines box))
         (line (first lines))
         (frags (and line (line-fragments line)))
         (frag (first frags)))
    (when (and line (null (rest lines)) frag (null (rest frags))
               (eq (frag-kind frag) :text) (eq (frag-box frag) text)
               (equal (box-fragments text) frags)
               (= (frag-start frag) 0) (= (frag-end frag) (length (box-text text)))
               (null (frag-text frag)) (null (frag-trim frag)) (= (frag-level frag) 0)
               (= (frag-x frag) (line-x line)) (= (frag-width frag) (line-width line))
               (eql (box-baseline box) (line-baseline line))
               (null (getf (box-plist box) :bidi-level))
               (null (getf (box-plist box) :open-inlines))
               (null (box-plist text)))
      ;; (copies: the line may be moved later, as in a table cell)
      (setf (tt-line tt) (let ((copy (copy-line line)))
                           (setf (line-fragments copy) (list (copy-frag frag)))
                           copy)
            (tt-font tt) (box-font text)
            (tt-available tt) (- content-width 0.01d0)
            (tt-height tt) height))))

(defun layout-inline-content (box content-width definite-height fctx cx cy)
  "Lay out the inline-level children of BOX.  Returns the content height."
  (let* ((text (and *inline-templates* (plain-text-box box fctx)))
         (tt (and text (find-text-template box text content-width cx))))
    (if (and tt (tt-usable tt))
        (let ((height (and (tt-line tt) (copy-text-template tt box text))))
          (cond ((null height)
                 (let ((height (layout-inline-content-1 box content-width definite-height
                                                        fctx cx cy)))
                   (unless (tt-line tt)
                     (note-text-template tt box text content-width height)
                     (when (tt-line tt)
                       (setf *last-template* (cons box tt))))
                   height))
                (*verify-inline-templates*
                 (let ((copied (inline-content-state box))
                       (full (layout-inline-content-1 box content-width definite-height
                                                      fctx cx cy)))
                   (unless (and (eql full height) (equalp copied (inline-content-state box)))
                     (error "The line of ~S made from a template differs: ~S instead of ~S"
                            box copied (inline-content-state box)))
                   (setf *last-template* (cons box tt))
                   full))
                (t (setf *last-template* (cons box tt))
                   height)))
        (layout-inline-content-1 box content-width definite-height fctx cx cy))))
(setf *layout-inline-content* #'layout-inline-content)

;;; ---- text-wrap-style: balance
;;;
;;; As Chrome: the lines before the first forced break are balanced when
;;; there are 2 to +BALANCE-MAX-LINES+ of them and no word is wider than
;;; its line.  The breaks are chosen as Chrome's ScoreLineBreaker does
;;; (the least sum of the squares of the room left on the lines, with
;;; penalties for hyphens and for a last word alone on its line); when that
;;; does not apply, the narrowest width that keeps the number of the lines
;;; is bisected (only without forced breaks and floats, as Chrome).

(defconstant +balance-max-lines+ 6
  "Chrome balances only this many lines or fewer.")

(defstruct (break-candidate (:conc-name bc-)
                            (:constructor make-break-candidate
                                (if-break no-break &optional hyphenated)))
  (if-break 0d0 :type double-float)   ; where a line ending here ends
  (no-break 0d0 :type double-float)   ; where the next line starts
  (penalty 0d0 :type double-float)
  (hyphenated nil))

(defun break-candidates (segments)
  "The places where the lines of SEGMENTS before the first forced break may
break, in a vector between the start and the end, or NIL when they are
not known (a tab)."
  (let ((candidates (list (make-break-candidate 0d0 0d0)))
        (x 0d0) (end 0d0) (previous nil))
    (dolist (segment segments)
      (case (seg-kind segment)
        (:word
         (when (and previous
                    (or (seg-wrap segment)
                        (and (eq (seg-kind previous) :space) (seg-wrap previous))))
           (let ((hyphen (and (eq (seg-kind previous) :word) (soft-hyphen-end previous))))
             (push (make-break-candidate (if hyphen (+ end (part-width hyphen)) end) x
                                         (and hyphen t))
                   candidates)))
         (incf x (seg-width segment))
         (setf end x previous segment))
        (:space
         ;; (the spaces at the start are dropped)
         (when previous
           (incf x (seg-width segment))
           (setf previous segment)))
        (:tab (return-from break-candidates nil))
        ((:break :block) (return))))
    (push (make-break-candidate end x) candidates)
    (coerce (nreverse candidates) 'vector)))

(defun score-line-breaks (candidates line-count fit content-width font-size justify)
  "The widths of the lines that Chrome's ScoreLineBreaker chooses to
balance the lines at CANDIDATES (BREAK-CANDIDATES), or NIL when it does
not apply or makes other than LINE-COUNT lines.  FIT gives the width that
the line of an index (from 0) fits in."
  (let ((n (length candidates)))
    ;; (at least 3 places to break, between the 2 ends)
    (when (< n 5)
      (return-from score-line-breaks nil))
    (let* ((width-times-font-size (* (max content-width 0d0) font-size))
           (hyphen-penalty (if justify (/ width-times-font-size 2) (* width-times-font-size 2)))
           (line-penalty (if justify 0d0 (* hyphen-penalty 2)))
           (overfull 1d12)
           (scores (make-array n :element-type 'double-float :initial-element 0d0))
           (previous (make-array n :element-type 'fixnum :initial-element 0))
           (line-index (make-array n :element-type 'fixnum :initial-element 0))
           (active 0))
      (loop for c across candidates
            when (bc-hyphenated c) do (setf (bc-penalty c) hyphen-penalty))
      ;; a last word alone on its line (and the hyphenated parts before it)
      (loop for i from (- n 2) downto 0
            for c = (aref candidates i)
            do (incf (bc-penalty c) 10000d0)
            while (bc-hyphenated c))
      (loop for end from 1 below n
            do (let* ((end-candidate (aref candidates end))
                      (best most-positive-double-float)
                      (best-previous 0)
                      (last-line (aref line-index active))
                      (available (funcall fit last-line))
                      (start-edge (- (bc-if-break end-candidate) available))
                      (best-hope 0d0))
                 (loop for start from active below end
                       do (let ((line (aref line-index start)))
                            (when (/= line last-line)
                              (setf last-line line)
                              (let ((new (funcall fit line)))
                                (when (/= new available)
                                  (setf available new
                                        start-edge (- (bc-if-break end-candidate) available)
                                        best-hope 0d0)))))
                          (unless (>= (+ (aref scores start) best-hope) best)
                            (let* ((delta (- (bc-no-break (aref candidates start)) start-edge))
                                   (width-score (if (< delta 0) overfull (* delta delta)))
                                   (score (+ (aref scores start) width-score)))
                              (if (< delta 0)
                                  (setf active (1+ start))
                                  (setf best-hope width-score))
                              (when (<= score best)
                                (setf best score best-previous start)))))
                 (setf (aref scores end) (+ best (bc-penalty end-candidate) line-penalty)
                       (aref previous end) best-previous
                       (aref line-index end) (1+ (aref line-index best-previous)))))
      (when (= (aref line-index (1- n)) line-count)
        (let ((widths '()))
          (do ((i (1- n) (aref previous i)))
              ((zerop i))
            (push (- (bc-if-break (aref candidates i))
                     (bc-no-break (aref candidates (aref previous i))))
                  widths))
          widths)))))

(defun balance-room (box segments content-width fctx definite-height cx cy)
  "The ROOM of BUILD-LINES for the lines of BOX with text-wrap-style:
balance, or NIL."
  (unless (style-wraps-p (box-style box))
    (return-from balance-room nil))
  (let* ((style (box-style box))
         (strut-font (style-font style))
         (strut-height (font-line-height style strut-font))
         (text-indent (px (sref style +text-indent+) content-width))
         (floats (and fctx (copy-float-context fctx))))
    ;; (the floats are placed in copies; they are laid out first, as
    ;; BUILD-LINES does not when it only counts)
    (dolist (segment segments)
      (when (eq (seg-kind segment) :float)
        (layout-float (seg-box segment) content-width definite-height)))
    (multiple-value-bind (lines total overflowed)
        (build-lines box segments content-width floats definite-height cx cy
                     :count +balance-max-lines+)
      (when (or overflowed (not (<= 2 lines +balance-max-lines+)))
        (return-from balance-room nil))
      (flet ((line-width (index)
               ;; (lines of the height of the strut)
               (multiple-value-bind (l r)
                   (float-edges floats (+ cy (* index strut-height)) strut-height
                                cx (+ cx content-width))
                 (- r l)))
             (try (width)
               (build-lines box segments content-width
                            (and fctx (copy-float-context fctx)) definite-height cx cy
                            :room width :count lines)))
        (let ((candidates (break-candidates segments)))
          (or (and candidates
                   (score-line-breaks
                    candidates lines
                    (lambda (index)
                      (+ (max 0d0 (- (line-width index) (if (zerop index) text-indent 0d0)))
                         (/ 1d0 64)))
                    content-width (clairn/platform:font-size strut-font)
                    (eq (sref style +text-align+) :justify)))
              ;; Chrome bisects only without forced breaks, floats and
              ;; blocks in the line, with the width of the line in
              ;; layout units (1/64 px) and to 1px
              (and (notany (lambda (s) (member (seg-kind s) '(:break :float :block))) segments)
                   (loop for index below lines
                         always (= (line-width index) content-width))
                   (flet ((unit (x) (/ (floor (* x 64)) 64d0)))
                     (let ((upper (unit content-width))
                           (lower (/ (round (* (/ total lines) 0.8d0 64)) 64d0)))
                       (loop while (< (+ lower 1) upper)
                             do (let ((middle (unit (/ (+ upper lower) 2))))
                                  (multiple-value-bind (n width overflowed) (try middle)
                                    (declare (ignore width))
                                    (if (or overflowed (> n lines))
                                        (setf lower middle)
                                        (setf upper middle)))))
                       upper)))))))))

(defun layout-inline-content-1 (box content-width definite-height fctx cx cy)
  "Lay out the inline-level children of BOX.  Returns the content height."
  ;; atomic inlines are laid out first: the lines need their sizes
  (setf (getf (box-plist box) :open-inlines) nil)
  (let ((segments (collect-segments box content-width)))
    (layout-atomics segments content-width definite-height)
    (let ((lines (build-lines box segments content-width fctx definite-height cx cy
                              :room (and (eq (sref (box-style box) +text-wrap-style+) :balance)
                                         (balance-room box segments content-width fctx
                                                       definite-height cx cy))))
           (height 0d0)
           (content-y (box-content-y box)))
      (dolist (line lines)
        (setf height (max height (+ (line-y line) (line-height line))))
        ;; to border-box coordinates
        (incf (line-y line) content-y))
      ;; fragments were collected newest first
      (labels ((fix (b)
                 (when (box-fragments b)
                   (setf (box-fragments b) (nreverse (box-fragments b))))
                 (when (member (box-kind b) '(:inline))
                   (dolist (c (box-children b)) (fix c)))))
        (dolist (child (box-children box)) (fix child)))
      ;; -webkit-line-clamp: only the first lines, the last one ending in "…"
      (let* ((state *line-clamp*)
             (clamp (and state (first state))))
        (when (and clamp (plusp clamp) lines (<= (length lines) clamp))
          ;; the lines left to show are in later boxes
          (decf (first state) (length lines))
          (when (zerop (first state))
            (let ((last (lastcar lines)))
              (setf (second state) (+ cy (- (+ (line-y last) (line-height last)) content-y))))))
        (when (and clamp (plusp clamp) (> (length lines) clamp))
          ;; (the text of the last line shown and of the lines left out is
          ;; kept, for the `shown` command)
          (setf (getf (box-plist box) :clamped-text)
                (with-output-to-string (out)
                  (dolist (line (nthcdr (1- clamp) lines))
                    (write-char #\Space out)
                    (dolist (f (line-fragments line))
                      (when (and (eq (frag-kind f) :text) (box-text (frag-box f)))
                        (write-string (box-text (frag-box f)) out
                                      :start (frag-start f) :end (frag-end f)))))))
          (dolist (line (nthcdr clamp lines))
            (dolist (f (line-fragments line))
              (setf (box-fragments (frag-box f)) (remove f (box-fragments (frag-box f))))))
          (setf lines (subseq lines 0 clamp))
          (let ((last (lastcar lines)))
            (ellipsize-line last (+ (box-content-x box) content-width) t)
            (setf height (- (+ (line-y last) (line-height last)) content-y))
            (setf (first state) 0
                  (second state) (+ cy height)))))
      ;; text-overflow: ellipsis on lines that are cut off
      (when (and (eq (sref (box-style box) +text-overflow+) :ellipsis)
                 (not (eq (sref (box-style box) +overflow-x+) :visible)))
        (dolist (line lines)
          (when (> (+ (line-x line) (line-width line))
                   (+ (box-content-x box) content-width 0.5d0))
            (ellipsize-line line (+ (box-content-x box) content-width) nil box))))
      (setf (box-lines box) lines)
      (setf height (trim-text-box box lines height content-y))
      (setf (box-baseline box) (and lines (line-baseline (first lines))))
      (setf (getf (box-plist box) :bottom-margin) nil)
      height)))

(defun trim-text-box (box lines height content-y)
  "text-box-trim: cut the space above the first line down to the over edge
of the font (text-box-edge) and the space below the last line up to the
under edge.  Returns the content height."
  (let* ((style (box-style box))
         (trim (sref style +text-box-trim+)))
    (if (or (eq trim :none) (null lines))
        height
        (let* ((edge (sref style +text-box-edge+))
               (font (style-font style))
               (over (case (if (consp edge) (first edge) :text)
                       (:cap (clairn/platform:font-cap-height font))
                       (:ex (clairn/platform:font-x-height font))
                       (t (clairn/platform:font-ascent font))))
               (under (case (if (consp edge) (second edge) :text)
                        (:alphabetic 0d0)
                        (t (clairn/platform:font-descent font)))))
          (when (member trim '(:trim-start :trim-both))
            (let ((cut (- (line-baseline (first lines)) over content-y)))
              (unless (zerop cut)
                (shift-cell-contents box (- cut))
                (decf height cut))))
          (when (member trim '(:trim-end :trim-both))
            (setf height (- (+ (line-baseline (lastcar lines)) under) content-y)))
          (max 0d0 height)))))

;;; ---- intrinsic widths

(defun inline-intrinsic-widths (box)
  "Min-content and max-content widths of the inline content of BOX."
  (let ((segments (let ((*measuring-only* t)) (collect-segments box 0d0)))
        (min 0d0) (max 0d0) (line 0d0) (run 0d0) (trailing 0d0) (run-trailing 0d0)
        ;; the text-indent of the first line widens its first run and the
        ;; line (a percentage counts as zero, as Chrome)
        (run-indent (px (sref (box-style box) +text-indent+) 0d0))
        (line-indent (px (sref (box-style box) +text-indent+) 0d0)))
    ;; RUN: the unbreakable run in progress (no-wrap segments stick together);
    ;; a collapsible space at its end hangs and does not count
    (flet ((end-run ()
             ;; (an empty run before the first word keeps the indent)
             (unless (and (zerop run) (zerop run-trailing))
               (setf min (max min (+ (- run run-trailing) run-indent))
                     run 0d0 run-trailing 0d0 run-indent 0d0)))
           (end-line () (setf max (max max (+ (- line trailing) line-indent))
                              line 0d0 trailing 0d0 line-indent 0d0)))
      (dolist (segment segments)
        (ecase (seg-kind segment)
          (:break (end-run) (end-line))
          ((:space :tab)
           (cond ((seg-wrap segment) (end-run))
                 (t (incf run (seg-width segment))
                    (setf run-trailing (if (seg-preserve segment) 0d0 (seg-width segment)))))
           (unless (and (zerop line) (not (seg-preserve segment)))
             (incf line (seg-width segment))
             (setf trailing (if (seg-preserve segment) 0d0 (seg-width segment)))))
          (:word
           (let ((width 0d0) (min-width 0d0))
             (dolist (part (seg-parts segment))
               (cond ((eq (part-kind part) :atomic)
                      (let ((atomic (part-box part)))
                        (setf (part-width part) (atomic-intrinsic-width atomic))
                        ;; (an image with a percentage max-width can shrink)
                        (incf min-width (if (eq (box-kind atomic) :ruby)
                                            (part-width part)
                                            (min (part-width part)
                                                 (outer-intrinsic-width atomic :min))))))
                     (t (incf min-width (part-width part))))
               (incf width (part-width part)))
             (cond ((seg-wrap segment)
                    (end-run)
                    (setf run min-width)
                    (when (member (seg-splittable segment) '(t :fill))
                      ;; may break anywhere: the widest character counts
                      (setf run (min run (widest-char-width segment)))))
                   (t (incf run min-width)))
             (incf line width)
             ;; (a space before the end of an inline box still hangs)
             (unless (box-edges-only-p segment)
               (setf run-trailing 0d0 trailing 0d0))))
          (:float
           (let ((w (outer-intrinsic-width (seg-box segment) :max)))
             (setf min (max min (outer-intrinsic-width (seg-box segment) :min)))
             (incf line w)))
          (:positioned nil)
          (:block
           (end-run) (end-line)
           (setf min (max min (outer-intrinsic-width (seg-box segment) :min))
                 max (max max (outer-intrinsic-width (seg-box segment) :max))))))
      (end-run) (end-line))
    ;; rounded up to 1/64px, as Chrome keeps them (LayoutUnit): a
    ;; percentage of the width they give (max-width: 100%), which is cut
    ;; down to 1/64px, still holds the text
    (flet ((up (x) (/ (fceiling (* x 64d0)) 64d0)))
      (values (up min) (up max)))))
(setf *inline-intrinsic-widths* #'inline-intrinsic-widths)

(defun widest-char-width (segment)
  "The widest character of SEGMENT, with the space of text-autospace next
to it (as Chrome counts it)."
  (let ((widest 0d0) (lead 0d0))
    (dolist (part (seg-parts segment) widest)
      (case (part-kind part)
        (:text
         (let* ((box (part-box part)) (font (text-part-font part)) (text (box-text box))
                (end (part-end part)))
           (if (= (part-start part) end)
               ;; the space at the start of a box: before the next character
               (incf lead (part-autospace part))
               (loop for i from (part-start part) below end
                     do (setf widest (max widest
                                          (+ (clairn/platform:char-width font (char text i))
                                             lead
                                             (if (= i (1- end)) (part-autospace part) 0d0)))
                              lead 0d0)))))
        (:atomic (setf widest (max widest (part-width part))))))))

(defun atomic-intrinsic-width (box)
  "The outer max-content width of the atomic inline BOX."
  (if (eq (box-kind box) :ruby)
      (progn (layout-ruby box 0d0) (box-width box))
      (outer-intrinsic-width box :max)))
