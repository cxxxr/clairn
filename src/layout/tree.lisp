;;;; Building the box tree from the styled DOM.

(defpackage :clairn/layout/tree
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:%make-box #:box #:box-children #:box-fragments #:box-image
                #:box-kind #:box-max-content #:box-min-content #:box-node #:box-parent #:box-plist
                #:box-pseudo #:box-style #:box-text #:copy-box #:inline-level-p #:sref #:style-font)
  (:import-from :clairn/css #:+aspect-ratio+ #:+border-bottom-color+ #:+border-bottom-style+
                #:+border-bottom-width+ #:+border-left-color+ #:+border-left-style+
                #:+border-left-width+ #:+border-right-color+ #:+border-right-style+
                #:+border-right-width+ #:+border-top-color+ #:+border-top-style+
                #:+border-top-width+ #:+box-sizing+ #:+contain-intrinsic-height+
                #:+contain-intrinsic-width+ #:+container-type+ #:+content+ #:+content-visibility+
                #:+counter-increment+ #:+counter-reset+ #:+direction+ #:+display+ #:+float+
                #:+font-size+ #:+height+ #:+list-style-image+ #:+list-style-position+
                #:+list-style-type+ #:+margin-left+ #:+margin-right+ #:+overflow-x+ #:+overflow-y+
                #:+padding-bottom+ #:+padding-left+ #:+padding-right+ #:+padding-top+ #:+position+
                #:+state-focus+ #:+white-space+ #:+width+ #:+writing-mode+ #:container-known-axes
                #:container-size-type #:css-url-p #:css-url-resolution #:css-url-string
                #:engine-anonymous-styles #:engine-scripting #:initial-style #:make-color
                #:principal-writing-mode #:pseudo-may-have-content-p #:pseudo-style
                #:vertical-writing-mode-p)
  (:import-from :clairn/dom #:child-elements #:children #:do-descendants #:document-element
                #:document-fragment-host #:document-fragment-p #:element-box #:element-local-name
                #:element-namespace #:element-p #:element-state #:element-style
                #:element-template-content #:get-attribute #:has-attribute #:name-member
                #:node-document #:node-parent #:node-plist #:node-root #:text-content #:text-data
                #:text-p #:top-layer)
  (:import-from :clairn/platform)
  (:import-from :clairn/css/cascade)
  (:import-from :clairn/native-element)
  (:export #:*anonymous-styles* #:*counters-used* #:*cv-forced* #:*cv-stacking* #:*engine*
           #:*focused-field* #:*image-source* #:*list-ordinals* #:*quirks* #:*quote-depth*
           #:*quotes-used* #:*top-layer* #:anonymous-style #:anonymous-style-cache #:build-box-tree
           #:build-element #:collapsible-white-space-p #:contained-axes #:control-checked-p
           #:control-input-type #:control-natural-size #:control-value-string #:cv-auto-elements
           #:date-input-type #:html-element-named #:listbox-rows #:make-box #:option-chosen-p
           #:out-of-flow-p #:script-control-value #:size-contained-p #:whitespace-only-p))
(in-package :clairn/layout/tree)

(defvar *quirks* nil "True when the document being laid out is in quirks mode.")

(declaim (inline table-part-p))

(defvar *engine* nil "The style engine of the document being laid out.")

(defvar *image-source* nil
  "A function of an element (img, input type=image ...) that returns its
decoded CLAIRN/PLATFORM:IMAGE, or NIL when it has none (yet).")

(defvar *focused-field* nil
  "The box of the one-line text field or the textarea that has the focus:
once laid out, it scrolls to show the caret (SCROLL-TEXT-FIELD,
SCROLL-TEXT-AREA).")

(defvar *anonymous-styles* nil "Cache: parent style -> style of its anonymous boxes.")

(defun anonymous-style-cache ()
  "The *ANONYMOUS-STYLES* of a layout, kept in the style engine from one
layout to the next: a computed style is not changed after it is made (a new
style is a new vector), so the anonymous style of a style stays right.
Emptied when it grows large (the styles of elements that went or were
restyled stay in it until then)."
  (if *engine*
      (let ((table (or (clairn/css:engine-anonymous-styles *engine*)
                       (setf (clairn/css:engine-anonymous-styles *engine*)
                             (make-hash-table :test 'eq)))))
        (when (> (hash-table-count table) 20000)
          (clrhash table))
        table)
      (make-hash-table :test 'eq)))

(defun anonymous-style (parent-style)
  "The style of an anonymous box inside a box with PARENT-STYLE."
  (or (gethash parent-style *anonymous-styles*)
      (setf (gethash parent-style *anonymous-styles*)
            (clairn/css/cascade::inherit-style parent-style))))

(defun make-box (kind node style &optional pseudo)
  (%make-box :kind kind :node node :style style :pseudo pseudo))

(defun add-child (parent child)
  (setf (box-parent child) parent)
  (push child (box-children parent))
  child)

(defun html-element-named (node &rest names)
  (and (element-p node)
       (eq (clairn/dom:element-namespace node) :html)
       (clairn/dom:name-member (element-local-name node) names)))

(defun replaced-element-p (element)
  (or (clairn/native-element:native-element-p element)
      (html-element-named element "img" "video" "iframe" "embed" "object" "audio")
      ;; (when scripting is disabled a canvas is its fallback content, as
      ;; Chrome: an ordinary element)
      (and (html-element-named element "canvas")
           (or (null *engine*) (clairn/css:engine-scripting *engine*)))
      (and (eq (clairn/dom:element-namespace element) :svg)
           (string= (element-local-name element) "svg"))
      (and (html-element-named element "input")
           (ascii-equal (or (get-attribute element "type") "") "image"))))

(defun script-control-value (element default)
  "The value of a text control: what scripts or the user set (clairn/script
keeps it in the plist of the element), else DEFAULT.  (The caret is drawn
by the browser over the text: CONTROL-CARET-RECT.)"
  (let ((plist (clairn/dom:node-plist element)))
    (if (getf plist :dirty-value) (getf plist :value) default)))

(defun control-input-type (element)
  "The type of the input ELEMENT, in lower case (\"text\" when missing)."
  (ascii-downcase (or (get-attribute element "type") "text")))

(defun control-checked-p (element)
  "True when the checkbox or radio button ELEMENT is checked: the state
that scripts and the user set (clairn/script), else the attribute."
  (let ((state (getf (clairn/dom:node-plist element) :checked :default)))
    (if (eq state :default)
        (clairn/dom:has-attribute element "checked")
        (eq state :yes))))

(defun control-value-string (element)
  "The value of the input ELEMENT: what scripts or the user set, else the
value attribute (or NIL)."
  (let ((plist (clairn/dom:node-plist element)))
    (if (getf plist :dirty-value) (getf plist :value) (get-attribute element "value"))))

(defun listbox-rows (element)
  "When the select ELEMENT is shown as a list box (multiple, or a size
above 1): the number of rows it shows.  Else NIL."
  (when (html-element-named element "select")
    (let* ((attr (get-attribute element "size"))
           (size (and attr (parse-integer attr :junk-allowed t))))
      (cond ((and size (> size 1)) size)
            ((clairn/dom:has-attribute element "multiple") 4)
            (t nil)))))

(defun option-chosen-p (option)
  "True when OPTION is selected (as scripts and the user left it, else its
selected attribute)."
  (let ((state (getf (clairn/dom:node-plist option) :selected :default)))
    (if (eq state :default)
        (clairn/dom:has-attribute option "selected")
        (eq state :yes))))

;;; ---- date and time inputs
;;;
;;; Chrome (in Japanese, as navigator.language says) shows the fields of a
;;; date or a time with separators, then a calendar or a clock icon.

(defparameter +date-input-types+ '("date" "time" "datetime-local" "month" "week"))

(defun date-input-type (element)
  "The type of the input ELEMENT when it is a date or a time input, else NIL."
  (and (html-element-named element "input")
       (let ((type (control-input-type element)))
         (and (member type +date-input-types+ :test #'string=) type))))

(defun digits-at (value start end)
  "The digits of VALUE from START to END (a string), or NIL."
  (and (<= end (length value))
       (loop for i from start below end always (digit-char-p (char value i)))
       (subseq value start end)))

(defun date-value-parts (value)
  "YEAR MONTH DAY of a valid date string (yyyy-mm-dd, the year of four
or more digits), or NIL."
  (let ((dash (and value (position #\- value))))
    (when (and dash (>= dash 4) (= (length value) (+ dash 6))
               (char= (char value (+ dash 3)) #\-))
      (let ((year (digits-at value 0 dash))
            (month (digits-at value (+ dash 1) (+ dash 3)))
            (day (digits-at value (+ dash 4) (+ dash 6))))
        (and year month day
             (<= 1 (parse-integer month) 12) (<= 1 (parse-integer day) 31)
             (list year month day))))))

(defun time-value-parts (value)
  "HOUR MINUTE [SECOND] of a valid time string (hh:mm[:ss[.sss]]), or NIL."
  (when (and value (>= (length value) 5) (char= (char value 2) #\:))
    (let ((hour (digits-at value 0 2)) (minute (digits-at value 3 5)))
      (when (and hour minute (< (parse-integer hour) 24) (< (parse-integer minute) 60))
        (cond ((= (length value) 5) (list hour minute))
              ((and (>= (length value) 8) (char= (char value 5) #\:)
                    (digits-at value 6 8))
               (list hour minute (subseq value 6 8))))))))

(defun date-input-fields (type value)
  "What a date or time input of TYPE with VALUE shows: a list of strings,
the fields and the separators between them alternating (a field first)."
  (flet ((date-part (parts)
           (if parts
               (list (first parts) "/" (second parts) "/" (third parts))
               (list " 年 " "/" "月" "/" "日")))
         (time-part (parts)
           (cond ((null parts) (list "--" ":" "--"))
                 ((third parts) (list (first parts) ":" (second parts) ":" (third parts)))
                 (t (list (first parts) ":" (second parts))))))
    (cond
      ((string= type "date") (date-part (date-value-parts value)))
      ((string= type "time") (time-part (time-value-parts value)))
      ((string= type "datetime-local")
       (let ((at (and value (position-if (lambda (c) (member c '(#\T #\Space))) value))))
         (let ((d (and at (date-value-parts (subseq value 0 at))))
               (h (and at (time-value-parts (subseq value (1+ at))))))
           (if (and d h)
               (append (date-part d) (list " ") (time-part h))
               (append (date-part nil) (list " ") (time-part nil))))))
      ((string= type "month")
       (let ((parts (and value (date-value-parts (concat value "-01")))))
         (if parts
             (list (first parts) "年" (second parts) "月")
             (list "----" "年" "--" "月"))))
      (t                                ; week: yyyy-Www
       (let* ((dash (and value (position #\- value)))
              (year (and dash (>= dash 4) (digits-at value 0 dash)))
              (week (and year (= (length value) (+ dash 4))
                         (char= (char value (1+ dash)) #\W)
                         (digits-at value (+ dash 2) (+ dash 4)))))
         (if (and week (<= 1 (parse-integer week) 53))
             (list year "年第" week "週")
             (list "----" "年第" "--" "週")))))))

(defun date-input-text (element)
  "The text that the date or time input ELEMENT shows."
  (apply #'concat (date-input-fields (date-input-type element)
                                     (control-value-string element))))

(defun date-input-indicator-width (type font-size)
  "The width of the picker icon of a date or time input of TYPE, with its
padding and margin (Chrome's ::-webkit-calendar-picker-indicator)."
  (if (string= type "time") 28d0 (+ font-size 4d0)))

(defun date-input-width (element font font-size)
  "The content width of the date or time input ELEMENT in FONT (as Chrome:
each field has 1px of padding on each side, the year has room for six
digits, then the icon)."
  (let* ((type (date-input-type element))
         (value (control-value-string element))
         ;; the placeholders (as wide as the digits); a time with seconds
         ;; has a field for them
         (fields (append (date-input-fields type nil)
                         (when (and (member type '("time" "datetime-local") :test #'string=)
                                    (= (length (date-input-fields type value))
                                       (+ 2 (length (date-input-fields type nil)))))
                           (list ":" "--"))))
         (width (+ (loop for (field separator) on fields by #'cddr
                         sum (+ (clairn/platform:text-width font field) 2d0)
                         when separator sum (clairn/platform:text-width font separator))
                   (if (string= type "time") 0d0 (clairn/platform:text-width font "00")))))
    (+ (fceiling (- width 0.001d0)) (date-input-indicator-width type font-size))))

(defun build-date-input-fields (box element style)
  "Give the date or time input BOX (of ELEMENT) its fields, each in an
anonymous inline box with 1px of padding on each side (as Chrome's
::-webkit-datetime-edit-*-field), and the separators between them."
  (let ((field-style (clairn/css/cascade::inherit-style style)))
    (setf (sref field-style +padding-left+) 1d0
          (sref field-style +padding-right+) 1d0)
    (loop for (field separator) on (date-input-fields (date-input-type element)
                                                      (control-value-string element))
            by #'cddr
          do (let ((inline (make-box :inline nil field-style)))
               (add-child inline (make-text-box field style))
               (add-child box inline))
             (when separator
               (add-child box (make-text-box separator style))))))

(defun form-control-text (element)
  "The text shown in a form control, or NIL when it shows its children.
Second value: true when it is the placeholder."
  (cond
    ((html-element-named element "input")
     (let ((type (ascii-downcase (or (get-attribute element "type") "text"))))
       (cond ((member type +date-input-types+ :test #'string=)
              (date-input-text element))
             ((member type '("checkbox" "radio" "range" "color" "hidden" "image" "file")
                      :test #'string=)
              ;; (painted by clairn/paint; a file input gets a button and a status)
              "")
             ((member type '("submit" "reset" "button") :test #'string=)
              (or (get-attribute element "value")
                  (cond ((string= type "submit") "送信") ((string= type "reset") "リセット")
                        (t ""))))
             (t (let ((value (script-control-value element (get-attribute element "value"))))
                  (if (and value (plusp (length value)))
                      (if (string= type "password")
                          (make-string (length value) :initial-element (code-char #x2022))
                          value)
                      (values (or (get-attribute element "placeholder") "") t)))))))
    ((html-element-named element "textarea")
     (let ((text (script-control-value element (clairn/dom:text-content element))))
       (if (plusp (length text))
           text
           (values (or (get-attribute element "placeholder") "") t))))
    ((html-element-named element "progress" "meter")
     ;; (painted by clairn/paint: the contents are not shown)
     "")
    ((listbox-rows element)
     ;; a list box shows its options
     nil)
    ((html-element-named element "select")
     (let ((selected nil) (first nil))
       (clairn/dom:do-descendants (d element)
         (when (html-element-named d "option")
           (unless first (setf first d))
           (when (and (null selected)
                      (let ((state (getf (clairn/dom:node-plist d) :selected :default)))
                        (if (eq state :default)
                            (clairn/dom:has-attribute d "selected")
                            (eq state :yes))))
             (setf selected d))))
       (let ((option (or selected first)))
         (if option
             (collapse-ascii-whitespace
              (or (get-attribute option "label") (clairn/dom:text-content option)))
             ""))))
    (t nil)))

(defun display-kind (display)
  (ecase display
    ((:block :flow-root :list-item) :block)
    (:inline :inline)
    (:inline-block :inline-block)
    (:flex :flex) (:inline-flex :inline-flex)
    (:grid :grid) (:inline-grid :inline-grid)
    (:table :table) (:inline-table :inline-table)
    ((:table-row-group :table-header-group :table-footer-group) :table-row-group)
    (:table-row :table-row)
    (:table-cell :table-cell)
    (:table-caption :table-caption)
    (:table-column :table-column)
    (:table-column-group :table-column-group)
    (:ruby :ruby)
    (:ruby-text :ruby-text)
    ((:ruby-base :ruby-text-container :ruby-base-container) :inline)
    (:contents :contents)))

;;; ---- list markers

(defun roman-numeral (n upper)
  (if (or (< n 1) (> n 3999))
      (format nil "~D" n)
      (let ((s (format nil "~@R" n)))
        (if upper s (ascii-downcase s)))))

(defun alphabetic-numeral (n first-char)
  (if (< n 1)
      (format nil "~D" n)
      (let ((chars '()))
        (loop while (> n 0)
              do (decf n)
                 (push (code-char (+ (char-code first-char) (mod n 26))) chars)
                 (setf n (floor n 26)))
        (coerce chars 'string))))

(defun cjk-numeral (n)
  (let ((digits "〇一二三四五六七八九"))
    (cond ((< n 0) (format nil "~D" n))
          ((< n 10) (string (char digits n)))
          ((< n 100)
           (concat (if (>= n 20) (string (char digits (floor n 10))) "")
                   "十"
                   (if (zerop (mod n 10)) "" (string (char digits (mod n 10))))))
          (t (format nil "~D" n)))))

(defun counter-text (value type)
  (case type
    (:decimal (format nil "~D" value))
    (:decimal-leading-zero (format nil "~2,'0D" value))
    (:lower-roman (roman-numeral value nil))
    (:upper-roman (roman-numeral value t))
    ((:lower-alpha :lower-latin) (alphabetic-numeral value #\a))
    ((:upper-alpha :upper-latin) (alphabetic-numeral value #\A))
    (:lower-greek (if (<= 1 value 24)
                      (string (code-char (+ #x3B0 value (if (> value 17) 1 0))))
                      (format nil "~D" value)))
    ((:cjk-decimal :cjk-ideographic :japanese-informal :japanese-formal
      :trad-chinese-informal :simp-chinese-informal)
     (cjk-numeral value))
    (:hiragana (if (<= 1 value 46)
                   (string (char "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをん" (1- value)))
                   (format nil "~D" value)))
    (:katakana (if (<= 1 value 46)
                   (string (char "アイウエオカキクケコサシスセソタチツテトナニヌネノハヒフヘホマミムメモヤユヨラリルレロワヲン" (1- value)))
                   (format nil "~D" value)))
    (:disc "•") (:circle "◦") (:square "▪")
    (:disclosure-closed "▸") (:disclosure-open "▾")
    (:none "")
    (t (format nil "~D" value))))

(defun marker-text (type ordinal)
  "The text of a list marker, with its suffix; NIL for no marker."
  (cond ((stringp type) type)
        ((eq type :none) nil)
        ((member type '(:disc :circle :square :disclosure-closed :disclosure-open))
         (concat (counter-text ordinal type) " "))
        ((member type '(:cjk-decimal :cjk-ideographic :japanese-informal :japanese-formal
                        :hiragana :katakana :trad-chinese-informal :simp-chinese-informal))
         (concat (counter-text ordinal type) "、"))
        (t (concat (counter-text ordinal type) ". "))))

(defvar *list-ordinals* nil
  "During a layout (LAYOUT-DOCUMENT, RELAYOUT-PARTS), a hash table: list
element -> hash table of its items -> their numbers, computed once for all
the items of the list (each item scanning those before it is quadratic).")

(defun list-ordinals (list)
  "A hash table: the list items of LIST (the children whose display is
list-item) -> their numbers."
  (let* ((reversed (and (html-element-named list "ol")
                        (clairn/dom:has-attribute list "reversed")))
         (items (and (element-p list)
                     (remove-if-not
                      (lambda (c)
                        (and (element-style c)
                             (eq (sref (element-style c) +display+) :list-item)))
                      (clairn/dom:child-elements list))))
         (start (let ((v (and (html-element-named list "ol") (get-attribute list "start"))))
                  (or (and v (parse-integer v :junk-allowed t))
                      (if reversed (length items) 1))))
         (value start)
         (table (make-hash-table :test 'eq)))
    (dolist (item items (progn (setf (gethash :end table) value) table))
      (let ((explicit (and (html-element-named item "li")
                           (let ((v (get-attribute item "value")))
                             (and v (parse-integer v :junk-allowed t))))))
        (when explicit (setf value explicit))
        (setf (gethash item table) value)
        (if reversed (decf value) (incf value))))))

(defun list-item-ordinal (element)
  "The number of the list item ELEMENT in its list."
  (let* ((list (node-parent element))
         (table (if *list-ordinals*
                    (or (gethash list *list-ordinals*)
                        (setf (gethash list *list-ordinals*) (list-ordinals list)))
                    (list-ordinals list))))
    ;; (not a list item: the number after the last one)
    (or (gethash element table) (gethash :end table))))

(defun marker-ordinal-p (type)
  "True when a marker of list-style-type TYPE shows the number of its item."
  (not (or (stringp type) (eq type :none)
           (member type '(:disc :circle :square :disclosure-closed :disclosure-open)))))

;;; ---- generated content

(defvar *quote-depth* 0)
(defvar *quotes-used* nil
  "True once the content of a box had a quote, whose text depends on the
quotes before it in the document (RELAYOUT-PARTS cannot build a part alone).")

(defvar *counters-used* nil
  "True once the content of a box had a counter (but list-item), whose value
depends on the elements before it in the document (as *QUOTES-USED*).")

(defun content-text (items element)
  "The string for the items of a content property (images are skipped)."
  (with-output-to-string (out)
    (dolist (item items)
      (cond ((stringp item) (write-string item out))
            ((eq item :open-quote)
             (setf *quotes-used* t)
             (write-string (if (evenp *quote-depth*) "“" "‘") out)
             (incf *quote-depth*))
            ((eq item :close-quote)
             (setf *quotes-used* t)
             (setf *quote-depth* (max 0 (1- *quote-depth*)))
             (write-string (if (evenp *quote-depth*) "”" "’") out))
            ((and (consp item) (eq (car item) :attr))
             (write-string (or (get-attribute element (second item)) "") out))
            ((and (consp item) (eq (car item) :counter))
             (write-string (counter-text (counter-value (second item) element) (third item))
                           out))
            ((and (consp item) (eq (car item) :counters))
             (write-string (counter-text (counter-value (second item) element) (fourth item))
                           out))))))

(defun counter-value (name element)
  "The value of the counter NAME at ELEMENT (counter-reset and
counter-increment of the elements before it, in tree order)."
  (if (string= name "list-item")
      (list-item-ordinal element)
      (let ((value 0)
            (document (clairn/dom:node-document element)))
        (setf *counters-used* t)
        ;; a simple scan from the start of the document
        (clairn/dom:do-descendants (d document)
          (when (and (element-p d) (element-style d))
            (let ((style (element-style d)))
              (let ((reset (sref style +counter-reset+)))
                (when (consp reset)
                  (let ((pair (assoc name reset :test #'string=)))
                    (when pair (setf value (cdr pair))))))
              (let ((increment (sref style +counter-increment+)))
                (when (consp increment)
                  (let ((pair (assoc name increment :test #'string=)))
                    (when pair (incf value (cdr pair))))))))
          (when (eq d element) (return)))
        value)))

(defun make-text-box (string style &optional node)
  (let ((box (make-box :text node style)))
    (setf (box-text box) string)
    box))

(defun make-pseudo-box (element pseudo)
  "The box of the ::before or ::after pseudo-element of ELEMENT, or NIL."
  (let ((style (and (getf (clairn/dom:node-plist element) :pseudo-entries)
                    (pseudo-may-have-content-p element pseudo)
                    (pseudo-style *engine* element pseudo))))
    (when style
      (let ((content (sref style +content+))
            (display (sref style +display+)))
        (when (and (consp content) (not (eq display :none)))
          (let* ((kind (display-kind (if (eq display :contents) :inline display)))
                 (box (make-box kind element style pseudo))
                 (text (content-text content element)))
            (dolist (item content)
              (when (css-url-p item)
                (let ((image-box (make-box :inline-replaced element (anonymous-style style)
                                           pseudo)))
                  (setf (getf (box-plist image-box) :content-url) (css-url-string item))
                  (unless (= (css-url-resolution item) 1)
                    (setf (getf (box-plist image-box) :image-density) (css-url-resolution item)))
                  (add-child box image-box))))
            (when (plusp (length text))
              (add-child box (make-text-box text (if (eq kind :inline)
                                                     style
                                                     (anonymous-style style)))))
            (setf (box-children box) (nreverse (box-children box)))
            box))))))

;;; ---- the tree

(defun whitespace-only-p (string)
  (every #'ascii-whitespace-p string))

(defun collapsible-white-space-p (style)
  (member (sref style +white-space+) '(:normal :nowrap :pre-line)))

(defun out-of-flow-p (box)
  (let ((style (box-style box)))
    (and style
         (not (member (box-kind box) '(:text :br)))
         (or (not (eq (sref style +float+) :none))
             (member (sref style +position+) '(:absolute :fixed))))))

(defun box-block-level-p (box)
  (not (inline-level-p box)))

(defun wrap-inline-runs (parent children)
  "CHILDREN (in order) of a block container: when block-level and
inline-level boxes are mixed, wrap each run of inline-level boxes in an
anonymous block.  Returns the new list of children."
  (let ((has-block (some (lambda (c) (and (box-block-level-p c) (not (out-of-flow-p c))
                                          (not (eq (box-kind c) :marker))))
                         children))
        (has-inline (some (lambda (c)
                            (and (inline-level-p c)
                                 (not (and (eq (box-kind c) :text)
                                           (whitespace-only-p (box-text c))
                                           (collapsible-white-space-p (box-style c))))))
                          children)))
    (cond
      ((not has-block) children)
      ((not has-inline)
       ;; only whitespace between the blocks: drop it
       (remove-if #'inline-level-p children))
      (t
       (let ((result '()) (run '()))
         (flet ((flush ()
                  (when run
                    (let ((run (nreverse run)))
                      ;; a run of nothing but collapsible whitespace makes no box
                      (unless (every (lambda (c)
                                       (or (out-of-flow-p c)
                                           (and (eq (box-kind c) :text)
                                                (whitespace-only-p (box-text c))
                                                (collapsible-white-space-p (box-style c)))))
                                     run)
                        (let ((anonymous (make-box :block nil
                                                   (anonymous-style (box-style parent)))))
                          (setf (box-parent anonymous) parent)
                          (dolist (c run) (setf (box-parent c) anonymous))
                          (setf (box-children anonymous) run)
                          (push anonymous result)))
                      (when (every #'out-of-flow-p run)
                        (dolist (c run) (push c result))))
                    (setf run '()))))
           (dolist (child children)
             (cond ((eq (box-kind child) :marker) (push child result))
                   ((and (out-of-flow-p child) (null run)) (push child result))
                   ((or (inline-level-p child) (out-of-flow-p child)) (push child run))
                   (t (flush) (push child result))))
           (flush))
         (nreverse result))))))

(defun wrap-flex-items (parent children)
  "The children of a flex or grid container: runs of inline-level boxes
become anonymous block items; whitespace is dropped."
  (let ((result '()) (run '()))
    (flet ((flush ()
             (when run
               (let ((run (nreverse run)))
                 (unless (every (lambda (c) (and (eq (box-kind c) :text)
                                                 (whitespace-only-p (box-text c))))
                                run)
                   (let ((anonymous (make-box :block nil (anonymous-style (box-style parent)))))
                     (setf (box-parent anonymous) parent)
                     (dolist (c run) (setf (box-parent c) anonymous))
                     (setf (box-children anonymous) run)
                     (push anonymous result))))
               (setf run '()))))
      (dolist (child children)
        (if (and (inline-level-p child) (not (out-of-flow-p child)))
            (push child run)
            (progn (flush) (push child result))))
      (flush))
    (nreverse result)))

(defun flat-tree-children (node)
  "The children of NODE in the flat tree: those of its shadow root when it
has one (clairn/script keeps it in the plist of the host); for a slot of a
shadow tree, the children of the host that are assigned to it."
  (let ((plist (and (element-p node) (clairn/dom:node-plist node))))
    (cond
      ((and plist (getf plist :shadow-root))
       (clairn/dom:children (getf plist :shadow-root)))
      ((and (element-p node) (string= (clairn/dom:element-local-name node) "slot"))
       (let ((root (clairn/dom:node-root node)))
         (or (and (clairn/dom:document-fragment-p root)
                  (clairn/dom:document-fragment-host root)
                  (let ((name (or (get-attribute node "name") "")))
                    (remove-if-not
                     (lambda (child)
                       (string= name (or (and (element-p child) (get-attribute child "slot"))
                                         "")))
                     (clairn/dom:children (clairn/dom:document-fragment-host root)))))
             (clairn/dom:children node))))
      (t (clairn/dom:children node)))))

(defun build-children (box node)
  "Make the boxes of NODE's children and add them to BOX (in reverse)."
  (let ((source (or (and (element-p node) (clairn/dom:element-template-content node)
                         nil)
                    node)))
    ;; content-visibility: hidden: the contents are not rendered
    (when (and (box-style box) (not (eq (box-kind box) :viewport))
               (eq (sref (box-style box) +content-visibility+) :hidden))
      (return-from build-children nil))
    (when (html-element-named source "details")
      (return-from build-children (build-details-children box source)))
    (build-child-nodes box (flat-tree-children source))))

(defun build-child-nodes (box nodes)
  "Make the boxes of NODES and add them to BOX (in reverse)."
  (dolist (child nodes)
    (cond
      ((text-p child)
       (let ((data (clairn/dom:text-data child)))
         (when (plusp (length data))
           (add-child box (make-text-box data
                                         (if (eq (box-kind box) :inline)
                                             (box-style box)
                                             (anonymous-style (box-style box)))
                                         child)))))
      ((element-p child)
       (build-element box child)))))

;;; HTML: the details element has two slots, its first summary child and
;;; the ::details-content slot with the rest, which is not rendered while
;;; the details is closed (whatever display its children have).
(defun build-details-children (box details)
  (let* ((children (flat-tree-children details))
         (summary (find-if (lambda (c) (html-element-named c "summary")) children))
         (rest (remove summary children)))
    (when summary (build-element box summary))
    (let* ((open (clairn/dom:has-attribute details "open"))
           (style (and (getf (clairn/dom:node-plist details) :pseudo-entries)
                       (pseudo-style *engine* details :details-content)))
           (display (and style (sref style +display+))))
      (cond
        ((eq display :none))
        ((and style (not (eq display :contents)))
         ;; (closed, it is there without its contents: content-visibility: hidden)
         (let ((slot (make-box (display-kind display) details style :details-content)))
           (add-child box slot)
           (when open (build-child-nodes slot rest))
           (finish-children slot)))
        (open (build-child-nodes box rest))))))

;;; ---- content-visibility (CSS Containment 2)
;;;
;;; An element with content-visibility: hidden, or auto while it is not
;;; relevant to the user (content-visibility.lisp), keeps its box but not
;;; the boxes of its contents (nor its ::before, ::after and marker): it is
;;; laid out as size-contained (:CV-SKIPPED in the plist of its box,
;;; SIZE-CONTAINED-P), its size that of contain-intrinsic-size.  The
;;; elements with auto are kept in a table on their document, which the
;;; relevance pass goes through.

(defvar *cv-forced* '()
  "The elements with content-visibility: auto whose contents are built even
though they are skipped (to answer a script that asks for their layout:
FORCED-ELEMENT-RECT).")

(defvar *cv-stacking* t
  "NIL to ask whether a box makes a stacking context for another reason
than its content-visibility.")

(defun cv-auto-elements (document &optional create)
  "The table of the elements of DOCUMENT that were seen with
content-visibility: auto, or NIL."
  (let ((plist (clairn/dom:node-plist document)))
    (or (getf plist :cv-auto-elements)
        (and create
             (setf (getf (clairn/dom:node-plist document) :cv-auto-elements)
                   (make-hash-table :test 'eq))))))

(defun cv-skip-contents-p (element style kind)
  "True when the contents of ELEMENT (with STYLE, its box of KIND) are
skipped for content-visibility."
  (let ((cv (sref style +content-visibility+)))
    ;; (contain-intrinsic-size: auto: its size is remembered whatever its
    ;; content-visibility, by JUDGE-CONTENT-VISIBILITY)
    (when (and (eq cv :visible)
               (or (consp (sref style +contain-intrinsic-width+))
                   (consp (sref style +contain-intrinsic-height+))))
      (let ((document (clairn/dom:node-document element)))
        (when document
          (setf (gethash element (cv-auto-elements document t)) t))))
    (and (not (eq cv :visible))
         (member kind '(:block :inline-block :flex :inline-flex :grid :inline-grid))
         (case cv
           (:hidden t)
           (:auto
            (let ((document (clairn/dom:node-document element)))
              (when document
                (setf (gethash element (cv-auto-elements document t)) t)))
            ;; (not yet judged: skipped, as Chrome starts.  No longer
            ;; relevant but laid out with its contents, and nothing in it
            ;; changed since: its layout is kept, as Chrome)
            (let ((plist (clairn/dom:node-plist element)))
              (not (or (eq (getf plist :cv-state) :relevant)
                       (getf plist :cv-kept)))))))))

(defvar *top-layer* '()
  "The elements of the top layer of the document being laid out: their
boxes are children of the viewport, not of their parents' boxes.")

(defparameter *broken-image-icon-rows*
  '(
    "A3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FFA3A3A3FF9C9C9C8400000006000000000000000000000000"
    "A2A2A3FFDEE1E7FFF1F6FEFFF1F6FEFFF1F6FEFFF1F6FEFFF1F6FEFFF1F6FEFFF1F6FEFFF1F6FDFFB8BABCFF9C9C9CFF9E9E9EA3000000070000000000000000"
    "A1A1A2FFD3DAE6FFDDE8FBFFDAE6FBFFDAE6FBFFDAE6FBFFDAE6FBFFDAE6FBFFDAE6FBFFDEE9FAFFB1B5BBFFCACACAFFDBDBDCFF9F9FA0C10000000800000000"
    "A0A0A0FFCDD6E5FFD3E2FAFFCEDEF9FFE0EAFBFFFFFFFFFFF8FAFEFFCEDEF9FFCEDEF9FFD5E1F8FFAEB2BAFFCACACAFFFFFFFFFFE7E7E7FF9F9F9FE00000000A"
    "9E9E9FFFCBD5E5FFD2E1F9FFE6EEFBFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFD3E1F8FFD4E1F8FFABAFB7FF919191FF919191FF919191FF929292FF9E9E9FFF"
    "9D9D9EFFCBD5E5FFF1F6FEFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFD1DFF8FFCDDBF4FFDCE6F8FFE9F0FBFFEEF3FCFFEFF4FCFFE8EBF2FF9D9D9EFF"
    "9B9B9CFFCBD4E4FFCFDEF8FFC9DAF5FFC9DAF5FFC9DAF5FFC9DAF5FFC9DAF5FFC9DAF5FFCBDBF5FFCFDEF6FFD3E1F7FFD5E2F7FFD8E4F8FFDAE1F0FF9B9B9CFF"
    "9A9A9BFFC9D3E3FFCDDDF7FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFC6D8F4FFCADBF6FFD1DCEFFF9A9A9BFF"
    "989899FFC8D2E3FFCCDCF6FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC5D6F3FFC9DAF5FFD8E6FCDF00000000"
    "969697FFC7D1E2FFCADAF6FFC3D4F3FFC3D4F3FFC2D4F2FFBFD3EDFFB1CED4FFB3CED8FFBFD2ECFFC3D4F3FFC3D4F3FFC3D4F3FFC3D4F3BF0000000000000000"
    "959596FFC6D1E2FFC8D8F4FFC0D1F0FFB3CCDAFF8CBE97FF56A938FF58AE39FF58AE39FF67B155FF98C2AAFFB9CEE4FFC0D0F19F000000000000000000000000"
    "939394FFC5CFE2FFC7D7F4FFA7C8C8FF7BB979FF58AE39FF58AE39FF58AE39FF58AE39FF58AE39FF5BAE3EFF5CAF427F00000000000000009494941F939394FF"
    "929293FFC5CFE1FFB2D0CFFF7AB977FF58AE39FF58AE39FF58AE39FF58AE39FF58AE39FF58AE39FF59AE385F0000000000000000D7E7FF3FCDD9EEFF929293FF"
    "909092FFB9C9D1FF86C082FF5BAF3FFF58AE39FF58AE39FF58AE39FF58AE39FF58AE39FF59AE393F00000000000000006EB4635F87BF88FFCBD8EDFF909092FF"
    "8F8F90FF81B279FF65B44EFF58AE39FF58AE39FF58AE39FF58AE39FF58AE39FF5AAD3A1F000000000000000058AF387F58AE39FF65B34DFF8DBE8CFF8D908EFF"
    "868687FF838384FF838384FF838384FF838384FF838384FF828284DF0000000000000000000000008282849F838384FF838384FF838384FF838484FF8A8B8BFF")
  "The pixels of Chrome's icon of an image that could not be loaded:
16 rows of 16 RGBA pixels in hexadecimal.")

(defvar *broken-image-icon* nil)

(defun broken-image-icon ()
  "The image of the icon shown before the alt text of an image that could
not be loaded, or NIL when the platform cannot make images (no canvas)."
  (or *broken-image-icon*
      (setf *broken-image-icon*
            (let ((octets (make-array 1024 :element-type '(unsigned-byte 8))) (i 0))
              (dolist (row *broken-image-icon-rows*)
                (loop for at from 0 below (length row) by 2
                      do (setf (aref octets i) (parse-integer row :start at :end (+ at 2)
                                                                  :radix 16))
                         (incf i)))
              (handler-case (clairn/platform:make-image-from-rgba 16 16 octets)
                (error () nil))))))

(defun image-alt-text (element)
  "The text an img or an image input ELEMENT shows when its image is not
there: its alt, or for an input without alt, as Chrome, \"Submit\"."
  (or (get-attribute element "alt")
      ;; (the label of a submit button: FORM-CONTROL-TEXT)
      (if (html-element-named element "input") "送信" "")))

(defun build-image-alt (parent element style &optional sized)
  "The box of the img ELEMENT that could not be loaded and has alt text,
as Chrome: an inline-block of the icon of a broken image, floated to the
start, and the alt text.  Its width and height are auto, unless SIZED (in
quirks mode, an image with a width or a height): then it keeps them (one
given gives the other) in a 1px silver frame, without the icon and the
frame when it is smaller than 18px (the icon, the frame and the padding)."
  (let* ((anonymous (anonymous-style style))
         (icon-shown t)
         (block-style
           (let ((s (copy-seq style)))
             (setf (sref s +display+) :inline-block)
             (cond ((not sized)
                    (setf (sref s +width+) (sref anonymous +width+)
                          (sref s +height+) (sref anonymous +height+)
                          (sref s +aspect-ratio+) (sref anonymous +aspect-ratio+)))
                   (t
                    (let ((width (sref s +width+)) (height (sref s +height+)))
                      (cond ((and (eq height :auto) (realp width)) (setf (sref s +height+) width))
                            ((and (eq width :auto) (realp height)) (setf (sref s +width+) height))))
                    (setf icon-shown (not (or (and (realp (sref s +width+)) (< (sref s +width+) 18))
                                              (and (realp (sref s +height+)) (< (sref s +height+) 18)))))
                    ;; (hidden: its baseline is its bottom edge)
                    (setf (sref s +box-sizing+) :border-box
                          (sref s +overflow-x+) :hidden
                          (sref s +overflow-y+) :hidden)
                    (when icon-shown
                      (dolist (side (list (list +border-top-width+ +border-top-style+
                                                +border-top-color+ +padding-top+)
                                          (list +border-right-width+ +border-right-style+
                                                +border-right-color+ +padding-right+)
                                          (list +border-bottom-width+ +border-bottom-style+
                                                +border-bottom-color+ +padding-bottom+)
                                          (list +border-left-width+ +border-left-style+
                                                +border-left-color+ +padding-left+)))
                        (destructuring-bind (width-index style-index color-index padding-index) side
                          (setf (sref s width-index) 1d0
                                (sref s style-index) :solid
                                (sref s color-index) (make-color 192 192 192)
                                (sref s padding-index) 1d0))))))
             s))
         (box (make-box :inline-block element block-style)))
    (setf (element-box element) box)
    (add-child parent box)
    (when icon-shown
      (let* ((icon-style (let ((s (copy-seq anonymous)))
                           (setf (sref s +display+) :block
                                 (sref s +float+) (if (eq (sref style +direction+) :rtl)
                                                      :right
                                                      :left)
                                 (sref s +width+) 16d0
                                 (sref s +height+) 16d0)
                           s))
             (icon (make-box :replaced nil icon-style)))
        (setf (box-image icon) (broken-image-icon))
        (add-child box icon)))
    (add-child box (make-text-box (image-alt-text element) anonymous))
    (finish-children box)))

(defparameter *build-special-names*
  '("br" "img" "input" "video" "iframe" "embed" "object" "audio" "canvas"
    "progress" "meter" "select" "textarea")
  "The names of the HTML elements whose boxes BUILD-ELEMENT makes in a way
of their own (a line break, replaced elements, form controls).")

(defun plain-build-element-p (element)
  "True when ELEMENT is an HTML element that BUILD-ELEMENT builds as any
other: not a native element, nor one of *BUILD-SPECIAL-NAMES*.  (Its name
is checked once, not by each of the special cases.)"
  (and (eq (clairn/dom:element-namespace element) :html)
       (not (clairn/native-element:native-element-p element))
       (not (clairn/dom:name-member (element-local-name element) *build-special-names*))))

(defun used-style (element)
  "The style that the box of ELEMENT is laid out with: its computed style,
but for the root element, the writing-mode and direction of the principal
writing mode (PRINCIPAL-WRITING-MODE: those of body)."
  (let ((style (element-style element)))
    (if (and style (clairn/dom:document-p (node-parent element)))
        (multiple-value-bind (mode direction) (principal-writing-mode element)
          (if (and (eq mode (sref style +writing-mode+)) (eq direction (sref style +direction+)))
              style
              ;; (kept while they stay: the anonymous styles are cached
              ;; by their parent style)
              (let ((kept (getf (node-plist element) :used-style)))
                (if (and kept (eq (first kept) style) (eq (second kept) mode)
                         (eq (third kept) direction))
                    (fourth kept)
                    (let ((copy (copy-seq style)))
                      (setf (svref copy +writing-mode+) mode
                            (svref copy +direction+) direction
                            (getf (node-plist element) :used-style)
                            (list style mode direction copy))
                      copy)))))
        style)))

(defun build-element (parent element)
  "Make the box of ELEMENT (if it has one) with its descendants and add it
to PARENT."
  (let ((style (used-style element))
        (plain (plain-build-element-p element)))
    (setf (element-box element) nil)
    (when (and style (not (eq (sref style +display+) :none))
               (not (and *top-layer* (not (eq (box-kind parent) :viewport))
                         (member element *top-layer*))))
      (let ((display (sref style +display+)))
        (cond
          ((eq display :contents)
           (let ((before (make-pseudo-box element :before)))
             (when before (add-child parent before)))
           (build-children parent element)
           (let ((after (make-pseudo-box element :after)))
             (when after (add-child parent after))))
          ((and (not plain) (html-element-named element "br"))
           (let ((box (make-box :br element style)))
             (setf (element-box element) box)
             (add-child parent box)))
          ((and (not plain)
                (or (and (html-element-named element "img") (eq display :inline))
                    ;; (an image input is an inline-block)
                    (and (html-element-named element "input")
                         (member display '(:inline :inline-block))))
                (replaced-element-p element)
                (null (and *image-source* (funcall *image-source* element)))
                (plusp (length (image-alt-text element)))
                ;; (as Chrome: a lazy image that is not fetched yet shows nothing)
                (not (getf (clairn/dom:node-plist element) :lazy-deferred)))
           ;; an image that could not be loaded is shown as its alt text
           (build-image-alt parent element style
                            (and *quirks* (not (and (eq (sref style +width+) :auto)
                                                    (eq (sref style +height+) :auto))))))
          ((and (not plain) (replaced-element-p element))
           (let ((box (make-box (if (member display '(:inline :inline-block :inline-flex
                                                      :inline-grid :inline-table :ruby))
                                    :inline-replaced
                                    :replaced)
                                element style)))
             (when *image-source*
               (multiple-value-bind (image density) (funcall *image-source* element)
                 (setf (box-image box) image)
                 ;; (a srcset candidate's: image px per CSS px)
                 (when (and image density (/= density 1))
                   (setf (getf (box-plist box) :image-density) density))))
             (setf (element-box element) box)
             (add-child parent box)))
          (t
           (multiple-value-bind (control-text placeholder)
               (if plain nil (form-control-text element))
            (let* ((kind (display-kind display))
                   (box (make-box kind element style))
                   ;; content-visibility: its contents not rendered (hidden,
                   ;; or auto and not relevant to the user)
                   (skip (and (not control-text) (cv-skip-contents-p element style kind)))
                   ;; (its contents built anyway: a script asked for their layout)
                   (contents (or (not skip) (member element *cv-forced*)))
                   ;; the style of the text: that of ::placeholder for the placeholder
                   (text-style (anonymous-style
                                (or (and placeholder (plusp (length control-text))
                                         (getf (clairn/dom:node-plist element) :pseudo-entries)
                                         (pseudo-style *engine* element :placeholder))
                                    style))))
             (setf (element-box element) box)
             (add-child parent box)
             (when skip (setf (getf (box-plist box) :cv-skipped) t))
             ;; the marker of a list item
             (when (and (eq display :list-item) contents)
               (let ((marker-style (or (and (getf (clairn/dom:node-plist element)
                                                   :pseudo-entries)
                                             (pseudo-style *engine* element :marker))
                                        (anonymous-style style)))
                      (image (sref style +list-style-image+))
                      (text (let ((type (sref style +list-style-type+)))
                              (marker-text type (if (marker-ordinal-p type)
                                                    (list-item-ordinal element)
                                                    1)))))
                 (declare (ignorable image))
                 (when (and text (plusp (length text)))
                   (let ((marker (make-box :marker element marker-style :marker)))
                     (setf (box-text marker) text)
                     (setf (getf (box-plist marker) :inside)
                           (eq (sref style +list-style-position+) :inside))
                     (when (member (sref style +list-style-type+) '(:disc :circle :square))
                       (setf (getf (box-plist marker) :symbol) t))
                     (add-child box marker)))))
             ;; a one-line text field is as wide as SIZE characters
             (when (and (not plain) (html-element-named element "input")
                        (member (ascii-downcase (or (get-attribute element "type") "text"))
                                '("text" "search" "email" "url" "tel" "password" "number" "")
                                :test #'string=))
               (let ((size (let ((s (get-attribute element "size")))
                             (and s (parse-integer s :junk-allowed t)))))
                 (setf (getf (box-plist box) :field-size)
                       (if (and size (plusp size)) size 20))
                 (when (logtest (clairn/dom:element-state element) clairn/css:+state-focus+)
                   (setf *focused-field* box))))
             (when (and (not plain) (html-element-named element "textarea"))
               ;; as wide as COLS characters, as tall as ROWS lines
               (let ((cols (let ((c (get-attribute element "cols")))
                             (and c (parse-integer c :junk-allowed t))))
                     (rows (let ((r (get-attribute element "rows")))
                             (and r (parse-integer r :junk-allowed t)))))
                 (setf (getf (box-plist box) :field-size) (if (and cols (plusp cols)) cols 20)
                       (getf (box-plist box) :field-area) (if (and rows (plusp rows)) rows 2)))
               (when (logtest (clairn/dom:element-state element) clairn/css:+state-focus+)
                 (setf *focused-field* box)))
             (cond
               ((and control-text (html-element-named element "input")
                     (string= (control-input-type element) "file"))
                (build-file-input box element style))
               (control-text
                (cond ((date-input-type element)
                       (build-date-input-fields box element text-style))
                      ((plusp (length control-text))
                       (add-child box (make-text-box control-text text-style)))
                      ((or (html-element-named element "textarea" "select")
                           (and (html-element-named element "input")
                                (not (member (ascii-downcase (or (get-attribute element "type")
                                                                 "text"))
                                             '("checkbox" "radio" "range" "color" "file"
                                               "hidden" "image")
                                             :test #'string=))))
                       ;; an empty field is still one line high
                       (add-child box (make-text-box (string (code-char #x200B))
                                                     (anonymous-style style)))))
                (when (date-input-type element)
                  (let ((width (if (and (not (eq (sref style +container-type+) :normal))
                                        (member :width (contained-axes style)))
                                   ;; (as Chrome, the fields do not count under
                                   ;; size containment)
                                   0d0
                                   (date-input-width element (style-font style)
                                                     (sref style +font-size+)))))
                    (setf (box-min-content box) width
                          (box-max-content box) width
                          (getf (box-plist box) :control-width) width)))
                (when (html-element-named element "select")
                  ;; as wide as its widest option, with room for the arrow
                  (let ((font (style-font style)) (widest 0d0))
                    (clairn/dom:do-descendants (d element)
                      (when (html-element-named d "option")
                        (setf widest
                              (max widest
                                   (clairn/platform:text-width
                                    font (collapse-ascii-whitespace
                                          (or (get-attribute d "label")
                                              (clairn/dom:text-content d))))))))
                    ;; (under size containment: as if it had no options)
                    (when (size-contained-p box) (setf widest 0d0))
                    ;; (as Chrome: the width of the text rounded up)
                    ;; (Chrome's 48.00009 of three 16px ideographs is 49)
                    (let ((width (+ (fceiling (- widest 1d-7)) 16d0)))
                      (setf (box-min-content box) width
                            (box-max-content box) width
                            (getf (box-plist box) :control-width) width)))))
               ((not contents))
               (t
                (let ((rows (and (not plain) (listbox-rows element))))
                  (when rows (setf (getf (box-plist box) :listbox-rows) rows)))
                (let ((before (make-pseudo-box element :before)))
                  (when before (add-child box before)))
                (build-children box element)
                (let ((after (make-pseudo-box element :after)))
                  (when after (add-child box after)))))
             (finish-children box)))))))))

(defun build-file-input (box element style)
  "The contents of <input type=file>, as Chrome draws them (in Japanese):
its ::file-selector-button, then what was chosen (the names of the files
the script side keeps in :file-names)."
  (let ((button-style (and (getf (clairn/dom:node-plist element) :pseudo-entries)
                           (pseudo-style *engine* element :file-selector-button)))
        (multiple (clairn/dom:has-attribute element "multiple"))
        (names (getf (clairn/dom:node-plist element) :file-names)))
    (when (and button-style (not (eq (sref button-style +display+) :none)))
      (let ((button (make-box :inline-block element button-style :file-selector-button)))
        (add-child button (make-text-box (if multiple "ファイル選択" "ファイルを選択")
                                         (anonymous-style button-style)))
        (add-child box button)))
    (add-child box (make-text-box (cond ((null names) "選択されていません")
                                        ((null (rest names)) (first names))
                                        (t (format nil "~D ファイル" (length names))))
                                  (anonymous-style style)))))

(defun finish-children (box)
  "Put the children of BOX in order and add the anonymous boxes it needs."
  (let ((children (fix-table-children box (nreverse (box-children box)))))
    (setf (box-children box)
          (case (box-kind box)
            ((:block :inline-block :table-cell :table-caption)
             (wrap-inline-runs box children))
            ((:flex :inline-flex :grid :inline-grid)
             (wrap-flex-items box children))
            ((:table :inline-table :table-row-group :table-row)
             (remove-if (lambda (c) (and (eq (box-kind c) :text)
                                         (whitespace-only-p (box-text c))))
                        children))
            (t children)))
    box))

(defun build-box-tree (document)
  "The box tree of DOCUMENT: a :viewport box whose child is the box of the
root element.  Called by LAYOUT-DOCUMENT, which binds the engine."
  (let* ((root (clairn/dom:document-element document))
         (viewport (make-box :viewport nil
                             (if (and root (element-style root))
                                 (anonymous-style (used-style root))
                                 (initial-style)))))
    ;; the elements that get no box this time (display: none and what is
    ;; inside it) must not keep the box of an earlier layout
    (clairn/dom:do-descendants (node document)
      (when (element-p node) (setf (element-box node) nil)))
    (when (and root (element-style root))
      (let ((*top-layer* (clairn/dom:top-layer document)))
        ;; (RELAYOUT-PARTS lays out parts with the same top layer only)
        (setf (getf (box-plist viewport) :top-layer-elements) (copy-list *top-layer*))
        (build-element viewport root)
        (dolist (element *top-layer*)
          (build-top-layer-boxes viewport element)))
      (setf (box-children viewport) (nreverse (box-children viewport))))
    viewport))

(defun rendered-ancestors-p (element)
  "True when no ancestor of ELEMENT is display: none (or without a style)."
  (do ((n (clairn/dom:node-parent element) (clairn/dom:node-parent n)))
      ((not (element-p n)) t)
    (let ((style (element-style n)))
      (unless (and style (not (eq (sref style +display+) :none)))
        (return nil)))))

(defun build-top-layer-boxes (viewport element)
  "Add to VIEWPORT the boxes of the top-layer ELEMENT: its ::backdrop,
then its own box.  Both are marked :top-layer (they are painted last)."
  (when (rendered-ancestors-p element)
    (let ((before (box-children viewport))
          (style (and (getf (clairn/dom:node-plist element) :pseudo-entries)
                      (element-style element)
                      (not (eq (sref (element-style element) +display+) :none))
                      (pseudo-style *engine* element :backdrop))))
      (when (and style (not (eq (sref style +display+) :none)))
        (add-child viewport (make-box :block element style :backdrop)))
      (build-element viewport element)
      (do ((c (box-children viewport) (cdr c)))
          ((eq c before))
        (setf (getf (box-plist (car c)) :top-layer) t)))))

(defun contained-axes (style)
  "The physical axes (:width, :height) in which the size containment of
the container-type of STYLE applies: both for size, the inline axis for
inline-size (the height in a vertical writing mode)."
  (container-known-axes (sref style +container-type+) (sref style +writing-mode+)))

(defun size-contained-p (box &optional block)
  "True when the size of BOX in the inline direction (the height with
BLOCK) does not depend on its content: its container-type is size, or
inline-size on that axis.  (A replaced box has no natural size instead:
REPLACED-NATURAL-SIZE.  As Chrome, a text field keeps its size, and a select
its height, and its width under inline-size.)"
  (let ((style (box-style box)))
    (and style
         (not (member (box-kind box) '(:inline :text :br :replaced :inline-replaced)))
         (or (getf (box-plist box) :cv-skipped)
             (container-size-contained-p box style block)))))

(defun container-size-contained-p (box style block)
  (and (not (eq (sref style +container-type+) :normal))
       (not (getf (box-plist box) :field-size))
       ;; (a range or a file input: CONTROL-NATURAL-SIZE)
       (not (control-natural-size box))
       (member (if block :height :width) (contained-axes style))
       (not (and (html-element-named (box-node box) "select")
                 (or block (not (eq (container-size-type (sref style +container-type+))
                                    :size)))))
       t))

(defun control-natural-size (box)
  "The natural width and height of the content box of BOX when it is a
range or a file input (as Chrome, they are not set by the style sheet: an
automatic size is this one, and under size containment the size in the block
axis is 0 and the other is kept; a range in a vertical writing mode is
vertical), else NIL."
  (let ((node (box-node box)))
    (when (and (null (box-pseudo box)) (html-element-named node "input"))
      (let* ((type (control-input-type node))
             (style (box-style box))
             (vertical (and (string= type "range")
                            (vertical-writing-mode-p (sref style +writing-mode+))))
             ;; (size containment: 0 in the block axis)
             (contained (eq (container-size-type (sref style +container-type+)) :size)))
        (multiple-value-bind (w h)
            (cond ((string= type "range") (if vertical (values 16d0 129d0) (values 129d0 16d0)))
                  ((string= type "file") (values 253d0 25d0))
                  (t nil))
          (cond ((null w) nil)
                ((not contained) (values w h))
                (vertical (values 0d0 h))
                (t (values w 0d0))))))))

(defun table-part-p (box)
  (member (box-kind box) '(:table-row-group :table-row :table-cell :table-caption
                           :table-column :table-column-group)))

(defun collapsible-space-box-p (box)
  (and (eq (box-kind box) :text)
       (whitespace-only-p (or (box-text box) ""))))

(defun make-anonymous-table-part (kind parent)
  (let ((box (make-box kind nil (anonymous-style (box-style parent)))))
    (setf (box-parent box) parent)
    box))

(defun adopt-children (box children)
  (dolist (c children) (setf (box-parent c) box))
  (setf (box-children box) children)
  box)

(defun wrap-table-runs (children proper-p wrap)
  "CHILDREN with each run of boxes that are not PROPER-P replaced by the
box that WRAP makes of the run."
  (if (every proper-p children)
      children
      (let ((result '()) (run '()))
        (flet ((flush ()
                 (when run
                   (push (funcall wrap (nreverse run)) result)
                   (setf run '()))))
          (dolist (child children)
            (if (funcall proper-p child)
                (progn (flush) (push child result))
                (push child run)))
          (flush))
        (nreverse result))))

(defun fix-table-children (box children)
  "CHILDREN (in order) of BOX with the anonymous table boxes added that
CSS asks for: rows around cells, cells around other content, a table
around table parts that are not in a table.  Called when the box tree is
built, before the inline runs of BOX are wrapped."
  (case (box-kind box)
    ((:table :inline-table)
     (wrap-table-runs
      (remove-if #'collapsible-space-box-p children)
      (lambda (c) (member (box-kind c) '(:table-row-group :table-caption :table-column
                                         :table-column-group)))
      (lambda (run)
        (let ((group (make-anonymous-table-part :table-row-group box)))
          (adopt-children group (fix-table-children group run))))))
    (:table-row-group
     (wrap-table-runs
      (remove-if #'collapsible-space-box-p children)
      (lambda (c) (eq (box-kind c) :table-row))
      (lambda (run)
        (let ((row (make-anonymous-table-part :table-row box)))
          (adopt-children row (fix-table-children row run))))))
    (:table-row
     (wrap-table-runs
      (remove-if #'collapsible-space-box-p children)
      (lambda (c) (eq (box-kind c) :table-cell))
      (lambda (run)
        (let ((cell (make-anonymous-table-part :table-cell box)))
          (dolist (c run) (setf (box-parent c) cell))
          (adopt-children cell (wrap-inline-runs cell (fix-table-children cell run)))))))
    ((:table-column-group :table-column) children)
    (t
     (let ((children (wrap-stray-table-parts box children)))
       (if (member (box-kind box) '(:block :inline-block :table-cell :table-caption))
           (split-inlines-around-blocks box children)
           children)))))

(defun wrap-stray-table-parts (box children)
     (if (notany #'table-part-p children)
         children
         ;; runs of table parts (and the white space between them) go into
         ;; an anonymous table
         (let ((result '()) (run '()) (spaces '())
               (kind (if (eq (box-kind box) :inline) :inline-table :table)))
           (flet ((flush ()
                    (when run
                      (let ((table (make-anonymous-table-part kind box)))
                        (adopt-children table (fix-table-children table (nreverse run)))
                        (push table result))
                      (setf run '()))
                    (dolist (s (nreverse spaces)) (push s result))
                    (setf spaces '())))
             (dolist (child children)
               (cond ((table-part-p child)
                      (if run
                          (setf spaces '())
                          (flush))
                      (push child run))
                     ((and run (collapsible-space-box-p child))
                      (push child spaces))
                     (t (flush) (push child result))))
             (flush))
           (nreverse result))))

(defun in-flow-block-level-p (box)
  (and (not (inline-level-p box)) (not (out-of-flow-p box))
       (not (eq (box-kind box) :marker))))

(defun inline-contains-block-p (box)
  (dolist (c (box-children box) nil)
    (when (if (eq (box-kind c) :inline)
              (inline-contains-block-p c)
              (in-flow-block-level-p c))
      (return t))))

(defun inline-piece-empty-p (box children)
  "True when a piece of the inline BOX with CHILDREN makes no line: only
collapsible white space and no margin, border or padding."
  (and (every (lambda (c) (and (collapsible-space-box-p c)
                               (collapsible-white-space-p (box-style c))))
              children)
       (let ((style (box-style box)))
         (flet ((zero (index)
                  (let ((v (sref style index))) (and (realp v) (zerop v)))))
           (and (zero +margin-left+) (zero +margin-right+)
                (zero +padding-left+) (zero +padding-right+)
                (zero +border-left-width+) (zero +border-right-width+))))))

(defun split-inline-around-blocks (box)
  "The pieces of the inline BOX, which contains block-level boxes, in
order: inline boxes (the first is BOX itself) and the blocks."
  (let ((result '()) (run '()) (first t) (pieces '()) (blocks '()))
    (flet ((flush ()
             (let ((children (nreverse run)))
               (setf run '())
               (unless (inline-piece-empty-p box children)
                 (let ((piece (if first
                                  box
                                  (let ((copy (copy-box box)))
                                    (setf (box-fragments copy) '()
                                          (box-plist copy) nil)
                                    copy))))
                   (setf first nil)
                   (adopt-children piece children)
                   (push piece pieces)
                   (push piece result))))))
      (dolist (c (box-children box))
        (cond ((and (eq (box-kind c) :inline) (inline-contains-block-p c))
               (dolist (item (split-inline-around-blocks c))
                 (cond ((eq (box-kind item) :inline) (push item run))
                       (t (flush) (push item blocks) (push item result)))))
              ((in-flow-block-level-p c)
               (flush) (push c blocks) (push c result))
              (t (push c run))))
      (flush))
    (when first
      ;; no piece is left of it: the box is not in the tree
      (setf (box-children box) '()))
    (setf (getf (box-plist box) :continuations)
          (append (remove box (nreverse pieces)) (nreverse blocks)))
    (nreverse result)))

(defun split-inlines-around-blocks (box children)
  "CHILDREN of the block container BOX with the inline boxes that contain
block-level boxes broken around them."
  (flet ((split-p (c) (and (eq (box-kind c) :inline) (inline-contains-block-p c))))
    (if (notany #'split-p children)
        children
        (let ((result '()))
          (dolist (c children)
            (if (split-p c)
                (dolist (item (split-inline-around-blocks c))
                  (setf (box-parent item) box)
                  (push item result))
                (push c result)))
          (nreverse result)))))
