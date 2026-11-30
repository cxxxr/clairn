;;;; @font-face rules: their descriptors.

(defpackage :clairn/css/fontface
  (:use :cl :clairn.util)
  (:import-from :clairn/css/syntax #:name-char-p #:ident-p #:ident-name #:ident-is #:fn-p
                #:fn-name #:fn-args #:token-number-p #:token-percentage-p #:token-dimension-p
                #:strip-ws #:split-on-comma #:split-on-ws #:serialize-string
                #:serialize-component-values #:stylesheet-url #:stylesheet-referrer #:rule
                #:rule-sheet #:decl #:decl-name #:decl-value #:decl-important
                #:at-rule-declarations)
  (:import-from :clairn/css/values #:pct-p #:pct-value #:css-url-string #:*base-url* #:keyword-of
                #:value-keyword #:*angle-units* #:parse-url-value)
  (:import-from :clairn/css/cascade #:font-face-rules)
  (:export #:font-face #:font-face-p #:font-face-family #:font-face-sources #:font-face-weight-min
           #:font-face-weight-max #:font-face-weight-auto #:font-face-italic #:font-face-stretch
           #:font-face-ranges #:font-face-size-adjust #:font-face-referrer #:font-stretch-percent
           #:parse-font-face #:font-face-covers-p #:engine-font-faces
           #:font-face-descriptor-entries))
(in-package :clairn/css/fontface)

(defstruct font-face
  (family "" :type string)
  (sources '())              ; list of (url-string . format or NIL), in order
  (weight-min 400)
  (weight-max 400)
  (weight-auto t)            ; no font-weight: the weights of the font (a variable font)
  (italic nil)
  (stretch nil)              ; font-stretch: (min . max) percentages; NIL: none given (auto)
  (ranges '())               ; list of (low . high) code points; () means all
  (size-adjust 1)            ; size-adjust: the scale of the glyphs and the metrics
  (referrer nil))            ; the URL string of its style sheet when fetched, or NIL

(defun font-weight-number (value)
  (cond ((token-number-p value) (cdr value))
        ((ident-is value "normal") 400)
        ((ident-is value "bold") 700)
        (t nil)))

(defparameter *font-stretch-keywords*
  '((:ultra-condensed . 50) (:extra-condensed . 62.5d0) (:condensed . 75)
    (:semi-condensed . 87.5d0) (:normal . 100) (:semi-expanded . 112.5d0)
    (:expanded . 125) (:extra-expanded . 150) (:ultra-expanded . 200)))

(defun font-stretch-percent (value)
  "The percentage of the computed font-stretch VALUE (a keyword or a
percentage); 100 when it is neither."
  (cond ((pct-p value) (pct-value value))
        ((cdr (assoc value *font-stretch-keywords*)))
        (t 100)))

(defun parse-unicode-range (values)
  "The (low . high) pairs of a unicode-range descriptor."
  (let ((ranges '()))
    (dolist (v values (nreverse ranges))
      (when (and (consp v) (eq (car v) :urange))
        (let* ((body (cdr v))
               (dash (position #\- body)))
          (flet ((hex (s) (handler-case (parse-integer s :radix 16) (error () nil))))
            (cond (dash
                   (let ((low (hex (subseq body 0 dash))) (high (hex (subseq body (1+ dash)))))
                     (when (and low high) (push (cons low high) ranges))))
                  ((find #\? body)
                   (let ((low (hex (substitute #\0 #\? body)))
                         (high (hex (substitute #\F #\? body))))
                     (when (and low high) (push (cons low high) ranges))))
                  (t (let ((n (hex body))) (when n (push (cons n n) ranges)))))))))))

(defun parse-font-face (rule)
  "The FONT-FACE of the @font-face RULE, or NIL when it has no family or source."
  (let* ((sheet (rule-sheet rule))
         (face (make-font-face :referrer (and sheet (stylesheet-referrer sheet))))
         (*base-url* (and sheet (stylesheet-url sheet))))
    (dolist (decl (at-rule-declarations rule))
      (let ((name (decl-name decl))
            (values (split-on-ws (decl-value decl))))
        (cond
          ((string= name "font-family")
           (let ((v (first values)))
             (setf (font-face-family face)
                   (cond ((and (consp v) (eq (car v) :string)) (cdr v))
                         (t (join-strings (mapcar (lambda (x) (if (ident-p x) (ident-name x) ""))
                                                  values)
                                          " "))))))
          ((string= name "src")
           (dolist (part (split-on-comma (decl-value decl)))
             (let* ((items (split-on-ws part))
                    (url (and items (parse-url-value (first items))))
                    (format (let ((f (find-if (lambda (x) (and (fn-p x)
                                                               (string= (fn-name x) "format")))
                                              items)))
                              (and f (let ((arg (first (strip-ws (fn-args f)))))
                                       (cond ((and (consp arg) (eq (car arg) :string))
                                              (ascii-downcase (cdr arg)))
                                             ((ident-p arg) (ascii-downcase (ident-name arg)))
                                             (t nil)))))))
               (when url
                 (setf (font-face-sources face)
                       (append (font-face-sources face)
                               (list (cons (css-url-string url) format))))))))
          ((string= name "font-weight")
           (let ((numbers (remove nil (mapcar #'font-weight-number values))))
             (when numbers
               (setf (font-face-weight-auto face) nil
                     (font-face-weight-min face) (reduce #'min numbers)
                     (font-face-weight-max face) (reduce #'max numbers)))))
          ((string= name "font-stretch")
           (let ((numbers (mapcar (lambda (v)
                                    (cond ((and (token-percentage-p v) (>= (cdr v) 0)) (cdr v))
                                          ((ident-p v)
                                           (cdr (assoc (value-keyword v) *font-stretch-keywords*)))))
                                  values)))
             (when (and numbers (<= (length numbers) 2) (notany #'null numbers))
               (setf (font-face-stretch face)
                     (cons (reduce #'min numbers) (reduce #'max numbers))))))
          ((string= name "font-style")
           (setf (font-face-italic face)
                 (and (member (value-keyword (first values)) '(:italic :oblique)) t)))
          ((string= name "size-adjust")
           (let ((v (first values)))
             (when (and v (null (rest values)) (token-percentage-p v) (>= (cdr v) 0))
               (setf (font-face-size-adjust face) (/ (cdr v) 100)))))
          ((string= name "unicode-range")
           (setf (font-face-ranges face) (parse-unicode-range (decl-value decl)))))))
    (and (plusp (length (font-face-family face)))
         (font-face-sources face)
         face)))

(defun font-face-covers-p (face low high)
  "True when FACE is for some character in LOW..HIGH."
  (or (null (font-face-ranges face))
      (some (lambda (range) (and (<= (car range) high) (>= (cdr range) low)))
            (font-face-ranges face))))

(defun engine-font-faces (engine)
  "The FONT-FACEs of the style sheets of ENGINE, in order."
  (remove nil (mapcar #'parse-font-face (font-face-rules engine))))

;;; ---- cssText of an @font-face rule (as Chrome: invalid descriptors are dropped)

(defparameter *generic-family-names*
  '("serif" "sans-serif" "cursive" "fantasy" "monospace" "system-ui" "math" "emoji"
    "fangsong" "ui-serif" "ui-sans-serif" "ui-monospace" "ui-rounded"))

(defun css-wide-keyword-name-p (name)
  (member (ascii-downcase name) '("inherit" "initial" "unset" "revert" "revert-layer" "default")
          :test #'string=))

(defun font-family-name-text (name)
  "NAME as Chrome serializes a family name: an identifier, or quoted when it
is not one."
  (if (and (plusp (length name))
           (every (lambda (c) (or (name-char-p c) (char= c #\-))) name)
           (not (ascii-digit-p (char name 0)))
           (not (and (char= (char name 0) #\-)
                     (or (= (length name) 1) (ascii-digit-p (char name 1)))))
           (not (css-wide-keyword-name-p name))
           (not (member (ascii-downcase name) *generic-family-names* :test #'string=)))
      name
      (with-output-to-string (out) (serialize-string name out))))

(defun family-name-of (values &optional allow-generic)
  "The family name of VALUES (one string, or identifiers), or NIL."
  (cond ((and values (null (rest values)) (consp (first values))
              (eq (car (first values)) :string))
         (cdr (first values)))
        ((and values (every #'ident-p values)
              (notany (lambda (v) (css-wide-keyword-name-p (ident-name v))) values)
              (or allow-generic (rest values)
                  (not (member (ascii-downcase (ident-name (first values)))
                               *generic-family-names* :test #'string=))))
         (join-strings (mapcar #'ident-name values) " "))
        (t nil)))

(defun serialize-values-text (values)
  (with-output-to-string (out)
    (loop for (v . more) on values
          do (serialize-component-values (list v) out)
             (when more (write-char #\Space out)))))

(defun font-face-src-text (values)
  (let ((parts '()))
    (dolist (part (split-on-comma values))
      (let* ((items (split-on-ws part))
             (first (first items)))
        (cond
          ;; local(<family-name>)
          ((and (fn-p first) (string= (fn-name first) "local") (null (rest items)))
           (let ((name (family-name-of (split-on-ws (fn-args first)) t)))
             (when name
               (push (with-output-to-string (out)
                       (write-string "local(" out) (serialize-string name out)
                       (write-char #\) out))
                     parts))))
          ((or (and (consp first) (eq (car first) :url))
               (and (fn-p first) (string= (fn-name first) "url")))
           (let ((text (with-output-to-string (out)
                         (serialize-component-values (list first) out)))
                 (ok t) (seen-format nil) (seen-tech nil))
             (dolist (item (rest items))
               (let ((args (and (fn-p item) (split-on-ws (fn-args item)))))
                 (cond
                   ((and (fn-p item) (string= (fn-name item) "format") (not seen-format)
                         (not seen-tech) args (null (rest args)))
                    (let* ((arg (first args))
                           (name (cond ((and (consp arg) (eq (car arg) :string))
                                        (ascii-downcase (cdr arg)))
                                       ((ident-p arg) (ascii-downcase (ident-name arg))))))
                      (setf seen-format t)
                      (if (member name '("woff" "woff2" "truetype" "opentype" "collection"
                                         "embedded-opentype")
                                  :test #'equal)
                          (setf text (format nil "~A format(\"~A\")" text name))
                          (setf ok nil))))
                   ((and (fn-p item) (string= (fn-name item) "tech") (not seen-tech)
                         args (every #'ident-p (remove #\, args)))
                    (setf seen-tech t
                          text (format nil "~A tech(~{~A~^, ~})" text
                                       (mapcar (lambda (v) (ascii-downcase (ident-name v)))
                                               (remove #\, args)))))
                   (t (setf ok nil)))))
             (when ok (push text parts))))
          (t nil))))
    (and parts (format nil "~{~A~^, ~}" (nreverse parts)))))

(defun font-face-angle-ok-p (v)
  (and (token-dimension-p v)
       (member (keyword-of (cddr v)) *angle-units*)
       (or (not (eq (keyword-of (cddr v)) :deg)) (<= -90 (cadr v) 90))))

(defun font-face-descriptor-text (name values)
  "The text of the @font-face descriptor NAME with the component VALUES, or
NIL when it is not a valid one."
  (let ((items (split-on-ws values)))
    (flet ((one-of (&rest names)
             (and items (null (rest items)) (ident-p (first items))
                  (let ((k (ascii-downcase (ident-name (first items)))))
                    (and (member k names :test #'string=) k))))
           (percentage-ok (v) (and (token-percentage-p v) (>= (cdr v) 0))))
      (cond
        ((some (lambda (v) (and (fn-p v) (member (fn-name v) '("var" "env") :test #'string=)))
               items)
         nil)
        ((string= name "font-family")
         (let ((family (and (notany (lambda (v) (eql v #\,)) items) (family-name-of items))))
           (and family (font-family-name-text family))))
        ((string= name "src") (font-face-src-text values))
        ((string= name "font-weight")
         (cond ((one-of "normal" "bold"))
               ((and items (<= (length items) 2)
                     (every (lambda (v) (and (token-number-p v) (<= 1 (cdr v) 1000))) items))
                (serialize-values-text items))))
        ((string= name "font-style")
         (cond ((one-of "normal" "italic" "oblique"))
               ((and (ident-is (first items) "oblique") (<= 2 (length items) 3)
                     (every #'font-face-angle-ok-p (rest items)))
                (format nil "oblique ~A" (serialize-values-text (rest items))))))
        ((string= name "font-stretch")
         (cond ((one-of "normal" "ultra-condensed" "extra-condensed" "condensed"
                        "semi-condensed" "semi-expanded" "expanded" "extra-expanded"
                        "ultra-expanded"))
               ((and items (<= (length items) 2) (every #'percentage-ok items))
                (serialize-values-text items))))
        ((string= name "font-display")
         (one-of "auto" "block" "swap" "fallback" "optional"))
        ((string= name "unicode-range")
         (let ((ranges (parse-unicode-range values)))
           (and ranges
                (every (lambda (v) (or (eql v #\,) (and (consp v) (eq (car v) :urange))))
                       items)
                (= (length ranges) (count-if #'consp items))
                (format nil "~{~A~^, ~}"
                        (mapcar (lambda (r)
                                  (if (= (car r) (cdr r))
                                      (format nil "U+~X" (car r))
                                      (format nil "U+~X-~X" (car r) (cdr r))))
                                ranges)))))
        ((string= name "size-adjust")
         (and items (null (rest items)) (percentage-ok (first items))
              (serialize-values-text items)))
        ((member name '("ascent-override" "descent-override" "line-gap-override")
                 :test #'string=)
         (or (one-of "normal")
             (and items (null (rest items)) (percentage-ok (first items))
                  (serialize-values-text items))))
        ((member name '("font-feature-settings" "font-variation-settings" "font-variant")
                 :test #'string=)
         (and items (strip-ascii-ws-text (serialize-component-values (strip-ws values)))))
        (t nil)))))

(defun strip-ascii-ws-text (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) text))

(defun font-face-descriptor-entries (declarations)
  "The (name text) of the valid descriptors among the @font-face DECLARATIONS,
in order; a later one replaces an earlier one and takes its place at the end."
  (let ((entries '()))
    (dolist (decl declarations (nreverse entries))
      (let ((text (and (not (decl-important decl))
                       (font-face-descriptor-text (decl-name decl) (decl-value decl)))))
        (when text
          (setf entries (cons (list (decl-name decl) text)
                              (remove (decl-name decl) entries :key #'first
                                                               :test #'string=))))))))
