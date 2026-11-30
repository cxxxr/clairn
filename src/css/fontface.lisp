;;;; @font-face rules: their descriptors.

(in-package :clairn.css)

(export '(font-face font-face-p font-face-family font-face-sources font-face-weight-min
          font-face-weight-max font-face-italic font-face-ranges font-face-covers-p font-face-referrer
          font-face-size-adjust font-face-weight-auto
          parse-font-face engine-font-faces))

(defstruct font-face
  (family "" :type string)
  (sources '())              ; list of (url-string . format or NIL), in order
  (weight-min 400)
  (weight-max 400)
  (weight-auto t)            ; no font-weight: the weights of the font (a variable font)
  (italic nil)
  (ranges '())               ; list of (low . high) code points; () means all
  (size-adjust 1)            ; size-adjust: the scale of the glyphs and the metrics
  (referrer nil))            ; the URL string of its style sheet when fetched, or NIL

(defun font-weight-number (value)
  (cond ((token-number-p value) (cdr value))
        ((ident-is value "normal") 400)
        ((ident-is value "bold") 700)
        (t nil)))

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
