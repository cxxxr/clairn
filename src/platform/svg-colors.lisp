;;;; SVG text with its color keywords written as #rrggbb, for a rasterizer
;;;; that knows only a few names (nanosvg on SBCL draws the others gray).
;;;; Portable: only ANSI Common Lisp.

(in-package :clairn.platform)

(defparameter +svg-color-properties+
  '("fill" "stroke" "stop-color" "flood-color" "lighting-color" "color")
  "The SVG properties whose value can be a color.")

(defvar *svg-color-hex* nil
  "Color keyword (lower case) -> \"#rrggbb\", made when first needed.")

(defun svg-color-hex (name)
  "The \"#rrggbb\" of the CSS color keyword NAME (any case), or NIL."
  (unless *svg-color-hex*
    (let ((table (make-hash-table :test 'equal)))
      (loop for (keyword hex) on (split-ascii-whitespace *css-color-keyword-data*) by #'cddr
            do (setf (gethash keyword table) (concat "#" hex)))
      (setf *svg-color-hex* table)))
  (values (gethash (ascii-downcase name) *svg-color-hex*)))

(defun svg-color-value-with-hex (value property)
  "VALUE of the color PROPERTY (lower case) with every color keyword
written as #rrggbb (transparent: none for fill and stroke).  The inside of
url(...) and of strings, and names that are part of a longer word or of a
#hash, stay as they are."
  (let ((n (length value)) (i 0) (changed nil))
    (let ((result
            (with-output-to-string (out)
              (loop
                (when (>= i n) (return))
                (let ((c (char value i)))
                  (cond
                    ((or (char= c #\") (char= c #\'))
                     (let ((end (or (position c value :start (1+ i)) (1- n))))
                       (write-string value out :start i :end (1+ end))
                       (setf i (1+ end))))
                    ((or (ascii-alpha-p c) (char= c #\-) (char= c #\_) (char= c #\#)
                         (char= c #\\) (ascii-digit-p c) (>= (char-code c) 128))
                     (let ((start i))
                       (incf i)
                       (loop while (and (< i n)
                                        (let ((d (char value i)))
                                          (or (ascii-alphanumeric-p d) (char= d #\-)
                                              (char= d #\_) (char= d #\\)
                                              (>= (char-code d) 128))))
                             do (incf i))
                       (let* ((word (subseq value start i))
                              (lower (ascii-downcase word)))
                         (cond
                           ((and (< i n) (char= (char value i) #\()
                                 (string= lower "url"))
                            ;; url(...) as it is
                            (let ((end (or (position #\) value :start i) (1- n))))
                              (write-string value out :start start :end (1+ end))
                              (setf i (1+ end))))
                           ((and (< i n) (char= (char value i) #\())
                            ;; a function name (rgb, ...)
                            (write-string word out))
                           ((and (string= lower "transparent")
                                 (member property '("fill" "stroke") :test #'string=))
                            (setf changed t)
                            (write-string "none" out))
                           ((and (ascii-alpha-p c) (svg-color-hex lower))
                            (setf changed t)
                            (write-string (svg-color-hex lower) out))
                           (t (write-string word out))))))
                    (t (write-char c out) (incf i))))))))
      (if changed result value))))

(defun svg-declarations-with-hex (css)
  "The CSS text CSS (a style attribute or the content of <style>) with the
values of its color declarations written by SVG-COLOR-VALUE-WITH-HEX."
  (let ((n (length css)) (start 0))
    (with-output-to-string (out)
      ;; each piece between ; { and } is a declaration or a selector
      (loop
        (let* ((end (or (position-if (lambda (c) (find c ";{}")) css :start start) n))
               (colon (position #\: css :start start :end end))
               (property (and colon (ascii-downcase
                                     (strip-ascii-whitespace (subseq css start colon))))))
          (cond
            ((and property
                  (member property +svg-color-properties+ :test #'string=)
                  ;; (a selector such as "a:hover" is followed by "{")
                  (not (and (< end n) (char= (char css end) #\{))))
             (write-string css out :start start :end (1+ colon))
             (write-string (svg-color-value-with-hex (subseq css (1+ colon) end) property)
                           out))
            (t (write-string css out :start start :end end)))
          (when (>= end n) (return))
          (write-char (char css end) out)
          (setf start (1+ end)))))))

(defun svg-name-char-p (c)
  (or (ascii-alphanumeric-p c) (find c "-_:.") (>= (char-code c) 128)))

(defun svg-with-hex-colors (text)
  "The SVG (XML) TEXT with the color keywords of its presentation
attributes, style attributes and <style> elements written as #rrggbb.
Returns TEXT itself when nothing changes."
  (let ((n (length text)) (i 0) (changed nil))
    (let ((result
            (with-output-to-string (out)
              (labels ((copy-until (string)
                         ;; copy up to and including STRING (or to the end)
                         (let ((end (search string text :start2 i)))
                           (setf end (if end (+ end (length string)) n))
                           (write-string text out :start i :end end)
                           (setf i end)))
                       (emit (old new)
                         (unless (string= old new) (setf changed t))
                         (write-string new out))
                       (tag ()
                         ;; at "<name": the start tag, with its attributes
                         (let ((start i))
                           (incf i)
                           (loop while (and (< i n) (svg-name-char-p (char text i)))
                                 do (incf i))
                           (let ((name (ascii-downcase (subseq text (1+ start) i))))
                             (write-string text out :start start :end i)
                             (loop
                               (when (>= i n) (return))
                               (let ((c (char text i)))
                                 (cond
                                   ((char= c #\>)
                                    (write-char c out) (incf i)
                                    (when (and (string= name "style")
                                               (not (char= (char text (- i 2)) #\/)))
                                      (style-content))
                                    (return))
                                   ((svg-name-char-p c)
                                    (attribute))
                                   (t (write-char c out) (incf i))))))))
                       (attribute ()
                         (let ((start i))
                           (loop while (and (< i n) (svg-name-char-p (char text i)))
                                 do (incf i))
                           (let ((name (ascii-downcase (subseq text start i))))
                             (write-string text out :start start :end i)
                             ;; = and the quoted value
                             (loop while (and (< i n) (ascii-whitespace-p (char text i)))
                                   do (write-char (char text i) out) (incf i))
                             (when (and (< i n) (char= (char text i) #\=))
                               (write-char #\= out) (incf i)
                               (loop while (and (< i n) (ascii-whitespace-p (char text i)))
                                     do (write-char (char text i) out) (incf i))
                               (when (and (< i n) (find (char text i) "\"'"))
                                 (let* ((q (char text i))
                                        (end (or (position q text :start (1+ i)) n))
                                        (value (subseq text (1+ i) end)))
                                   (write-char q out)
                                   (cond
                                     ((member name +svg-color-properties+ :test #'string=)
                                      (emit value (svg-color-value-with-hex value name)))
                                     ((string= name "style")
                                      (emit value (svg-declarations-with-hex value)))
                                     (t (write-string value out)))
                                   (when (< end n) (write-char q out))
                                   (setf i (min n (1+ end)))))))))
                       (style-content ()
                         ;; the content of <style>, to </style
                         (let* ((end (or (search "</style" text :start2 i
                                                 :test #'char-equal)
                                         n))
                                (css (subseq text i end)))
                           (emit css (svg-declarations-with-hex css))
                           (setf i end))))
                (loop
                  (let ((lt (position #\< text :start i)))
                    (unless lt
                      (write-string text out :start i)
                      (return))
                    (write-string text out :start i :end lt)
                    (setf i lt)
                    (cond
                      ((string-prefix-p "<!--" text :start i) (copy-until "-->"))
                      ((string-prefix-p "<![CDATA[" text :start i) (copy-until "]]>"))
                      ((string-prefix-p "<?" text :start i) (copy-until "?>"))
                      ((string-prefix-p "<!" text :start i)
                       ;; a DOCTYPE, perhaps with an internal subset
                       (let ((bracket (position #\[ text :start i))
                             (close (position #\> text :start i)))
                         (if (and bracket close (< bracket close))
                             (copy-until "]>")
                             (copy-until ">"))))
                      ((and (< (1+ i) n) (ascii-alpha-p (char text (1+ i)))) (tag))
                      (t (write-char #\< out) (incf i)))))))))
      (if changed result text))))
