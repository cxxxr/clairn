;;;; Web fonts: the fonts of @font-face rules that the page uses are
;;;; fetched and given to the platform.  A face with a unicode-range is
;;;; fetched only when the text set in its family has a character in the
;;;; range (icon fonts in the private use area, the hundred subsets of a
;;;; CJK family of Google Fonts).

(defpackage :clairn/browser/fonts
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:controlled-response #:document-site-for-cookies
                #:fetch-resource #:load-web-fonts #:page-document #:page-engine #:page-url)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/net)
  (:import-from :clairn/platform))
(in-package :clairn/browser/fonts)

(defparameter *font-formats* '("woff2" "woff" "truetype" "opentype")
  "The formats of font files that can be used, best first.")

(defparameter *web-font-limit* 200
  "The most font files fetched for a page at a time.")

(defun font-source-url (face)
  "The URL of the source of FACE to use, or NIL."
  (let ((sources (clairn/css:font-face-sources face)))
    (or (dolist (format *font-formats* nil)
          (let ((source (find format sources :key #'cdr :test #'equal)))
            (when source (return (car source)))))
        ;; no format given: go by the file name
        (dolist (source sources nil)
          (when (and (null (cdr source))
                     (let ((url (ascii-downcase (car source))))
                       (or (search ".woff" url) (search ".ttf" url) (search ".otf" url)
                           (string-prefix-p "data:" url))))
            (return (car source)))))))

(defun font-face-score (face weight italic)
  "How far FACE is from WEIGHT and ITALIC (0: it is for them)."
  (let ((min (clairn/css:font-face-weight-min face))
        (max (clairn/css:font-face-weight-max face)))
    (+ (cond ((<= min weight max) 0)
             ((< weight min) (- min weight))
             (t (- weight max)))
       (if (eq (and (clairn/css:font-face-italic face) t) (and italic t)) 0 2000))))

(defun best-font-faces (faces weight italic &optional (stretch 100))
  "The faces among FACES (of one family, in order) that match STRETCH,
WEIGHT and ITALIC best, as the font matching of CSS Fonts goes (the
font-stretch first; a face without one is for 100%): those of the best
score, which differ in their unicode-range."
  (flet ((stretch-score (face)
           (clairn/platform:font-stretch-score (or (clairn/css:font-face-stretch face) '(100 . 100))
                                               stretch)))
    (let* ((best-stretch (loop for face in faces minimize (stretch-score face)))
           (faces (remove-if-not (lambda (face) (= (stretch-score face) best-stretch)) faces))
           (best (loop for face in faces minimize (font-face-score face weight italic))))
      (remove-if-not (lambda (face) (= (font-face-score face weight italic) best)) faces))))

(defun font-face-range-vector (face)
  "The unicode-range of FACE as a vector of low, high, ... sorted by low."
  (let ((ranges (sort (copy-list (clairn/css:font-face-ranges face)) #'< :key #'car)))
    (coerce (loop for (low . high) in ranges collect low collect high) 'simple-vector)))

(defun range-vector-has-p (vector code)
  "True when a range of VECTOR (FONT-FACE-RANGE-VECTOR) has CODE."
  (let ((low 0) (high (1- (floor (length vector) 2))))
    ;; the last range that starts at or before CODE (ranges may overlap:
    ;; then the ones before it are tried too)
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (svref vector (* 2 middle)) code)
                   (setf low middle)
                   (setf high (1- middle)))))
    (loop for i from low downto 0
          thereis (<= (svref vector (* 2 i)) code (svref vector (1+ (* 2 i)))))))

(defun note-text-codes (codes string)
  "Add the code points of STRING to the hash table CODES (letters in both
cases: text-transform may change them)."
  (loop for c across string
        do (let ((code (char-code c)))
             (unless (or (< code 32) (gethash code codes))
               (setf (gethash code codes) t)
               (cond ((<= 97 code 122) (setf (gethash (- code 32) codes) t))
                     ((<= 65 code 90) (setf (gethash (+ code 32) codes) t)))))))

(defun pseudo-content-text (style)
  "The strings of the content property of the computed STYLE."
  (let ((content (svref style clairn/css:+content+)))
    (if (consp content)
        (apply #'concat (remove-if-not #'stringp content))
        "")))

(defun web-font-uses (page families)
  "What text PAGE sets in the web font FAMILIES (a hash table of lowercase
family -> faces): a hash table of (family weight italic stretch) -> hash table of
the code points.  The families of the font-family list are tried in turn
until one with a face for every character."
  (let ((uses (make-hash-table :test 'equal))
        (engine (page-engine page)))
    (labels ((note (style string)
               (dolist (family (svref style clairn/css:+font-family+))
                 (let ((faces (and (stringp family)
                                   (gethash (ascii-downcase family) families))))
                   (when faces
                     (let* ((key (list (ascii-downcase family)
                                       (let ((w (svref style clairn/css:+font-weight+)))
                                         (if (realp w) (round w) 400))
                                       (not (eq (svref style clairn/css:+font-style+)
                                                :normal))
                                       (clairn/css:font-stretch-percent
                                        (svref style clairn/css:+font-stretch+))))
                            (codes (or (gethash key uses)
                                       (setf (gethash key uses)
                                             (let ((table (make-hash-table)))
                                               ;; the first available font is the
                                               ;; first with a space (its metrics)
                                               (setf (gethash 32 table) t)
                                               table)))))
                       (note-text-codes codes string)
                       (when (some (lambda (face) (null (clairn/css:font-face-ranges face)))
                                   faces)
                         (return))))))))
      ;; (not under an element that is not shown, display: none, such as the
      ;; text of a script or a style: Chrome loads no font for it either)
      (let* ((root (page-document page))
             (node (clairn/dom:node-first-child root)))
        (loop while node
              do (let ((hidden nil))
                   (cond
                     ((clairn/dom:text-p node)
                      (let ((parent (clairn/dom:node-parent node)))
                        (when (and (clairn/dom:element-p parent) (clairn/dom:element-style parent))
                          (note (clairn/dom:element-style parent) (clairn/dom:text-data node)))))
                     ((clairn/dom:element-p node)
                      (let ((style (clairn/dom:element-style node)))
                        (cond
                          ((null style))
                          ((eq (svref style clairn/css:+display+) :none) (setf hidden t))
                          (t
                           ;; an element with no text still has the space of its font
                           (note style "")
                           (let ((value (and (member (clairn/dom:element-local-name node)
                                                     '("input" "textarea" "button" "select")
                                                     :test #'string=)
                                             (or (clairn/dom:get-attribute node "value")
                                                 (clairn/dom:get-attribute node "placeholder")))))
                             (when value (note style value)))
                           (when (getf (clairn/dom:node-plist node) :pseudo-entries)
                             (dolist (pseudo '(:before :after))
                               (let ((pseudo-style (handler-case
                                                       (clairn/css:pseudo-style engine node pseudo)
                                                     (error () nil))))
                                 (when pseudo-style
                                   (note pseudo-style (pseudo-content-text pseudo-style)))))))))))
                   (setf node (if hidden
                                  (clairn/dom:next-skipping-children node root)
                                  (clairn/dom:next-in-tree node root)))))))
    uses))

(defvar *registered-fonts* '()
  "(URL family weight-min italic stretch) of the font files given to the platform.")

(defun font-face-key (face)
  (list (font-source-url face) (ascii-downcase (clairn/css:font-face-family face))
        (clairn/css:font-face-weight-min face) (clairn/css:font-face-italic face)
        (clairn/css:font-face-stretch face)))

(defun wanted-font-faces (families uses)
  "The faces to load for USES (WEB-FONT-USES): for each family, weight,
style and stretch, the best faces whose unicode-range has a character of the text."
  (let ((chosen '()) (vectors (make-hash-table :test 'eq)))
    (maphash
     (lambda (key codes)
       (destructuring-bind (family weight italic stretch) key
         (dolist (face (best-font-faces (gethash family families) weight italic stretch))
           (unless (member face chosen)
             (when (or (null (clairn/css:font-face-ranges face))
                       (let ((vector (or (gethash face vectors)
                                         (setf (gethash face vectors)
                                               (font-face-range-vector face)))))
                         (block found
                           (maphash (lambda (code value)
                                      (declare (ignore value))
                                      (when (range-vector-has-p vector code)
                                        (return-from found t)))
                                    codes)
                           nil)))
               (push face chosen))))))
     uses)
    (nreverse chosen)))

(defun load-web-fonts (page)
  "Fetch the web fonts that the styles of PAGE use and register them."
  (let ((faces (clairn/css:engine-font-faces (page-engine page))))
    (when faces
      (let ((families (make-hash-table :test 'equal)))
        (dolist (face faces)
          (push face (gethash (ascii-downcase (clairn/css:font-face-family face)) families)))
        (maphash (lambda (family list) (setf (gethash family families) (nreverse list)))
                 families)
        (let* ((chosen (wanted-font-faces families (web-font-uses page families)))
               (new (remove-if (lambda (face)
                                 (or (null (font-source-url face))
                                     (member (font-face-key face) *registered-fonts*
                                             :test #'equal)))
                               chosen))
               (new (subseq new 0 (min *web-font-limit* (length new))))
               ;; (those that the service worker of the document answers,
               ;; first: CONTROLLED-RESPONSE)
               (answered (mapcar (lambda (face)
                                   (multiple-value-bind (response handled)
                                       (controlled-response
                                        (page-document page) (font-source-url face) "font"
                                        :referrer (clairn/css:font-face-referrer face)
                                        :mode "cors" :credentials "same-origin")
                                     (if handled (list response) :network)))
                                 new))
               (responses (clairn/platform:pmap
                           (lambda (face)
                             (let ((known (nth (position face new) answered)))
                               (if (consp known)
                                   (first known)
                                   ;; (as Chrome, the Referer is the URL of the style sheet)
                                   (fetch-resource (font-source-url face)
                                                   :referrer (or (clairn/css:font-face-referrer face)
                                                                 (page-url page))
                                                   :site-for-cookies (document-site-for-cookies
                                                                      (page-document page))
                                                   :destination :font))))
                           new)))
          (loop for face in new
                for response in responses
                do (when (and response (< (clairn/net:response-status response) 400)
                              (plusp (length (clairn/net:response-body response))))
                     (push (font-face-key face) *registered-fonts*)
                     (handler-case
                      (clairn/platform:register-web-font
                       (clairn/css:font-face-family face)
                       (clairn/net:response-body response)
                       (clairn/css:font-face-weight-min face)
                       (clairn/css:font-face-weight-max face)
                       (clairn/css:font-face-italic face)
                       (clairn/css:font-face-ranges face)
                       (clairn/css:font-face-size-adjust face)
                       (clairn/css:font-face-weight-auto face)
                       (clairn/css:font-face-stretch face))
                       (error () nil))))))))
  page)
