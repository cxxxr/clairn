;;;; Web fonts: the fonts of @font-face rules that the page uses are
;;;; fetched and given to the platform.

(in-package :clairn.browser)

(export '(load-web-fonts))

(defparameter *font-formats* '("woff2" "woff" "truetype" "opentype")
  "The formats of font files that can be used, best first.")

(defun font-source-url (face)
  "The URL of the source of FACE to use, or NIL."
  (let ((sources (clairn.css:font-face-sources face)))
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

(defun best-font-face (faces weight italic)
  "The face among FACES (of one family) for WEIGHT and ITALIC."
  (let ((best nil) (best-score nil))
    (dolist (face faces best)
      (let* ((min (clairn.css:font-face-weight-min face))
             (max (clairn.css:font-face-weight-max face))
             (distance (cond ((<= min weight max) 0)
                             ((< weight min) (- min weight))
                             (t (- weight max))))
             (score (+ distance
                       (if (eq (and (clairn.css:font-face-italic face) t) (and italic t))
                           0
                           2000))))
        (when (or (null best-score) (< score best-score))
          (setf best face best-score score))))))

(defvar *registered-fonts* '() "URLs of the font files given to the platform.")

(defun load-web-fonts (page)
  "Fetch the web fonts that the styles of PAGE use and register them."
  (let* ((engine (page-engine page))
         (faces (clairn.css:engine-font-faces engine))
         (wanted (make-hash-table :test 'equal)))     ; (family weight italic) -> t
    (when faces
      (let ((families (make-hash-table :test 'equal)))
        (dolist (face faces)
          (when (clairn.css:font-face-covers-p face #x20 #x7E)
            (push face (gethash (ascii-downcase (clairn.css:font-face-family face)) families))))
        ;; which families, weights and styles do the elements use?
        (clairn.dom:do-descendants (node (page-document page))
          (when (clairn.dom:element-p node)
            (let ((style (clairn.dom:element-style node)))
              (when style
                (dolist (family (svref style clairn.css:+font-family+))
                  (when (and (stringp family) (gethash (ascii-downcase family) families))
                    (setf (gethash (list (ascii-downcase family)
                                         (let ((w (svref style clairn.css:+font-weight+)))
                                           (if (realp w) (round w) 400))
                                         (not (eq (svref style clairn.css:+font-style+) :normal)))
                                   wanted)
                          t)))))))
        (let ((chosen '()))
          (maphash (lambda (key value)
                     (declare (ignore value))
                     (destructuring-bind (family weight italic) key
                       (let ((face (best-font-face (gethash family families) weight italic)))
                         (when face (pushnew face chosen)))))
                   wanted)
          (setf chosen (subseq chosen 0 (min 16 (length chosen))))
          (let* ((new (remove-if (lambda (face)
                                   (let ((url (font-source-url face)))
                                     (or (null url) (member url *registered-fonts*
                                                            :test #'string=))))
                                 chosen))
                 (responses (clairn.platform:pmap
                             (lambda (face) (fetch-resource (font-source-url face)))
                             new)))
            (loop for face in new
                  for response in responses
                  do (when (and response (< (clairn.net:response-status response) 400)
                                (plusp (length (clairn.net:response-body response))))
                       (push (font-source-url face) *registered-fonts*)
                       (ignore-errors
                        (clairn.platform:register-web-font
                         (clairn.css:font-face-family face)
                         (clairn.net:response-body response)
                         (clairn.css:font-face-weight-min face)
                         (clairn.css:font-face-weight-max face)
                         (clairn.css:font-face-italic face)))))))))
    page))
