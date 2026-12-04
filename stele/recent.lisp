;;;; The recent documents of the desktop (UI:ADD-RECENT-DOCUMENT): the file
;;;; of freedesktop.org's desktop bookmarks, ~/.local/share/recently-used.xbel
;;;; ($XDG_DATA_HOME/recently-used.xbel), which GTK's file dialogs, GNOME's
;;;; Files and the "recent" lists of the desktops read.
;;;;
;;;; The file is written as GTK (GBookmarkFile) writes it, and changed in
;;;; place: a bookmark of the same file gets the times of its visit and our
;;;; application (its count) in its applications; else a new bookmark is put
;;;; at the end.  What else the file holds is kept as it is.  A file that is
;;;; not an XBEL file (no <xbel ...>...</xbel>) is not touched.  The new text
;;;; is written to another file of the directory that is renamed over the
;;;; old one, as GLib does: a reader never sees half of it.

(defpackage :stele/recent
  (:use :cl)
  (:import-from :clairn/util) (:import-from :clairn/platform) (:import-from :clairn/encoding)
  (:export #:recent-file #:*recent-file* #:add-recent-document #:update-recent-text #:file-uri
           #:mime-type #:iso-time))

(in-package :stele/recent)

(defvar *recent-file* nil
  "The file of the recent documents in place of the desktop's (tests), or NIL.")

(defun recent-file ()
  "The file of the recent documents: *RECENT-FILE*, else
$XDG_DATA_HOME/recently-used.xbel, else ~/.local/share/recently-used.xbel
\(NIL without a home)."
  (let ((xdg (clairn/platform:getenv "XDG_DATA_HOME"))
        (home (clairn/platform:getenv "HOME")))
    (flet ((dir (s) (if (clairn/util:string-suffix-p "/" s) s (clairn/util:concat s "/"))))
      (cond (*recent-file*)
            ((and xdg (plusp (length xdg))) (clairn/util:concat (dir xdg) "recently-used.xbel"))
            ((and home (plusp (length home)))
             (clairn/util:concat (dir home) ".local/share/recently-used.xbel"))
            (t nil)))))

;;; ---- the text of the file

(defun file-uri (path)
  "The file: URI of the absolute PATH, escaped as GLib does
\(g_filename_to_uri): the octets of UTF-8 that are not a letter, a digit or
one of !$&'()*+,-./:=@_~ as %XX."
  (with-output-to-string (out)
    (write-string "file://" out)
    (loop for octet across (clairn/encoding:encode-utf8 path)
          do (if (or (<= 48 octet 57) (<= 65 octet 90) (<= 97 octet 122)
                     (find (code-char octet) "!$&'()*+,-./:=@_~"))
                 (write-char (code-char octet) out)
                 (format out "%~:@(~2,'0X~)" octet)))))

(defun escape-xml (string)
  "STRING for the text of XML or an attribute (as g_markup_escape_text)."
  (with-output-to-string (out)
    (loop for char across string
          do (case char
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\' (write-string "&apos;" out))
               (#\" (write-string "&quot;" out))
               (t (write-char char out))))))

(defparameter *mime-types*
  '(("txt" . "text/plain") ("text" . "text/plain") ("md" . "text/markdown")
    ("html" . "text/html") ("htm" . "text/html") ("css" . "text/css")
    ("js" . "text/javascript") ("json" . "application/json") ("xml" . "application/xml")
    ("csv" . "text/csv") ("lisp" . "text/x-common-lisp") ("lsp" . "text/x-common-lisp")
    ("asd" . "text/x-common-lisp") ("sexp" . "text/plain") ("svg" . "image/svg+xml")
    ("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp") ("pdf" . "application/pdf")))

(defun mime-type (path)
  "The MIME type of the file PATH by its extension (application/octet-stream
when it is not known)."
  (let ((slash (or (position #\/ path :from-end t) -1))
        (dot (position #\. path :from-end t)))
    (or (and dot (> dot (1+ slash))
             (cdr (assoc (clairn/util:ascii-downcase (subseq path (1+ dot))) *mime-types*
                         :test #'string=)))
        "application/octet-stream")))

(defun iso-time (&optional (universal-time (get-universal-time)))
  "UNIVERSAL-TIME in UTC as XBEL has it: 2026-12-03T10:00:00.000000Z."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.000000Z"
            year month day hour minute second)))

(defun space-char-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return)))

(defun find-tag (text name start end)
  "The start (at <) and end (at >) of the first tag NAME (\"bookmark\",
not \"bookmark:applications\") in TEXT between START and END."
  (let ((open (clairn/util:concat "<" name)))
    (loop for pos = (search open text :start2 start :end2 end)
          while pos
          do (let ((after (+ pos (length open))))
               (when (and (< after end)
                          (or (space-char-p (char text after))
                              (member (char text after) '(#\> #\/))))
                 (let ((close (position #\> text :start after :end end)))
                   (return (and close (values pos close))))))
             (setf start (1+ pos)))))

(defun attribute-position (text tag-start tag-end name)
  "The start and end of the value of the attribute NAME of the tag at
TAG-START..TAG-END (with double quotes), or NIL."
  (let ((key (clairn/util:concat name "=\"")))
    (loop for pos = (search key text :start2 tag-start :end2 tag-end)
          while pos
          do (when (space-char-p (char text (1- pos)))
               (let* ((value-start (+ pos (length key)))
                      (value-end (position #\" text :start value-start :end tag-end)))
                 (return (and value-end (values value-start value-end)))))
             (setf tag-start (1+ pos)))))

(defun attribute (text tag-start tag-end name)
  (multiple-value-bind (start end) (attribute-position text tag-start tag-end name)
    (and start (subseq text start end))))

(defun set-attribute (text tag-start tag-end name value)
  "TEXT with the attribute NAME of the tag at TAG-START..TAG-END set to VALUE
\(escaped already)."
  (multiple-value-bind (start end) (attribute-position text tag-start tag-end name)
    (if start
        (clairn/util:concat (subseq text 0 start) value (subseq text end))
        (let ((at (if (char= (char text (1- tag-end)) #\/) (1- tag-end) tag-end)))
          (clairn/util:concat (subseq text 0 at) " " name "=\"" value "\"" (subseq text at))))))

(defun set-attributes (text tag-start name-values)
  "TEXT with the attributes of the tag at TAG-START set: NAME-VALUES is a plist
of strings."
  (loop for (name value) on name-values by #'cddr
        do (let ((tag-end (position #\> text :start tag-start)))
             (setf text (set-attribute text tag-start tag-end name value))))
  text)

(defparameter *xbel-start*
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<xbel version=\"1.0\"
      xmlns:bookmark=\"http://www.freedesktop.org/standards/desktop-bookmarks\"
      xmlns:mime=\"http://www.freedesktop.org/standards/shared-mime-info\"
>
</xbel>
")

(defun application-element (application exec time indent)
  (format nil "~A<bookmark:application name=\"~A\" exec=\"~A\" modified=\"~A\" count=\"1\"/>~%"
          indent (escape-xml application) (escape-xml exec) time))

(defun bookmark-element (href mime application exec time)
  (format nil "  <bookmark href=\"~A\" added=\"~A\" modified=\"~A\" visited=\"~A\">
    <info>
      <metadata owner=\"http://freedesktop.org\">
        <mime:mime-type type=\"~A\"/>
        <bookmark:applications>
~A        </bookmark:applications>
      </metadata>
    </info>
  </bookmark>~%"
          href time time time (escape-xml mime)
          (application-element application exec time "          ")))

(defun line-start (text position)
  "The position after the newline in front of POSITION (where its line starts)."
  (let ((newline (position #\Newline text :end position :from-end t)))
    (if newline (1+ newline) 0)))

(defun with-namespaces (text)
  "TEXT whose <xbel> declares the namespaces bookmark: and mime: (the
elements of a new bookmark have them)."
  (multiple-value-bind (start end) (find-tag text "xbel" 0 (length text))
    (loop for (prefix uri) in '(("bookmark" "http://www.freedesktop.org/standards/desktop-bookmarks")
                                ("mime" "http://www.freedesktop.org/standards/shared-mime-info"))
          do (unless (attribute-position text start end (clairn/util:concat "xmlns:" prefix))
               (setf text (set-attribute text start end (clairn/util:concat "xmlns:" prefix) uri))
               (setf end (position #\> text :start start))))
    text))

(defun visit-bookmark (text start end application exec time)
  "TEXT with the bookmark element at START..END (after its </bookmark>)
visited at TIME by APPLICATION."
  (let ((element (set-attributes (subseq text start end) 0
                                 (list "modified" time "visited" time)))
        (name (escape-xml application))
        (found nil))
    ;; our application among its applications: one more visit
    (let ((from 0))
      (loop
        (multiple-value-bind (tag-start tag-end)
            (find-tag element "bookmark:application" from (length element))
          (unless tag-start (return))
          (when (equal (attribute element tag-start tag-end "name") name)
            (let* ((count (attribute element tag-start tag-end "count"))
                   (n (or (and count (parse-integer count :junk-allowed t)) 0)))
              (setf element (set-attributes element tag-start
                                            (list "modified" time
                                                  "count" (princ-to-string (1+ n))))
                    found t)
              (return)))
          (setf from (1+ tag-end)))))
    (unless found
      (let ((applications-end (search "</bookmark:applications>" element))
            (info-end (search "</info>" element))
            (bookmark-end (search "</bookmark>" element :from-end t)))
        (setf element
              (cond (applications-end
                     (let ((at (line-start element applications-end)))
                       (clairn/util:concat (subseq element 0 at)
                                           (application-element application exec time "          ")
                                           (subseq element at))))
                    (info-end
                     (let ((at (line-start element info-end)))
                       (clairn/util:concat
                        (subseq element 0 at)
                        (format nil "      <metadata owner=\"http://freedesktop.org\">~%        <bookmark:applications>~%~A        </bookmark:applications>~%      </metadata>~%"
                                (application-element application exec time "          "))
                        (subseq element at))))
                    (bookmark-end
                     (let ((at (line-start element bookmark-end)))
                       (clairn/util:concat
                        (subseq element 0 at)
                        (format nil "    <info>~%      <metadata owner=\"http://freedesktop.org\">~%        <bookmark:applications>~%~A        </bookmark:applications>~%      </metadata>~%    </info>~%"
                                (application-element application exec time "          "))
                        (subseq element at))))
                    (t element)))))
    (clairn/util:concat (subseq text 0 start) element (subseq text end))))

(defun update-recent-text (text path &key application exec (time (iso-time)) (mime (mime-type path)))
  "The text of the file of recent documents TEXT (NIL: there is none yet)
with the file PATH visited at TIME by APPLICATION (its name; EXEC is the
command that opens a file with it, %u being the URI).  NIL when TEXT is not
an XBEL file that can be changed."
  (let* ((text (or text *xbel-start*))
         (href (escape-xml (file-uri path)))
         (exec (or exec (format nil "'~A %u'" application)))
         (xbel-end (search "</xbel>" text :from-end t)))
    (unless (and xbel-end (find-tag text "xbel" 0 xbel-end))
      (return-from update-recent-text nil))
    ;; the bookmark of the same file
    (let ((from 0))
      (loop
        (multiple-value-bind (tag-start tag-end) (find-tag text "bookmark" from xbel-end)
          (unless tag-start (return))
          (when (equal (attribute text tag-start tag-end "href") href)
            (if (char= (char text (1- tag-end)) #\/)
                ;; (<bookmark .../>: replaced by a whole one)
                (return-from update-recent-text
                  (update-recent-text (clairn/util:concat (subseq text 0 tag-start)
                                                          (subseq text (1+ tag-end)))
                                      path :application application :exec exec :time time
                                           :mime mime))
                (let ((close (search "</bookmark>" text :start2 tag-end :end2 xbel-end)))
                  (unless close
                    (return-from update-recent-text nil))
                  (return-from update-recent-text
                    (visit-bookmark text tag-start (+ close (length "</bookmark>"))
                                    application exec time)))))
          (setf from (1+ tag-end)))))
    ;; a new one at the end
    (let ((text (with-namespaces text)))
      (let* ((xbel-end (search "</xbel>" text :from-end t))
             (at (line-start text xbel-end)))
        (clairn/util:concat (subseq text 0 at)
                            (bookmark-element href mime application exec time)
                            (subseq text at))))))

;;; ---- the file

(defun read-text (path)
  "The text of the file PATH: NIL when there is none, :BAD when it cannot be
read as UTF-8."
  (when (clairn/platform:file-exists-p path)
    (handler-case (clairn/encoding:decode-utf8-strict (clairn/platform:read-file-octets path))
      (error () :bad))))

(defun directory-of (path)
  (let ((slash (position #\/ path :from-end t)))
    (and slash (subseq path 0 (1+ slash)))))

(defun add-recent-document (path &key (file (recent-file)) (application "stele") exec)
  "Add the file PATH (absolute) to the recent documents of the desktop, in
FILE: opened by APPLICATION (the name of the program: the class of its
windows), with the command EXEC.  True when FILE was written."
  (when (and file (plusp (length path)) (char= (char path 0) #\/))
    (let ((old (read-text file)))
      (unless (eq old :bad)
        (let ((new (update-recent-text old path :application application :exec exec)))
          (when new
            (handler-case
                (let ((directory (directory-of file))
                      (temporary (clairn/util:concat file ".clairn-"
                                                     (princ-to-string (clairn/platform:current-time-ms)))))
                  (when directory (clairn/platform:ensure-directory directory))
                  (clairn/platform:write-file-octets temporary (clairn/encoding:encode-utf8 new))
                  (handler-case (clairn/platform:move-file temporary file)
                    (error ()
                      ;; (no rename: written in place)
                      (clairn/platform:write-file-octets file (clairn/encoding:encode-utf8 new))
                      (handler-case (clairn/platform:remove-file temporary) (error () nil))))
                  t)
              (error (e)
                (format *error-output* "~&; stele: cannot add ~A to ~A: ~A~%" path file e)
                nil))))))))
