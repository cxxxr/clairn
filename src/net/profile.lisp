;;;; The profile: what the browser keeps between runs (cookies, localStorage).
;;;;
;;;; The profile is a directory (*PROFILE-DIRECTORY*, by default the
;;;; environment variable CLAIRN_PROFILE; the window uses DEFAULT-PROFILE-
;;;; DIRECTORY when that is not set).  Without one nothing is kept.  Each
;;;; part keeps a file of records there: a line per record, its fields
;;;; separated by tabs (with \\, \t, \n and \r escaped), in UTF-8.  A part
;;;; loads its file when it is first used and says that it changed with
;;;; PROFILE-CHANGED; SAVE-PROFILE writes the parts that changed.

(defpackage :clairn/net/profile
  (:use :cl :clairn.util)
  (:import-from :clairn/encoding)
  (:import-from :clairn.platform)
  (:export #:*profile-directory* #:profile-directory #:default-profile-directory
           #:register-profile-part #:profile-changed #:save-profile
           #:write-records #:read-records))
(in-package :clairn/net/profile)

(defvar *profile-directory* :unknown
  "The directory (a string ending in /) where the profile is kept, or NIL.")

(defun directory-name (string)
  (and string (plusp (length string))
       (if (char= (char string (1- (length string))) #\/) string (concat string "/"))))

(defun profile-directory ()
  (when (eq *profile-directory* :unknown)
    (setf *profile-directory* (directory-name (clairn.platform:getenv "CLAIRN_PROFILE"))))
  *profile-directory*)

(defun default-profile-directory ()
  "Where the window keeps its profile when CLAIRN_PROFILE is not set:
$XDG_DATA_HOME/clairn/ or ~/.local/share/clairn/ (NIL when the environment
variable is set, also when it is empty: then nothing is kept)."
  (unless (clairn.platform:getenv "CLAIRN_PROFILE")
    (let ((data (directory-name (clairn.platform:getenv "XDG_DATA_HOME")))
          (home (directory-name (clairn.platform:getenv "HOME"))))
      (cond (data (concat data "clairn/"))
            (home (concat home ".local/share/clairn/"))))))

(defvar *profile-savers* '()
  "Alist name -> function of a directory that writes that part of the profile.")

(defvar *profile-changed* '()
  "The names of the parts that changed since they were saved.")

(defun register-profile-part (name saver)
  (let ((cell (assoc name *profile-savers* :test #'string=)))
    (if cell
        (setf (cdr cell) saver)
        (setf *profile-savers* (append *profile-savers* (list (cons name saver)))))))

(defun profile-changed (name)
  (clairn.platform:with-global-lock
    (pushnew name *profile-changed* :test #'string=)))

(defun save-profile ()
  "Write the parts of the profile that changed.  Errors (a directory that
cannot be written) are ignored: the browser goes on without saving."
  (let ((dir (profile-directory))
        (changed (clairn.platform:with-global-lock
                   (prog1 *profile-changed* (setf *profile-changed* '())))))
    (when (and dir changed)
      (handler-case (clairn.platform:ensure-directory dir) (error () nil))
      (dolist (part *profile-savers*)
        (when (member (car part) changed :test #'string=)
          (handler-case (funcall (cdr part) dir) (error () nil)))))))

;;; ---- files of records

(defun escape-field (string out)
  (loop for c across string
        do (case c
             (#\\ (write-string "\\\\" out))
             (#\Tab (write-string "\\t" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (t (write-char c out)))))

(defun unescape-field (string)
  (if (not (find #\\ string))
      string
      (with-output-to-string (out)
        (let ((i 0) (n (length string)))
          (loop while (< i n)
                do (let ((c (char string i)))
                     (if (and (char= c #\\) (< (1+ i) n))
                         (let ((next (char string (1+ i))))
                           (write-char (case next (#\t #\Tab) (#\n #\Newline) (#\r #\Return)
                                         (t next))
                                       out)
                           (incf i 2))
                         (progn (write-char c out) (incf i)))))))))

(defun write-records (path header records)
  "Write RECORDS (lists of strings) to the file PATH, after the line HEADER."
  (let ((text (with-output-to-string (out)
                (write-string header out)
                (terpri out)
                (dolist (record records)
                  (loop for (field . more) on record
                        do (escape-field field out)
                           (when more (write-char #\Tab out)))
                  (terpri out)))))
    (clairn.platform:write-file-octets path (string-to-utf8 text))))

(defun read-records (path header)
  "The records of the file PATH (written by WRITE-RECORDS with HEADER), or
NIL when there is no such file or it is not one."
  (when (clairn.platform:file-exists-p path)
    (let* ((text (handler-case (clairn.encoding:decode-utf8
                                (clairn.platform:read-file-octets path))
                   (error () "")))
           (lines (split-string text #\Newline)))
      (when (and lines (string= (first lines) header))
        (loop for line in (rest lines)
              when (plusp (length line))
                collect (mapcar #'unescape-field (split-string line #\Tab)))))))
