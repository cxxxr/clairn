;;;; Tests of what the backend of clysm's ui (stele/) does with the
;;;; desktop: message boxes (the system's, replaced here by a function that
;;;; answers), the files of the application's data, the recent documents
;;;; (recently-used.xbel) and the name of the program.  Nothing here lays
;;;; out (scripts/ui-sbcl --main, as lifecycle.lisp).

(defpackage :clairn-tests/stele/desktop
  (:use :cl :clairn/test)
  (:import-from :stele/backend #:*application-id* #:*data-directory* #:*message-box-function*
                              #:application-id)
  (:import-from :stele/recent #:file-uri #:mime-type #:update-recent-text)
  (:import-from :stele/window #:make-application #:with-application)
  (:import-from :clairn/encoding)
  (:import-from :clairn/platform)
  (:import-from :clairn/util)
  (:import-from :stele/ui))

(in-package :clairn-tests/stele/desktop)

(defun temporary-directory ()
  (format nil "/var/tmp/stele-test-~D-~D/" (clairn/platform:current-time-ms) (random 1000000)))

(defun remove-files (directory names)
  (dolist (name names)
    (handler-case (delete-file (clairn/util:concat directory name))
      (file-error () nil))))

;;; ---- message boxes

(deftest ui-message-box-is-the-systems
  (let* ((application (make-application :width 300 :height 200))
         (calls '())
         (*message-box-function*
           (lambda (title message buttons &key type default cancel)
             (push (list title message buttons type default cancel) calls)
             1)))
    (with-application (application)
      (stele/ui:set-title stele/ui:*backend* "Notes")
      (is-equal 1 (stele/ui:message-box "Save the changes?" :detail "They are lost otherwise."
                                                      :buttons '("Save" "Discard" "Cancel")
                                                      :type "warning"))
      (is-equal (list "Notes" (format nil "Save the changes?~%~%They are lost otherwise.")
                      '("Save" "Discard" "Cancel") :warning 0 2)
                (first calls))
      ;; the defaults: one button, OK; "info"; no detail
      (stele/ui:message-box "Saved.")
      (is-equal (list "Notes" "Saved." (list stele/ui:*ok-label*) :info 0 0) (first calls))
      (stele/ui:message-box "Disk full" :type "error" :buttons '("Retry" "Cancel") :cancel 1)
      (is-equal '(:error 0 1) (subseq (first calls) 3)))))

(deftest ui-message-box-without-the-systems-is-a-dialog-of-the-page
  ;; no message box of the system: the dialog of the page, which this
  ;; backend cannot wait for: CANCEL at once
  (let ((application (make-application :width 300 :height 200))
        (*message-box-function* (lambda (&rest arguments)
                                  (declare (ignore arguments))
                                  (values nil "none here")))
        (*error-output* (make-broadcast-stream)))
    (with-application (application)
      (is-equal 1 (stele/ui:message-box "Quit?" :buttons '("Quit" "Stay")))
      (is-equal 1 (length stele/ui::*dialogs*))
      (stele/ui:abort-dialog)
      (is (null stele/ui::*dialogs*)))))

;;; ---- the files of the application's data

(deftest ui-user-data-file-is-in-the-data-directory
  (let* ((directory (temporary-directory))
         (*data-directory* directory)
         (application (make-application :width 300 :height 200)))
    (with-application (application)
      (unwind-protect
           (let ((path (stele/ui:user-data-file "settings.json")))
             (is-equal (clairn/util:concat directory "settings.json") path)
             ;; the directory is made: the file can be written
             (stele/ui:write-file path "{\"file\":\"ノート.txt\"}")
             (is-equal "{\"file\":\"ノート.txt\"}" (stele/ui:read-file path))
             (let ((nested (stele/ui:user-data-file "cache/list.json")))
               (is-equal (clairn/util:concat directory "cache/list.json") nested)
               (stele/ui:write-file nested "[]")
               (is-equal "[]" (stele/ui:read-file nested))))
        (remove-files directory '("settings.json" "cache/list.json"))))))

;;; ---- the recent documents

(deftest ui-file-uris-are-escaped-as-glib-does
  (is-equal "file:///home/a/notes.txt" (file-uri "/home/a/notes.txt"))
  (is-equal "file:///home/a/my%20notes%20%231.txt" (file-uri "/home/a/my notes #1.txt"))
  (is-equal "file:///tmp/a&b'c(d)+e,f=g@h~i" (file-uri "/tmp/a&b'c(d)+e,f=g@h~i"))
  (is-equal "file:///tmp/%E3%83%8E%E3%83%BC%E3%83%88.md" (file-uri "/tmp/ノート.md"))
  (is-equal "file:///x/%5Ba%5D%7Bb%7D%3Bc%3Fd%60e%5Ef%7Cg%22h%3Ci%3Ej%25k"
            (file-uri "/x/[a]{b};c?d`e^f|g\"h<i>j%k"))
  (is-equal "text/plain" (mime-type "/a/b.TXT"))
  (is-equal "text/markdown" (mime-type "/a/b.md"))
  (is-equal "application/octet-stream" (mime-type "/a.b/c")))

(defparameter *time* "2026-12-03T10:00:00.000000Z")
(defparameter *later* "2026-12-04T11:30:00.000000Z")

(defun count-of (text string)
  (loop for start = 0 then (1+ at)
        for at = (search string text :start2 start)
        while at count t))

(deftest ui-recent-documents-start-a-file
  (let ((text (update-recent-text nil "/home/a/my notes.txt" :application "notes" :time *time*)))
    (is (search "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" text))
    (is (search "xmlns:bookmark=\"http://www.freedesktop.org/standards/desktop-bookmarks\"" text))
    (is (search "xmlns:mime=\"http://www.freedesktop.org/standards/shared-mime-info\"" text))
    (is (search "<bookmark href=\"file:///home/a/my%20notes.txt\" added=\"2026-12-03T10:00:00.000000Z\"" text))
    (is (search "<mime:mime-type type=\"text/plain\"/>" text))
    (is (search "<bookmark:application name=\"notes\" exec=\"&apos;notes %u&apos;\" modified=\"2026-12-03T10:00:00.000000Z\" count=\"1\"/>" text))
    (is (clairn/util:string-suffix-p (format nil "</xbel>~%") text))))

(defparameter *gtk-file*
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<xbel version=\"1.0\"
      xmlns:bookmark=\"http://www.freedesktop.org/standards/desktop-bookmarks\"
      xmlns:mime=\"http://www.freedesktop.org/standards/shared-mime-info\"
>
  <bookmark href=\"file:///home/a/report.pdf\" added=\"2026-01-01T09:00:00.123456Z\" modified=\"2026-01-01T09:00:00.123456Z\" visited=\"2026-01-01T09:00:00.123456Z\">
    <info>
      <metadata owner=\"http://freedesktop.org\">
        <mime:mime-type type=\"application/pdf\"/>
        <bookmark:groups>
          <bookmark:group>Office</bookmark:group>
        </bookmark:groups>
        <bookmark:applications>
          <bookmark:application name=\"Document Viewer\" exec=\"&apos;evince %u&apos;\" modified=\"2026-01-01T09:00:00.123456Z\" count=\"3\"/>
        </bookmark:applications>
      </metadata>
    </info>
  </bookmark>
  <bookmark href=\"file:///home/a/a%20&amp;%20b.txt\" added=\"2026-01-02T09:00:00Z\" modified=\"2026-01-02T09:00:00Z\" visited=\"2026-01-02T09:00:00Z\">
    <info>
      <metadata owner=\"http://freedesktop.org\">
        <mime:mime-type type=\"text/plain\"/>
        <bookmark:applications>
          <bookmark:application name=\"notes\" exec=\"&apos;notes %u&apos;\" modified=\"2026-01-02T09:00:00Z\" count=\"2\"/>
        </bookmark:applications>
      </metadata>
    </info>
  </bookmark>
</xbel>")

(deftest ui-recent-documents-keep-what-the-file-has
  ;; a new file: a bookmark at the end; the others as they were
  (let ((text (update-recent-text *gtk-file* "/home/a/new.md" :application "notes" :time *time*)))
    (is (search (subseq *gtk-file* 0 (search "</xbel>" *gtk-file*)) text))
    (is-equal 3 (count-of text "<bookmark href="))
    (is (< (search "a%20&amp;%20b.txt" text) (search "file:///home/a/new.md" text)
           (search "</xbel>" text))))
  ;; a file there (the same href: & kept in the URI, escaped in XML) visited
  ;; again by the same application: its count and times
  (let ((text (update-recent-text *gtk-file* "/home/a/a & b.txt" :application "notes"
                                                                 :time *later*)))
    (is-equal 2 (count-of text "<bookmark href="))
    (is (search "<bookmark href=\"file:///home/a/a%20&amp;%20b.txt\" added=\"2026-01-02T09:00:00Z\" modified=\"2026-12-04T11:30:00.000000Z\" visited=\"2026-12-04T11:30:00.000000Z\">" text))
    (is (search "<bookmark:application name=\"notes\" exec=\"&apos;notes %u&apos;\" modified=\"2026-12-04T11:30:00.000000Z\" count=\"3\"/>" text))
    ;; the other bookmark is untouched
    (is (search (subseq *gtk-file* (search "  <bookmark href=\"file:///home/a/report.pdf\"" *gtk-file*)
                        (search "  <bookmark href=\"file:///home/a/a%20" *gtk-file*))
                text)))
  ;; visited by another application: it is added to the applications
  (let ((text (update-recent-text *gtk-file* "/home/a/report.pdf" :application "notes"
                                                                  :time *later*)))
    (is-equal 2 (count-of text "<bookmark href="))
    (is (search "count=\"3\"/>
          <bookmark:application name=\"notes\" exec=\"&apos;notes %u&apos;\" modified=\"2026-12-04T11:30:00.000000Z\" count=\"1\"/>
        </bookmark:applications>" text))
    (is (search "<bookmark:group>Office</bookmark:group>" text))))

(deftest ui-recent-documents-leave-other-files-alone
  (is (null (update-recent-text "not xml at all" "/a.txt" :application "notes")))
  (is (null (update-recent-text "<?xml version=\"1.0\"?><xbel version=\"1.0\">" "/a.txt"
                                :application "notes")))
  ;; an XBEL file without the namespaces gets them
  (let ((text (update-recent-text (format nil "<?xml version=\"1.0\"?>~%<xbel version=\"1.0\">~%</xbel>~%")
                                  "/a.txt" :application "notes" :time *time*)))
    (is (search "xmlns:bookmark=" text))
    (is (search "xmlns:mime=" text))
    (is (search "<bookmark href=\"file:///a.txt\"" text))))

(deftest ui-recent-documents-are-written-to-the-file
  (let* ((directory (temporary-directory))
         (file (clairn/util:concat directory "share/recently-used.xbel"))
         (application (make-application :width 300 :height 200))
         (stele/recent:*recent-file* file)
         (*application-id* "notes"))
    (unwind-protect
         (with-application (application)
           (is (stele/ui:add-recent-document "/home/a/one.txt"))
           (is (stele/ui:add-recent-document "/home/a/two.txt"))
           (is (stele/ui:add-recent-document "/home/a/one.txt"))
           (let ((text (clairn/encoding:decode-utf8 (clairn/platform:read-file-octets file))))
             (is-equal 2 (count-of text "<bookmark href="))
             (is (search "count=\"2\"" text))
             (is (search "name=\"notes\"" text)))
           ;; a relative path is not a document
           (is (null (stele/ui:add-recent-document "one.txt")))
           ;; a file that is not XBEL is not touched
           (clairn/platform:write-file-octets file (clairn/encoding:encode-utf8 "junk"))
           (is (null (stele/ui:add-recent-document "/home/a/three.txt")))
           (is-equal "junk" (clairn/encoding:decode-utf8 (clairn/platform:read-file-octets file))))
      (remove-files directory '("share/recently-used.xbel")))))

;;; ---- the name of the program

(deftest ui-application-id-is-the-programs-name
  (let ((*application-id* "notes"))
    (is-equal "notes" (application-id)))
  (let ((*application-id* nil))
    ;; (on SBCL the executable is sbcl: not a name for the desktop)
    (is (not (equal "sbcl" (application-id))))
    (is (plusp (length (application-id))))))
