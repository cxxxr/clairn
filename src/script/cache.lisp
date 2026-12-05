;;;; The Cache API (CacheStorage, Cache): the storage of the entries.
;;;;
;;;; Each origin has named caches of entries, a request with its response.
;;;; The prelude matches requests (URL, method, Vary) and makes Request and
;;;; Response objects; here are the entries, shared by the windows and the
;;;; workers of the origin.  They are kept in the profile
;;;; (clairn/net:save-profile), in the file caches: a record per entry, and
;;;; a record for an empty cache.

(defpackage :clairn/script/cache
  (:use :cl :clairn/util)
  (:import-from :clairn/script/binding #:int #:js-list #:str)
  (:import-from :clairn/script/context #:window-origin)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/script/net #:octets-object)
  (:import-from :clairn/js #:js-array-to-list #:js-array-to-vector #:js-number #:js-string)
  (:import-from :clairn/net))
(in-package :clairn/script/cache)

(defstruct (cache-entry (:conc-name entry-))
  (id 0)
  (url "") (method "GET") (request-headers '())         ; ((name . value) ...)
  (status 200) (status-text "") (headers '()) (body (make-octets 0))
  (response-url "") (type "default")
  (redirected nil))                     ; (the response came through a redirect)

(defvar *caches* '()
  "((origin . ((name . entries) ...)) ...): the caches of each origin, in the
order they were made; entries in the order they were put.")

(defvar *cache-entry-count* 0)

(defvar *caches-loaded-from* nil
  "The profile directory whose caches are in *CACHES*.")

(defparameter *caches-header* "clairn-caches 1")

;;; ---- the profile

(defun octets-field (octets)
  "OCTETS as a string of the characters of the same codes (for a record)."
  (let ((s (make-string (length octets))))
    (dotimes (i (length octets) s)
      (setf (char s i) (code-char (aref octets i))))))

(defun field-octets (string)
  (let ((octets (make-octets (length string))))
    (dotimes (i (length string) octets)
      (setf (aref octets i) (logand (char-code (char string i)) 255)))))

(defun headers-field (headers)
  (with-output-to-string (out)
    (loop for (name . value) in headers
          for first = t then nil
          do (unless first (write-char (code-char 1) out))
             (write-string name out)
             (write-char (code-char 2) out)
             (write-string value out))))

(defun field-headers (string)
  (and (plusp (length string))
       (mapcar (lambda (pair)
                 (let ((p (position (code-char 2) pair)))
                   (if p (cons (subseq pair 0 p) (subseq pair (1+ p))) (cons pair ""))))
               (split-string string (code-char 1)))))

(defun origin-caches (origin &optional create)
  (let ((cell (assoc origin *caches* :test #'equal)))
    (when (and (null cell) create)
      (setf cell (cons origin '()))
      (setf *caches* (append *caches* (list cell))))
    cell))

(defun ensure-caches-loaded ()
  "Add the caches of the profile to *CACHES* the first time they are used."
  (let ((dir (clairn/net:profile-directory)))
    (when (and dir (not (equal dir *caches-loaded-from*)))
      (setf *caches-loaded-from* dir)
      (dolist (record (handler-case (clairn/net:read-records (concat dir "caches")
                                                             *caches-header*)
                        (error () nil)))
        ;; origin name [url method request-headers status status-text
        ;; headers body response-url type [redirected]]
        (destructuring-bind (origin name &rest entry) record
          (let* ((cell (origin-caches origin t))
                 (cache (or (assoc name (cdr cell) :test #'string=)
                            (let ((new (list name)))
                              (setf (cdr cell) (append (cdr cell) (list new)))
                              new))))
            (when (<= 9 (length entry) 10)
              (destructuring-bind (url method request-headers status status-text headers body
                                   response-url type &optional redirected)
                  entry
                (setf (cdr cache)
                      (append (cdr cache)
                              (list (make-cache-entry
                                     :id (incf *cache-entry-count*)
                                     :url url :method method
                                     :request-headers (field-headers request-headers)
                                     :status (or (parse-integer status :junk-allowed t) 200)
                                     :status-text status-text
                                     :headers (field-headers headers)
                                     :body (field-octets body)
                                     :response-url response-url :type type
                                     :redirected (equal redirected "1")))))))))))))

(defun save-caches (dir)
  (clairn/net:write-records
   (concat dir "caches") *caches-header*
   (loop for (origin . caches) in *caches*
         unless (string= origin "null")
           append (loop for (name . entries) in caches
                        if entries
                          append (loop for e in entries
                                       collect (list origin name (entry-url e) (entry-method e)
                                                     (headers-field (entry-request-headers e))
                                                     (princ-to-string (entry-status e))
                                                     (entry-status-text e)
                                                     (headers-field (entry-headers e))
                                                     (octets-field (entry-body e))
                                                     (entry-response-url e) (entry-type e)
                                                     (if (entry-redirected e) "1" "")))
                        else collect (list origin name)))))

(clairn/net:register-profile-part "caches" 'save-caches)

(defun caches-changed ()
  (clairn/net:profile-changed "caches"))

;;; ---- natives
;;;
;;; A Cache object names its cache by an id: a cache deleted from the
;;; CacheStorage still works for the objects that have it.

(defvar *cache-ids* (make-hash-table) "id -> (name . entries)")

(defvar *cache-id-count* 0)

(defun cache-id (cache)
  (or (block found
        (maphash (lambda (id c) (when (eq c cache) (return-from found id))) *cache-ids*)
        nil)
      (let ((id (incf *cache-id-count*)))
        (setf (gethash id *cache-ids*) cache)
        id)))

(defun id-cache (id)
  (gethash id *cache-ids*))

(defun window-caches (&optional create)
  "The caches of the origin of the current window: (origin . caches), NIL
when there are none and CREATE is NIL."
  (ensure-caches-loaded)
  (origin-caches (window-origin) create))

(defun find-cache (name)
  (assoc name (cdr (window-caches)) :test #'string=))

(defun js-headers (headers)
  (js-list (mapcar (lambda (h) (js-list (list (js-string (car h)) (js-string (cdr h)))))
                   headers)))

(defun list-headers (array)
  (mapcar (lambda (pair)
            (let ((p (js-array-to-vector pair)))
              (cons (str (svref p 0)) (str (svref p 1)))))
          (js-array-to-list array)))

(defnative "cacheNames" ()
  ;; -> the names of the caches of the origin; null for an opaque origin,
  ;; which has no caches
  (if (string= (window-origin) "null")
      :null
      (js-list (mapcar (lambda (c) (js-string (car c))) (cdr (window-caches))))))

(defnative "cacheOpen" ((name :str))
  ;; -> the id of the cache NAME of the origin, made when there is none
  (let ((cache (find-cache name)))
    (unless cache
      (let ((cell (window-caches t)))
        (setf cache (list name))
        (setf (cdr cell) (append (cdr cell) (list cache)))
        (caches-changed)))
    (js-number (cache-id cache))))

(defnative "cacheDelete" ((name :str))
  (let ((cache (find-cache name)))
    (when cache
      (let ((cell (window-caches)))
        (setf (cdr cell) (remove cache (cdr cell))))
      (caches-changed)
      t)))

(defnative "cacheEntries" ((id :int))
  ;; -> [[id, url, method, requestHeaders, status, statusText, headers,
  ;; responseURL, type, redirected] ...], without the bodies
  (js-list (mapcar (lambda (e)
                     (js-list (list (js-number (entry-id e)) (js-string (entry-url e))
                                    (js-string (entry-method e))
                                    (js-headers (entry-request-headers e))
                                    (js-number (entry-status e))
                                    (js-string (entry-status-text e))
                                    (js-headers (entry-headers e))
                                    (js-string (entry-response-url e))
                                    (js-string (entry-type e))
                                    (if (entry-redirected e) (js-number 1) :null))))
                   (cdr (id-cache id)))))

(defnative "cacheBody" ((id :int) (entry-id :int))
  (let ((entry (find entry-id (cdr (id-cache id)) :key #'entry-id)))
    (if entry (octets-object (copy-seq (entry-body entry))) :null)))

(defnative "cacheWrite" ((id :int) remove add)
  ;; remove the entries whose ids are in REMOVE, then append ADD: [[url,
  ;; method, requestHeaders, status, statusText, headers, bytes,
  ;; responseURL, type, redirected] ...]
  (let ((cache (id-cache id)))
    (when cache
      (let ((ids (mapcar #'int (js-array-to-list remove))))
        (setf (cdr cache)
              (append (remove-if (lambda (e) (member (entry-id e) ids)) (cdr cache))
                      (mapcar (lambda (array)
                                (let ((v (js-array-to-vector array)))
                                  (make-cache-entry
                                   :id (incf *cache-entry-count*)
                                   :url (str (svref v 0)) :method (str (svref v 1))
                                   :request-headers (list-headers (svref v 2))
                                   :status (int (svref v 3)) :status-text (str (svref v 4))
                                   :headers (list-headers (svref v 5))
                                   :body (copy-seq (or (clairn/js:buffer-source-bytes (svref v 6))
                                                       (make-octets 0)))
                                   :response-url (str (svref v 7)) :type (str (svref v 8))
                                   :redirected (and (> (length v) 9)
                                                    (/= 0 (int (svref v 9)))))))
                              (js-array-to-list add)))))
      (caches-changed)
      t)))
