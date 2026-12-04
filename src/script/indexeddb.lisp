;;;; IndexedDB: where the databases are kept, and the natives that
;;;; src/script/indexeddb.js (the IDB* interfaces) builds on.
;;;;
;;;; The data: a database (origin, name, version) has object stores; a store
;;;; has its records sorted by key and its indexes; an index has its entries
;;;; sorted by (index key, primary key).  Keys and values come from the
;;;; JavaScript side as strings: a key is encoded so that STRING< orders keys
;;;; as IndexedDB compares them (indexeddb.js, encodeKey), and the encodings
;;;; are prefix-free, so the entry of an index is keyed by the concatenation
;;;; of its index key and primary key.  "" is below every key and "~" above.
;;;; A value is the serialization of the value (opaque here).
;;;;
;;;; A transaction keeps the steps that undo what it did; aborting it runs
;;;; them.  The databases are kept in the profile (clairn.net:save-profile,
;;;; the part "indexeddb"): where the profile is, is for the application to
;;;; say (clairn.net:*profile-directory*).

(defpackage :clairn/script/indexeddb
  (:use :cl :clairn.util)
  (:import-from :clairn/script/host #:wdata)
  (:import-from :clairn/script/binding #:*reported-exceptions* #:call-reporting #:iface #:jbool
                #:jnum #:js-list #:jstr #:nullish #:str #:target #:target-plist)
  (:import-from :clairn/script/events #:dispatch-event #:event #:event-target-data #:make-js-event)
  (:import-from :clairn/script/element #:queue-task)
  (:import-from :clairn/script/context #:window-origin)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/script/indexeddb-source #:*idb-source*)
  (:import-from :clairn/script/style #:given)
  (:import-from :clairn/js #:call-function #:evaluate #:js-array-p #:js-array-to-list #:js-object-p
                #:js-string #:property)
  (:import-from :clairn/net))
(in-package :clairn/script/indexeddb)

;;; ---- the data

(defstruct (idb-db (:constructor make-idb-db (origin name)))
  origin name (version 0) (stores '()))

(defstruct (idb-store (:constructor make-idb-store (name key-path auto-increment)))
  name key-path auto-increment (current 1)
  (records (make-array 0 :adjustable t :fill-pointer 0))   ; idb-entry, by key
  (indexes '()))

(defstruct (idb-index (:constructor make-idb-index (name key-path unique multi-entry)))
  name key-path unique multi-entry
  (entries (make-array 0 :adjustable t :fill-pointer 0)))  ; idb-entry, by index key ++ key

;;; In a store: KEY, and A the value, B an alist index -> its index keys.
;;; In an index: KEY the index key ++ the primary key, A the index key, B the primary key.
(defstruct (idb-entry (:constructor make-idb-entry (key a &optional b)))
  key a b)

(defvar *idb-databases* (make-hash-table :test 'equal)
  "(origin . name) -> IDB-DB; lives as long as the browser runs.")

(defvar *idb-loaded-from* nil "The profile directory whose databases are in *IDB-DATABASES*.")

(defun idb-table ()
  (idb-ensure-loaded)
  *idb-databases*)

(defun idb-find-db (origin name)
  (gethash (cons origin name) (idb-table)))

(defun idb-find-store (db name)
  (and db (find name (idb-db-stores db) :key #'idb-store-name :test #'string=)))

(defun idb-find-index (store name)
  (and store (find name (idb-store-indexes store) :key #'idb-index-name :test #'string=)))

;;; ---- sorted vectors

(defun idb-lower-bound (vector key)
  "The first position whose entry's key is not below KEY."
  (let ((lo 0) (hi (fill-pointer vector)))
    (loop while (< lo hi)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (string< (idb-entry-key (aref vector mid)) key)
                   (setf lo (1+ mid))
                   (setf hi mid))))
    lo))

(defun idb-upper-bound (vector key)
  "The first position whose entry's key is above KEY."
  (let ((lo 0) (hi (fill-pointer vector)))
    (loop while (< lo hi)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (string< key (idb-entry-key (aref vector mid)))
                   (setf hi mid)
                   (setf lo (1+ mid)))))
    lo))

(defun idb-position (vector key)
  "The position of the entry with KEY, or NIL."
  (let ((i (idb-lower-bound vector key)))
    (and (< i (fill-pointer vector))
         (string= (idb-entry-key (aref vector i)) key)
         i)))

(defun idb-insert (vector entry)
  (let ((i (idb-lower-bound vector (idb-entry-key entry)))
        (n (fill-pointer vector)))
    (vector-push-extend entry vector)
    (when (< i n)
      (replace vector vector :start1 (1+ i) :start2 i :end2 n)
      (setf (aref vector i) entry))
    entry))

(defun idb-remove-at (vector i)
  (let ((n (fill-pointer vector)))
    (replace vector vector :start1 i :start2 (1+ i) :end2 n)
    (setf (aref vector (1- n)) nil)
    (setf (fill-pointer vector) (1- n))))

(defun idb-bounds (vector lower lower-open upper upper-open)
  "The positions [start, end) of the entries between LOWER and UPPER."
  (let ((start (if lower-open (idb-upper-bound vector lower) (idb-lower-bound vector lower)))
        (end (if upper-open (idb-lower-bound vector upper) (idb-upper-bound vector upper))))
    (values start (max start end))))

;;; ---- transactions

(defvar *idb-undo* (make-hash-table) "Transaction id -> its undo steps, the last first.")
(defvar *idb-next-transaction* 0)

(defun idb-begin ()
  (let ((id (incf *idb-next-transaction*)))
    (setf (gethash id *idb-undo*) '())
    id))

(defun idb-undo (transaction function)
  (multiple-value-bind (steps present) (gethash transaction *idb-undo*)
    (when present
      (setf (gethash transaction *idb-undo*) (cons function steps)))))

(defun idb-end (transaction abort)
  "Commit (ABORT false) or abort the TRANSACTION."
  (multiple-value-bind (steps present) (gethash transaction *idb-undo*)
    (remhash transaction *idb-undo*)
    (when present
      (if abort
          (mapc #'funcall steps)
          (when steps (idb-changed))))))

(defun idb-changed ()
  (clairn.net:profile-changed "indexeddb"))

;;; ---- databases

(defun idb-create-db (transaction origin name)
  "The database ORIGIN NAME, made (with version 0) when there is none."
  (let ((key (cons origin name)))
    (or (gethash key (idb-table))
        (let ((db (make-idb-db origin name)))
          (setf (gethash key *idb-databases*) db)
          (idb-undo transaction (lambda ()
                                  (when (eq (gethash key *idb-databases*) db)
                                    (remhash key *idb-databases*))))
          db))))

(defun idb-delete-db (origin name)
  (when (remhash (cons origin name) (idb-table))
    (idb-changed)))

(defun idb-set-version (transaction db version)
  (let ((old (idb-db-version db)))
    (setf (idb-db-version db) version)
    (idb-undo transaction (lambda () (setf (idb-db-version db) old)))))

(defun idb-database-list (origin)
  "(name . version) of the databases of ORIGIN."
  (let ((list '()))
    (maphash (lambda (key db)
               (when (and (string= (car key) origin) (plusp (idb-db-version db)))
                 (push (cons (cdr key) (idb-db-version db)) list)))
             (idb-table))
    (sort list #'string< :key #'car)))

;;; ---- stores and indexes

(defun idb-restore-list (transaction object reader writer)
  "Undo puts back the list that READER gives of OBJECT now."
  (let ((old (copy-list (funcall reader object))))
    (idb-undo transaction (lambda () (funcall writer old object)))))

(defun idb-create-store (transaction db name key-path auto-increment)
  (idb-restore-list transaction db #'idb-db-stores #'(setf idb-db-stores))
  (let ((store (make-idb-store name key-path auto-increment)))
    (setf (idb-db-stores db) (append (idb-db-stores db) (list store)))
    store))

(defun idb-delete-store (transaction db store)
  (idb-restore-list transaction db #'idb-db-stores #'(setf idb-db-stores))
  (setf (idb-db-stores db) (remove store (idb-db-stores db))))

(defun idb-rename (transaction object reader writer name)
  (let ((old (funcall reader object)))
    (funcall writer name object)
    (idb-undo transaction (lambda () (funcall writer old object)))))

(defun idb-index-keys-of (entry index)
  (cdr (assoc index (idb-entry-b entry))))

(defun idb-unique-conflict-p (index ikeys key)
  "True when the unique INDEX has one of IKEYS for a record other than KEY."
  (and (idb-index-unique index)
       (let ((entries (idb-index-entries index)))
         (dolist (ikey ikeys nil)
           (let ((i (idb-lower-bound entries ikey)))
             (when (and (< i (fill-pointer entries))
                        (string= (idb-entry-a (aref entries i)) ikey)
                        (string/= (idb-entry-b (aref entries i)) key))
               (return t)))))))

(defun idb-add-index-entries (index key ikeys)
  (dolist (ikey ikeys)
    (idb-insert (idb-index-entries index) (make-idb-entry (concat ikey key) ikey key))))

(defun idb-remove-index-entries (index key ikeys)
  (dolist (ikey ikeys)
    (let ((i (idb-position (idb-index-entries index) (concat ikey key))))
      (when i (idb-remove-at (idb-index-entries index) i)))))

(defun idb-create-index (transaction store name key-path unique multi-entry)
  (idb-restore-list transaction store #'idb-store-indexes #'(setf idb-store-indexes))
  (let ((index (make-idb-index name key-path unique multi-entry)))
    (setf (idb-store-indexes store) (append (idb-store-indexes store) (list index)))
    index))

(defun idb-delete-index (transaction store index)
  (idb-restore-list transaction store #'idb-store-indexes #'(setf idb-store-indexes))
  (setf (idb-store-indexes store) (remove index (idb-store-indexes store))))

(defun idb-index-add (transaction store index key ikeys)
  "Add the entries IKEYS of the record KEY to INDEX (made in this upgrade).
False when that breaks the uniqueness of INDEX."
  (let ((record (let ((i (idb-position (idb-store-records store) key)))
                  (and i (aref (idb-store-records store) i)))))
    (cond ((idb-unique-conflict-p index ikeys key) nil)
          (t (when record
               (push (cons index ikeys) (idb-entry-b record)))
             (idb-add-index-entries index key ikeys)
             (idb-undo transaction
                       (lambda ()
                         (idb-remove-index-entries index key ikeys)
                         (when record
                           (setf (idb-entry-b record)
                                 (remove index (idb-entry-b record) :key #'car)))))
             t))))

;;; ---- records

(defun idb-insert-record (store entry)
  (idb-insert (idb-store-records store) entry)
  (loop for (index . ikeys) in (idb-entry-b entry)
        do (idb-add-index-entries index (idb-entry-key entry) ikeys)))

(defun idb-remove-record (store i)
  (let ((entry (aref (idb-store-records store) i)))
    (idb-remove-at (idb-store-records store) i)
    (loop for (index . ikeys) in (idb-entry-b entry)
          do (idb-remove-index-entries index (idb-entry-key entry) ikeys))
    entry))

(defun idb-put (transaction store key value no-overwrite index-keys)
  "Store VALUE under KEY.  INDEX-KEYS: an alist index name -> index keys.
NIL, or the name of the error (\"ConstraintError\")."
  (let* ((records (idb-store-records store))
         (i (idb-position records key))
         (alist (loop for (name . ikeys) in index-keys
                      for index = (idb-find-index store name)
                      when index collect (cons index (remove-duplicates ikeys :test #'string=)))))
    (cond ((and i no-overwrite) "ConstraintError")
          ((some (lambda (cell) (idb-unique-conflict-p (car cell) (cdr cell) key)) alist)
           "ConstraintError")
          (t
           (let ((old (and i (idb-remove-record store i)))
                 (new (make-idb-entry key value alist)))
             (idb-insert-record store new)
             (idb-undo transaction
                       (lambda ()
                         (let ((j (idb-position (idb-store-records store) key)))
                           (when j (idb-remove-record store j)))
                         (when old (idb-insert-record store old)))))
           nil))))

(defun idb-delete-range (transaction store lower lower-open upper upper-open)
  (let ((records (idb-store-records store)))
    (multiple-value-bind (start end) (idb-bounds records lower lower-open upper upper-open)
      (let ((removed (loop repeat (- end start) collect (idb-remove-record store start))))
        (when removed
          (idb-undo transaction (lambda ()
                                  (dolist (entry removed) (idb-insert-record store entry)))))
        (length removed)))))

(defun idb-set-current (transaction store number)
  (let ((old (idb-store-current store)))
    (setf (idb-store-current store) number)
    (idb-undo transaction (lambda () (setf (idb-store-current store) old)))))

(defun idb-entries (store index lower lower-open upper upper-open reverse count)
  "The entries of STORE (or of its INDEX) between LOWER and UPPER, from the
end when REVERSE, at most COUNT (all when 0)."
  (let ((vector (if index (idb-index-entries index) (idb-store-records store))))
    (multiple-value-bind (start end) (idb-bounds vector lower lower-open upper upper-open)
      (let ((n (if (plusp count) (min count (- end start)) (- end start))))
        (if reverse
            (loop for i from (1- end) downto (- end n) collect (aref vector i))
            (loop for i from start below (+ start n) collect (aref vector i)))))))

(defun idb-record-value (store key)
  (let ((i (idb-position (idb-store-records store) key)))
    (and i (idb-entry-a (aref (idb-store-records store) i)))))

;;; ---- the profile

(defparameter *idb-header* "clairn-indexeddb 1")

(defun idb-number-string (n)
  (if (and (realp n) (= n (ftruncate n)))
      (format nil "~D" (truncate n))
      (let ((*read-default-float-format* 'double-float)) (princ-to-string n))))

(defun idb-bool (x) (if x "1" "0"))

(defun idb-save (dir)
  (let ((records '())
        (dbs '()))
    (maphash (lambda (key db) (declare (ignore key))
               (unless (string= (idb-db-origin db) "null") (push db dbs)))
             *idb-databases*)
    (setf dbs (sort dbs (lambda (a b)
                          (or (string< (idb-db-origin a) (idb-db-origin b))
                              (and (string= (idb-db-origin a) (idb-db-origin b))
                                   (string< (idb-db-name a) (idb-db-name b)))))))
    (dolist (db dbs)
      (let ((o (idb-db-origin db)) (n (idb-db-name db)))
        (push (list "db" o n (idb-number-string (idb-db-version db))) records)
        (dolist (store (idb-db-stores db))
          (let ((s (idb-store-name store)))
            (push (list "store" o n s (idb-store-key-path store)
                        (idb-bool (idb-store-auto-increment store))
                        (idb-number-string (idb-store-current store)))
                  records)
            (dolist (index (idb-store-indexes store))
              (push (list "index" o n s (idb-index-name index) (idb-index-key-path index)
                          (idb-bool (idb-index-unique index))
                          (idb-bool (idb-index-multi-entry index)))
                    records))
            (loop for entry across (idb-store-records store)
                  do (push (list* "record" o n s (idb-entry-key entry) (idb-entry-a entry)
                                  ;; then index name and its keys separated by spaces
                                  ;; (keys have no spaces but at their ends: see encodeKey)
                                  (loop for (index . ikeys) in (idb-entry-b entry)
                                        collect (idb-index-name index)
                                        collect (princ-to-string (length ikeys))
                                        append ikeys))
                           records))))))
    (clairn.net:write-records (concat dir "indexeddb") *idb-header* (nreverse records))))

(clairn.net:register-profile-part "indexeddb" 'idb-save)

(defun idb-number (string)
  (let ((n (handler-case (parse-integer string) (error () nil))))
    (or n (let ((*read-default-float-format* 'double-float) (*read-eval* nil))
            (let ((v (handler-case (read-from-string string) (error () nil))))
              (if (realp v) v 0))))))

(defun idb-load-record (record loaded)
  (let ((db (gethash (cons (second record) (third record)) loaded)))
    (flet ((store () (idb-find-store db (fourth record))))
      (cond
        ((string= (first record) "db")
         (let ((db (make-idb-db (second record) (third record))))
           (setf (idb-db-version db) (idb-number (fourth record)))
           (setf (gethash (cons (second record) (third record)) loaded) db
                 (gethash (cons (second record) (third record)) *idb-databases*) db)))
        ((null db))
        ((string= (first record) "store")
         (destructuring-bind (name key-path auto current) (nthcdr 3 record)
           (let ((store (make-idb-store name key-path (string= auto "1"))))
             (setf (idb-store-current store) (idb-number current))
             (setf (idb-db-stores db) (append (idb-db-stores db) (list store))))))
        ((string= (first record) "index")
         (destructuring-bind (name key-path unique multi) (nthcdr 4 record)
           (let ((store (store)))
             (when store
               (setf (idb-store-indexes store)
                     (append (idb-store-indexes store)
                             (list (make-idb-index name key-path (string= unique "1")
                                                   (string= multi "1")))))))))
        ((string= (first record) "record")
         (let ((store (store)))
           (when store
             (destructuring-bind (key value &rest more) (nthcdr 4 record)
               (let ((alist '()))
                 (loop while more
                       do (let* ((index (idb-find-index store (pop more)))
                                 (n (or (handler-case (parse-integer (pop more)) (error () nil)) 0))
                                 (ikeys (loop repeat n while more collect (pop more))))
                            (when index (push (cons index ikeys) alist))))
                 (let ((entry (make-idb-entry key value (nreverse alist))))
                   ;; (the records come in order of their keys)
                   (vector-push-extend entry (idb-store-records store))
                   (loop for (index . ikeys) in (idb-entry-b entry)
                         do (idb-add-index-entries index key ikeys))))))))))))

(defun idb-ensure-loaded ()
  (let ((dir (clairn.net:profile-directory)))
    (when (and dir (not (equal dir *idb-loaded-from*)))
      (setf *idb-loaded-from* dir)
      (let ((loaded (make-hash-table :test 'equal)))
       (dolist (record (handler-case (clairn.net:read-records (concat dir "indexeddb") *idb-header*)
                        (error () nil)))
        (when (and (>= (length record) 3)
                   ;; (the databases used since the browser started stay as they are)
                   (not (and (string= (first record) "db")
                             (gethash (cons (second record) (third record)) *idb-databases*))))
          (handler-case (idb-load-record record loaded) (error () nil))))))))

;;; ---- natives for indexeddb.js

(defvar *idb-shared* (make-hash-table :test 'equal)
  "(origin . name) -> the JavaScript object that the connections to that
database share in every realm (indexeddb.js: the connections, the queue of
open requests, the transactions).")

(defun idb-db-of (origin name) (idb-find-db (str origin) (str name)))
(defun idb-store-of (origin name store) (idb-find-store (idb-db-of origin name) (str store)))
(defun idb-tx (v) (if (numberp v) (truncate v) nil))

(defnative "idbOrigin" () (js-string (window-origin)))

(defnative "idbDatabases" ((origin :str))
  (js-list (loop for (name . version) in (idb-database-list origin)
                 collect (js-list (list (js-string name) (jnum version))))))

(defnative "idbVersion" (origin name)
  (let ((db (idb-db-of origin name)))
    (if db (jnum (idb-db-version db)) :null)))

(defnative "idbBegin" () (jnum (idb-begin)))
(defnative "idbEnd" (transaction (abort :bool)) (idb-end (idb-tx transaction) abort) :undefined)

(defnative "idbCreateDb" (transaction (origin :str) (name :str))
  (idb-create-db (idb-tx transaction) origin name)
  :undefined)

(defnative "idbDeleteDb" ((origin :str) (name :str)) (idb-delete-db origin name) :undefined)

(defnative "idbSetVersion" (transaction origin name (version :num))
  (let ((db (idb-db-of origin name)))
    (when db (idb-set-version (idb-tx transaction) db version)))
  :undefined)

(defnative "idbMeta" (origin name)
  ;; [version, [[name, key path, auto increment, [[name, key path, unique, multiEntry]...]]...]]
  (let ((db (idb-db-of origin name)))
    (if (null db)
        :null
        (js-list
         (list (jnum (idb-db-version db))
               (js-list
                (loop for s in (idb-db-stores db)
                      collect (js-list
                               (list (js-string (idb-store-name s)) (js-string (idb-store-key-path s))
                                     (jbool (idb-store-auto-increment s))
                                     (js-list
                                      (loop for i in (idb-store-indexes s)
                                            collect (js-list
                                                     (list (js-string (idb-index-name i))
                                                           (js-string (idb-index-key-path i))
                                                           (jbool (idb-index-unique i))
                                                           (jbool (idb-index-multi-entry i)))))))))))))))

(defnative "idbCreateStore" (transaction origin name (store :str) (key-path :str) (auto :bool))
  (idb-create-store (idb-tx transaction) (idb-db-of origin name) store key-path auto)
  :undefined)

(defnative "idbDeleteStore" (transaction origin name store)
  (let ((s (idb-store-of origin name store)))
    (when s (idb-delete-store (idb-tx transaction) (idb-db-of origin name) s)))
  :undefined)

(defnative "idbRenameStore" (transaction origin name store (new :str))
  (let ((s (idb-store-of origin name store)))
    (when s (idb-rename (idb-tx transaction) s #'idb-store-name #'(setf idb-store-name) new)))
  :undefined)

(defnative "idbCreateIndex" (transaction origin name store (index :str) (key-path :str)
                                         (unique :bool) (multi :bool))
  (let ((s (idb-store-of origin name store)))
    (when s (idb-create-index (idb-tx transaction) s index key-path unique multi)))
  :undefined)

(defnative "idbDeleteIndex" (transaction origin name store (index :str))
  (let* ((s (idb-store-of origin name store))
         (i (idb-find-index s index)))
    (when i (idb-delete-index (idb-tx transaction) s i)))
  :undefined)

(defnative "idbRenameIndex" (transaction origin name store (index :str) (new :str))
  (let ((i (idb-find-index (idb-store-of origin name store) index)))
    (when i (idb-rename (idb-tx transaction) i #'idb-index-name #'(setf idb-index-name) new)))
  :undefined)

(defnative "idbIndexAdd" (transaction origin name store (index :str) (key :str) ikeys)
  (let* ((s (idb-store-of origin name store))
         (i (idb-find-index s index)))
    (jbool (or (null i)
               (idb-index-add (idb-tx transaction) s i key
                              (remove-duplicates (mapcar #'str (js-array-to-list ikeys))
                                                 :test #'string=))))))

(defnative "idbPut" (transaction origin name store (key :str) (value :str) (no-overwrite :bool)
                                 index-keys)
  ;; INDEX-KEYS: [[index name, [index keys...]]...]
  (let ((s (idb-store-of origin name store)))
    (if (null s)
        :null
        (jstr (idb-put (idb-tx transaction) s key value no-overwrite
                       (loop for cell in (js-array-to-list index-keys)
                             for parts = (js-array-to-list cell)
                             collect (cons (str (first parts))
                                           (mapcar #'str (js-array-to-list (second parts))))))))))

(defnative "idbDeleteRange" (transaction origin name store (lower :str) (lower-open :bool)
                                         (upper :str) (upper-open :bool))
  (let ((s (idb-store-of origin name store)))
    (jnum (if s (idb-delete-range (idb-tx transaction) s lower lower-open upper upper-open) 0))))

(defnative "idbCurrent" (origin name store)
  (let ((s (idb-store-of origin name store)))
    (jnum (if s (idb-store-current s) 1))))

(defnative "idbSetCurrent" (transaction origin name store (number :num))
  (let ((s (idb-store-of origin name store)))
    (when s (idb-set-current (idb-tx transaction) s number)))
  :undefined)

(defnative "idbEntries" (origin name store index (lower :str) (lower-open :bool) (upper :str)
                                (upper-open :bool) (reverse :bool) (count :num) (values :bool))
  ;; a flat array: key, value (VALUES) for a store; index key, primary key,
  ;; value (VALUES) for an index
  (let* ((s (idb-store-of origin name store))
         (i (and s (not (nullish index)) (idb-find-index s (str index))))
         (out '()))
    (when (and s (or i (nullish index)))
      (dolist (entry (idb-entries s i lower lower-open upper upper-open reverse
                                  (if (and (< 0 count) (< count 1d9)) (truncate count) 0)))
        (cond (i (push (js-string (idb-entry-a entry)) out)
                 (push (js-string (idb-entry-b entry)) out)
                 (when values
                   (push (js-string (or (idb-record-value s (idb-entry-b entry)) "")) out)))
              (t (push (js-string (idb-entry-key entry)) out)
                 (when values (push (js-string (idb-entry-a entry)) out))))))
    (js-list (nreverse out))))

(defnative "idbCount" (origin name store index (lower :str) (lower-open :bool) (upper :str)
                              (upper-open :bool))
  (let* ((s (idb-store-of origin name store))
         (i (and s (not (nullish index)) (idb-find-index s (str index)))))
    (jnum (if (or (null s) (and (not (nullish index)) (null i)))
              0
              (multiple-value-bind (start end)
                  (idb-bounds (if i (idb-index-entries i) (idb-store-records s))
                              lower lower-open upper upper-open)
                (- end start))))))

(defnative "idbShared" ((origin :str) (name :str) (make :fn))
  (let ((key (cons origin name)))
    ;; (without MAKE, null when there is none)
    (or (gethash key *idb-shared*)
        (and make (setf (gethash key *idb-shared*) (call-function make :undefined)))
        :null)))

(defnative "idbForgetShared" ((origin :str) (name :str))
  ;; no connection nor request uses the shared state of the database
  (remhash (cons origin name) *idb-shared*)
  :undefined)

(defnative "idbOnDestroy" ((function :fn))
  ;; FUNCTION runs when the window is left (destroy-window)
  (when function (push function (wdata :destroy-hooks)))
  :undefined)

(defnative "idbSetParent" (child parent)
  ;; the next target after CHILD on the path of its events (event-parent)
  (setf (getf (target-plist (event-target-data child)) :event-parent)
        (if (nullish parent) nil (event-target-data parent)))
  :undefined)

(defnative "idbQueueEvent" (target (type :str) (iface :str) (bubbles :bool) (cancelable :bool)
                                   fields (before :fn) (after :fn))
  ;; a task that calls BEFORE, fires the event at TARGET (its listeners
  ;; then run with the microtasks after each, as from any task), and calls
  ;; AFTER with whether a listener threw and whether the event was canceled
  (let ((data (event-target-data target))
        (fields (if (js-object-p fields)
                    (loop for name in '("oldVersion" "newVersion")
                          for v = (property fields name)
                          unless (eq v :undefined) append (list name v))
                    '())))
    ;; BEFORE gives false for no event, or "error" for an error event
    ;; instead (which bubbles and can be canceled)
    (queue-task
     (lambda ()
       (let ((given (if before (call-reporting before :undefined) :undefined)))
         (cond ((null given)
                (when after (call-reporting after :undefined nil nil)))
               (t
                (unless (eq given :undefined)
                  (setf type "error" iface "Event" bubbles t cancelable t))
                (let* ((reported *reported-exceptions*)
                       (event (make-js-event iface type :bubbles bubbles :cancelable cancelable
                                                        :fields fields))
                       (ok (dispatch-event data event))
                       (threw (/= reported *reported-exceptions*)))
                  (when after
                    (call-reporting after :undefined (jbool threw) (jbool (not ok))))))))))
    :undefined))

(defnative "idbModule" ()
  (evaluate *idb-source* :name "clairn:indexeddb"))

(defnative "idbAfterCheckpoint" ((function :fn))
  ;; FUNCTION runs at the end of the next microtask checkpoint
  (when function (push function (wdata :checkpoint-cleanups)))
  :undefined)

(defnative "idbIsArray" (value)
  ;; whether VALUE is an Array exotic object (a proxy of an array is not)
  (jbool (js-array-p value)))

(defvar *idb-owners* nil
  "A WeakMap that the realms share: an IDB object to the methods of its realm
(indexeddb.js).")

(defnative "idbOwners" ((make :fn))
  (or *idb-owners* (setf *idb-owners* (call-function make :undefined))))
