;;;; The SBCL host: BSD sockets, OpenSSL (cl+ssl).

(defpackage :clairn/platform/sbcl
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:*posted* #:*wake-window* #:background-result
                                        #:collect-garbage-when-idle #:command-line-arguments
                                        #:compile-native #:compile-native-later #:current-time-ms #:ensure-directory #:exchange #:exit
                                        #:file-exists-p #:getenv #:move-file #:network-error #:pmap
                                        #:post #:program-file #:random-octets #:read-file-octets
                                        #:remove-file #:run-async #:run-in-background #:run-main
                                        #:run-shell-command #:take-posted #:wait-for-posted
                                        #:wait-window-event #:with-global-lock #:write-file-octets)
  (:import-from :cffi)
  (:import-from :cl+ssl)
  (:import-from :sb-bsd-sockets)
  (:import-from :clairn/stages))

(in-package :clairn/platform/sbcl)

(defun read-all-octets (stream)
  "Read STREAM until end of file; one octet vector."
  (let ((chunks '()) (total 0))
    (loop
      (let* ((buffer (make-octets 16384))
             (n (read-sequence buffer stream)))
        (when (plusp n)
          (push (if (= n (length buffer)) buffer (subseq buffer 0 n)) chunks)
          (incf total n))
        (when (< n (length buffer)) (return))))
    (let ((result (make-octets total)) (pos 0))
      (dolist (chunk (nreverse chunks) result)
        (replace result chunk :start1 pos)
        (incf pos (length chunk))))))

(defun read-available-octets (stream buffer)
  "Wait for an octet of STREAM, then read those that came with it, at most
the length of BUFFER; how many (0: the end of the stream)."
  (let ((first (read-byte stream nil :eof)))
    (if (eq first :eof)
        0
        (let ((n 1))
          (setf (aref buffer 0) first)
          (loop while (and (< n (length buffer)) (listen stream))
                do (let ((b (read-byte stream nil :eof)))
                     (when (eq b :eof) (return))
                     (setf (aref buffer n) b)
                     (incf n)))
          n))))

(defun receive-octets (stream receive)
  "Give RECEIVE each part of STREAM as it arrives, until the end of the
stream or until RECEIVE returns NIL."
  (let ((buffer (make-octets 16384)))
    (loop
      (let ((n (read-available-octets stream buffer)))
        (when (or (zerop n) (not (funcall receive (subseq buffer 0 n))))
          (return nil))))))

(defun exchange (host port tls request &optional receive)
  "Connect to HOST:PORT (with TLS if TLS), send the octets REQUEST and
return every octet the server sends until it closes the connection.
RECEIVE: a function that gets instead each part as it arrives (octets),
and returns NIL to close the connection; EXCHANGE then returns NIL."
  (handler-case
      (let ((address (let ((entry (sb-bsd-sockets:get-host-by-name host)))
                        (sb-bsd-sockets:host-ent-address entry)))
             (socket (make-instance 'sb-bsd-sockets:inet-socket
                                    :type :stream :protocol :tcp)))
        (unwind-protect
             (progn
               ;; neither connecting, sending nor receiving waits longer than 12 s
               (cffi:with-foreign-object (timeout :long 2)
                 (setf (cffi:mem-aref timeout :long 0) 12
                       (cffi:mem-aref timeout :long 1) 0)
                 (dolist (option '(20 21))     ; SO_RCVTIMEO, SO_SNDTIMEO
                   (cffi:foreign-funcall "setsockopt"
                                         :int (sb-bsd-sockets:socket-file-descriptor socket)
                                         :int 1 :int option :pointer timeout :uint 16 :int)))
               (sb-bsd-sockets:socket-connect socket address port)
               (let* ((raw (sb-bsd-sockets:socket-make-stream
                            socket :input t :output t
                                   :element-type '(unsigned-byte 8)
                                   :buffering :full))
                      (stream (if tls
                                  (cl+ssl:make-ssl-client-stream
                                   raw :hostname host :verify :required
                                       :alpn-protocols '("http/1.1"))
                                  raw)))
                 (when tls
                   ;; SSL_OP_IGNORE_UNEXPECTED_EOF: a server that closes without
                   ;; close_notify ends the data; it is not an error
                   (handler-case
                       (cffi:foreign-funcall "SSL_set_options"
                                             :pointer (cl+ssl::ssl-stream-handle stream)
                                             :uint64 #x80 :uint64)
                     (error () nil)))
                 (write-sequence request stream)
                 (finish-output stream)
                 (handler-case (if receive
                                   (receive-octets stream receive)
                                   (read-all-octets stream))
                   ;; servers that drop the connection without close_notify
                   (cl+ssl::ssl-error-syscall () (make-octets 0)))))
          (handler-case (sb-bsd-sockets:socket-close socket) (error () nil))))
    (network-error (e) (error e))
    (error (e)
      (error 'network-error :message (format nil "~A:~D: ~A" host port e)))))

(defun run-shell-command (program &rest args)
  "Run PROGRAM with ARGS; its standard output as a string."
  (with-output-to-string (out)
    (sb-ext:run-program program args :search t :output out :error nil)))

(defun wait-window-event (event timeout-ms)
  "SDL_WaitEventTimeout: wait at most TIMEOUT-MS for an event of the window."
  (cffi:foreign-funcall "SDL_WaitEventTimeout" :pointer event :int timeout-ms :uint8))

(defvar *idle-gc-epoch* nil)
(defvar *idle-gc-consed* 0)

(defun collect-garbage-when-idle ()
  "Collect garbage now when enough was allocated since the last
collection: called while the program waits (a window between its
frames), so that the collections come there and not in a frame.  True
when it collected."
  ;; (a collection of the nursery, after a quarter of it was allocated;
  ;; the bytes are counted from the last collection, whoever made it)
  (let ((consed (sb-ext:get-bytes-consed)))
    (unless (eq *idle-gc-epoch* sb-kernel::*gc-epoch*)
      (setf *idle-gc-epoch* sb-kernel::*gc-epoch*
            *idle-gc-consed* consed))
    (when (>= (- consed *idle-gc-consed*) (floor (sb-ext:bytes-consed-between-gcs) 4))
      (sb-ext:gc)
      (setf *idle-gc-epoch* sb-kernel::*gc-epoch*
            *idle-gc-consed* (sb-ext:get-bytes-consed))
      t)))

(defun run-main (function)
  "Call FUNCTION where waiting for the network is allowed."
  ;; A page with scripts keeps a few hundred MB alive while it loads (the
  ;; DOM, the trees of its scripts) and makes about 1 GB of garbage: with
  ;; the default nursery (5% of the heap) every collection copies the live
  ;; data again (a third of the time of github.com was the GC).  A fifth of
  ;; the heap collects about half as often.
  (setf (sb-ext:bytes-consed-between-gcs)
        (max (sb-ext:bytes-consed-between-gcs) (floor (sb-ext:dynamic-space-size) 5)))
  (funcall function))

(defun exit (&optional (code 0))
  (finish-output)
  (sb-ext:exit :code code :abort t))

(defun getenv (name) (sb-ext:posix-getenv name))

(defun command-line-arguments () (rest sb-ext:*posix-argv*))

(defun program-file ()
  "The path of the running program's file (on SBCL, the runtime's), or NIL."
  (handler-case (namestring (truename "/proc/self/exe"))
    (error () nil)))

(defun native-pathname (path)
  "PATH as a pathname: a string is the name of the file as the system writes
it (* ? [ are characters of the name, not wildcards)."
  (if (stringp path) (sb-ext:parse-native-namestring path) path))

(defun read-file-octets (path)
  (with-open-file (in (native-pathname path) :element-type '(unsigned-byte 8))
    (let ((data (make-octets (file-length in))))
      (read-sequence data in)
      data)))

(defun write-file-octets (path octets)
  (with-open-file (out (native-pathname path) :direction :output :if-exists :supersede
                                              :element-type '(unsigned-byte 8))
    (write-sequence octets out))
  path)

(defun file-exists-p (path)
  (and (probe-file (native-pathname path)) t))

(defun ensure-directory (path)
  "Make the directory PATH (a string ending in /) and those above it."
  (ensure-directories-exist (native-pathname path))
  path)

(defun move-file (from to)
  "Rename the file FROM to TO (paths), replacing TO."
  ;; (not RENAME-FILE: it merges TO with FROM, which may give TO a type)
  (multiple-value-bind (ok errno)
      (sb-unix:unix-rename (sb-ext:native-namestring (native-pathname from))
                           (sb-ext:native-namestring (native-pathname to)))
    (unless ok
      (error 'sb-int:simple-file-error :pathname from
                                :format-control "cannot rename ~A to ~A: ~A"
                                :format-arguments (list from to (sb-int:strerror errno)))))
  to)

(defun remove-file (path)
  "Delete the file PATH."
  (delete-file (native-pathname path))
  t)

(defun compile-native (form)
  "Compile the lambda expression FORM to machine code; the function, or NIL
when the compiler refuses it.  (The callers generate FORM; the notes of the
compiler are not for the user.)"
  (handler-case
      (handler-bind ((warning #'muffle-warning))
        (let ((*error-output* (make-broadcast-stream)))
          (multiple-value-bind (function warnings-p failure-p) (compile nil form)
            (declare (ignore warnings-p))
            (if failure-p nil function))))
    (serious-condition () nil)))

;;; The compilations of COMPILE-NATIVE-LATER: one thread compiles them in
;;; their order, while the thread that asked goes on.
(defvar *later-lock* (sb-thread:make-mutex :name "clairn compile-native-later"))
(defvar *later-ready* (sb-thread:make-waitqueue))
(defvar *later-jobs* '() "(form . done) not started, the last first.")
(defvar *later-thread* nil)

(defun compile-native-later (form done)
  "Compile the lambda expression FORM, of no arguments, as COMPILE-NATIVE
does, call the function, and call DONE with the list of its values (NIL
when the compiler refuses FORM): on another thread, so that DONE runs while
the caller goes on.  (The values are made before DONE publishes them.)"
  (sb-thread:with-mutex (*later-lock*)
    (push (cons form done) *later-jobs*)
    (unless *later-thread*
      (setf *later-thread* (sb-thread:make-thread #'compile-later-jobs
                                                  :name "clairn compiler")))
    (sb-thread:condition-notify *later-ready*))
  nil)

(defun compile-later-jobs ()
  (loop
    (let ((job (sb-thread:with-mutex (*later-lock*)
                 (loop until *later-jobs*
                       do (sb-thread:condition-wait *later-ready* *later-lock*))
                 (let ((last (car (last *later-jobs*))))
                   (setf *later-jobs* (butlast *later-jobs*))
                   last))))
      (handler-case
          (let* ((maker (compile-native (car job)))
                 (values (and maker (multiple-value-list (funcall maker)))))
            (sb-thread:barrier (:write))
            (funcall (cdr job) values))
        (serious-condition () nil)))))

(defun current-time-ms ()
  "Milliseconds since the Unix epoch."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* seconds 1000) (floor microseconds 1000))))

;;; The clock of the stages: the CPU time of the thread (GET-INTERNAL-REAL-TIME
;;; of SBCL is coarse; and the time that passes depends on what else the
;;; machine runs).  The other threads (CLAIRN/STAGES:WITHOUT-STAGES) are not
;;; counted.
(setf clairn/stages:*clock*
      (lambda ()
        (multiple-value-bind (seconds nanoseconds)
            ;; (SBCL on macOS has no constant for it: CLOCK_THREAD_CPUTIME_ID
            ;; of <time.h> there)
            (sb-unix:clock-gettime #+darwin 16 #-darwin sb-unix:clock-thread-cputime-id)
          (+ (* seconds 1000d0) (/ nanoseconds 1d6)))))

(defvar *random-state-fallback* nil)

(defun random-octets (n)
  "N octets from the system's source of randomness (/dev/urandom)."
  (let ((out (make-octets n)))
    (or (handler-case
            (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
              (= (read-sequence out in) n))
          (error () nil))
        (let ((state (or *random-state-fallback*
                         (setf *random-state-fallback* (make-random-state t)))))
          (dotimes (i n) (setf (aref out i) (random 256 state)))))
    out))


;;; Work in the background: FUNCTION runs on
;;; another thread of the OS while the window goes on drawing frames.
;;; BACKGROUND-RESULT does not wait: (values done-p result error).  An error
;;; in FUNCTION gives the result NIL and the error (a condition) as the
;;; third value, which is NIL otherwise.

(defun run-in-background (function)
  "Start FUNCTION on a thread of its own; the handle of BACKGROUND-RESULT."
  (sb-thread:make-thread (lambda ()
                           (handler-case (cons :done (funcall function))
                             (error (e) (cons :failed e))))
                         :name "clairn background"))

(defun background-result (handle)
  "(values done-p result error) of the work HANDLE, without waiting: NIL
while it runs; T and the value of its function; T, NIL and the condition
when its function signalled an error."
  (if (sb-thread:thread-alive-p handle)
      (values nil nil nil)
      (let ((outcome (sb-thread:join-thread handle :default nil)))
        (if (eq (car outcome) :done)
            (values t (cdr outcome) nil)
            (values t nil (cdr outcome))))))

(defun pmap (function list &key (limit 8))
  "Call FUNCTION on each element of LIST, several at a time (they wait for
the network); the results in order.  An error in a call gives NIL."
  ;; (the time goes to fetching: see WITH-STAGE)
  (clairn/stages:with-stage (:fetch)
    (pmap-1 function list limit)))

(defun pmap-1 (function list limit)
  (if (or (null list) (null (cdr list)))
      (mapcar (lambda (x) (handler-case (funcall function x) (error () nil))) list)
      (let* ((items (coerce list 'vector))
             (results (make-array (length items) :initial-element nil))
             (next 0)
             (lock (sb-thread:make-mutex))
             (bindings (list (cons '*standard-output* *standard-output*)
                             (cons '*error-output* *error-output*)))
             (threads
               (loop repeat (min limit (length items))
                     collect (sb-thread:make-thread
                              (lambda ()
                                (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                                  (clairn/stages:without-stages
                                   (loop
                                     (let ((i (sb-thread:with-mutex (lock)
                                                (prog1 next (incf next)))))
                                       (when (>= i (length items)) (return))
                                       (setf (aref results i)
                                             (handler-case (funcall function (aref items i)) (error () nil))))))))))))
        (mapc #'sb-thread:join-thread threads)
        (coerce results 'list))))

(defvar *global-lock* (sb-thread:make-mutex :name "clairn"))

(defmacro with-global-lock (&body body)
  "Run BODY while no other thread of PMAP runs a WITH-GLOBAL-LOCK body."
  `(sb-thread:with-recursive-lock (*global-lock*) ,@body))

;;; ---- things that happen later
;;;
;;; RUN-ASYNC runs a function in another thread (it may only compute and
;;; use the network); its callback is POSTed and runs in the main thread,
;;; which collects what was posted with TAKE-POSTED.

(defvar *posted* '())
(defvar *posted-lock* (sb-thread:make-mutex :name "clairn posted"))
(defvar *posted-queue* (sb-thread:make-waitqueue))
(defvar *wake-window* nil "A function that wakes the window's event loop, if one runs.")

(defun post (function)
  "Have FUNCTION called by the main thread (see TAKE-POSTED)."
  (sb-thread:with-mutex (*posted-lock*)
    (push function *posted*)
    (sb-thread:condition-broadcast *posted-queue*))
  (when *wake-window* (funcall *wake-window*))
  nil)

(defun take-posted ()
  "The functions posted since the last call, oldest first."
  (sb-thread:with-mutex (*posted-lock*)
    (prog1 (reverse *posted*) (setf *posted* '()))))

(defun wait-for-posted (timeout-ms)
  "Wait until something is posted, at most TIMEOUT-MS."
  (clairn/stages:with-stage (:idle)
    (wait-for-posted-1 timeout-ms)))

(defun wait-for-posted-1 (timeout-ms)
  (sb-thread:with-mutex (*posted-lock*)
    (unless *posted*
      (sb-thread:condition-wait *posted-queue* *posted-lock*
                                :timeout (/ (max 0 timeout-ms) 1000d0))))
  nil)

(defun run-async (function callback)
  "Call FUNCTION in another thread; then have CALLBACK called in the main
thread with its values (with NIL when it signalled an error)."
  (let ((bindings (list (cons '*standard-output* *standard-output*)
                        (cons '*error-output* *error-output*))))
    (sb-thread:make-thread
     (lambda ()
       (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
         (let ((values (multiple-value-list (handler-case (clairn/stages:without-stages
                                                              (funcall function))
                                                             (error (c) (values nil c))))))
           (post (lambda () (apply callback values))))))
     :name "clairn async"))
  nil)
