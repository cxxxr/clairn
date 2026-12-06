;;;; The host of a native program of clysm (clysm build --target native):
;;;; the C library through CFFI, OpenSSL (cl+ssl), the sockets and green
;;;; threads of clysm's runtime.  The window, the fonts and the canvas are
;;;; those of SBCL (sbcl-window.lisp, sbcl-font.lisp, sbcl-canvas.lisp).
;;;;
;;;; clysm's threads take turns (one runs at a time): a thread that waits
;;;; for the network lets the others run, so reads wait through the runtime
;;;; (SYS::%NATIVE-WAIT-INPUT) before they read.

(defpackage :clairn/platform/native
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
  (:import-from :cl+ssl))

(in-package :clairn/platform/native)

(defconstant +io-timeout+ 12 "Seconds that connecting, sending or receiving may take.")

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
    (join-octet-chunks (nreverse chunks) total)))

(defun join-octet-chunks (chunks total)
  (let ((result (make-octets total)) (pos 0))
    (dolist (chunk chunks result)
      (replace result chunk :start1 pos)
      (incf pos (length chunk)))))

(defun wait-input (fd)
  (unless (sys::%native-wait-input fd +io-timeout+)
    (error "timeout")))

(defun set-socket-timeouts (fd)
  "Without other threads a read blocks: at most +IO-TIMEOUT+ seconds."
  (cffi:with-foreign-object (timeout :long 2)
    (setf (cffi:mem-aref timeout :long 0) +io-timeout+
          (cffi:mem-aref timeout :long 1) 0)
    (dolist (option #+darwin '(#x1006 #x1005) #-darwin '(20 21)) ; SO_RCVTIMEO, SO_SNDTIMEO
      (cffi:foreign-funcall "setsockopt" :int fd :int #+darwin #xffff #-darwin 1
                                         :int option :pointer timeout :uint 16 :int))))

(defun read-all-plain (fd &optional receive)
  "The octets of FD until the server closes it; RECEIVE: as for EXCHANGE."
  (let ((chunks '()) (total 0))
    (loop
      (wait-input fd)
      (let* ((buffer (make-octets 16384))
             (n (sys::%tcp-read fd buffer)))
        (when (zerop n) (return))
        (let ((chunk (if (= n (length buffer)) buffer (subseq buffer 0 n))))
          (if receive
              (unless (funcall receive chunk) (return))
              (progn (push chunk chunks)
                     (incf total n))))))
    (and (not receive) (join-octet-chunks (nreverse chunks) total))))

(defun read-all-tls (stream fd &optional receive)
  "Read the TLS STREAM (on FD) until the server closes it: SSL_read, waiting
for the socket first when OpenSSL has nothing left.  RECEIVE: as for EXCHANGE."
  (let ((ssl (cl+ssl::ssl-stream-handle stream)) (chunks '()) (total 0))
    (cffi:with-foreign-object (buf :uint8 16384)
      (loop
        (when (zerop (cffi:foreign-funcall "SSL_pending" :pointer ssl :int))
          (wait-input fd))
        (let ((n (cffi:foreign-funcall "SSL_read" :pointer ssl :pointer buf :int 16384 :int)))
          (if (plusp n)
              (let ((chunk (make-octets n)))
                (dotimes (i n) (setf (aref chunk i) (cffi:mem-aref buf :uint8 i)))
                (if receive
                    (unless (funcall receive chunk) (return))
                    (progn (push chunk chunks)
                           (incf total n))))
              (let ((e (cffi:foreign-funcall "SSL_get_error" :pointer ssl :int n :int)))
                (case e
                  ((2 3))                                  ; WANT_READ, WANT_WRITE: again
                  ((5 6) (return))                         ; SYSCALL (no close_notify), ZERO_RETURN
                  (t (error "TLS error ~D" e))))))))
    (and (not receive) (join-octet-chunks (nreverse chunks) total))))

(defun exchange (host port tls request &optional receive)
  "Connect to HOST:PORT (with TLS if TLS), send the octets REQUEST and
return every octet the server sends until it closes the connection.
RECEIVE: a function that gets instead each part as it arrives (octets),
and returns NIL to close the connection; EXCHANGE then returns NIL."
  (handler-case
      (let ((fd (sys::%tcp-connect host port :timeout +io-timeout+)))
        (unwind-protect
             (progn
               (set-socket-timeouts fd)
               (if tls
                   (let ((stream (cl+ssl:make-ssl-client-stream
                                  fd :hostname host :verify :required
                                     :alpn-protocols '("http/1.1"))))
                     ;; SSL_OP_IGNORE_UNEXPECTED_EOF: a server that closes without
                     ;; close_notify ends the data; it is not an error
                     (cffi:foreign-funcall "SSL_set_options"
                                           :pointer (cl+ssl::ssl-stream-handle stream)
                                           :uint64 #x80 :uint64)
                     (write-sequence request stream)
                     (finish-output stream)
                     (prog1 (read-all-tls stream fd receive)
                       (handler-case (cffi:foreign-funcall "SSL_free"
                                                           :pointer (cl+ssl::ssl-stream-handle stream)
                                                           :void)
                         (error () nil))))
                   (progn
                     (sys::%tcp-write fd request)
                     (read-all-plain fd receive))))
          (handler-case (sys::%tcp-close fd) (error () nil))))
    (network-error (e) (error e))
    (error (e)
      (error 'network-error :message (format nil "~A:~D: ~A" host port e)))))

(defun run-shell-command (program &rest args)
  "Run PROGRAM with ARGS; its standard output as a string."
  (values (sys::%run-program-sync (cons program args) :error-output nil)))

(defun wait-window-event (event timeout-ms)
  "SDL_WaitEventTimeout, letting the other threads run meanwhile: they run
while the window has no event, and the wait is short while one waits for
the network."
  (let ((end (+ (get-internal-real-time)
                (floor (* timeout-ms internal-time-units-per-second) 1000))))
    (loop
      (sys::thread-yield)
      (let* ((left (floor (* 1000 (- end (get-internal-real-time))) internal-time-units-per-second))
             (step (if (cdr (sys::all-threads)) (min 5 left) left))
             (r (cffi:foreign-funcall "SDL_WaitEventTimeout" :pointer event :int (max 0 step) :uint8)))
        (when (or (plusp r) (<= left step)) (return r))))))

(defun collect-garbage-when-idle ()
  "Collect garbage now when enough was allocated since the last
collection: called while the program waits (a window between its
frames), so that the collections come there and not in a frame.  True
when it collected."
  ;; (a minor collection costs a few ms, most of it the roots: after 16 MB
  ;; of the 64 MB that start one in the middle of the work)
  (plusp (sys::%c-call "rt_gc_idle" "i(l)" (* 16 1024 1024))))

(defun run-main (function)
  "Call FUNCTION where waiting for the network is allowed."
  (funcall function))

(defun exit (&optional (code 0))
  (finish-output)
  (finish-output *error-output*)
  (sys::%exit code))

(defun getenv (name) (sys::%getenv name))

(defun command-line-arguments () (sys::%command-line-arguments))

(defun program-file ()
  "The path of the running program's file (symbolic links followed), or NIL
where /proc/self/exe is not (macOS)."
  (handler-case (namestring (truename "/proc/self/exe"))
    (error () nil)))

(defun native-path (path)
  "The name of the file PATH for the system: a string as it is.  (clysm's
OPEN and PROBE-FILE parse a string as a pathname, where a name with * is
wild: these functions call the runtime's functions of files with the name.)"
  (if (stringp path) path (namestring path)))

(defun file-error-with-errno (path what)
  (error 'file-error :pathname path
                     :format-control "cannot ~A ~A (error ~D)"
                     :format-arguments (list what path (sys::%c-call "clysm_errno" "i()"))))

(defun read-file-octets (path)
  (let* ((name (native-path path))
         (kind (sys::%native-file-kind name)))
    (case kind
      (0 (error 'file-error :pathname path
                            :format-control "~A: no such file" :format-arguments (list name)))
      (2 (error 'file-error :pathname path
                            :format-control "~A is a directory" :format-arguments (list name))))
    (let ((octets (sys::%fs-read-octets nil name)))
      (unless octets
        (file-error-with-errno name "read"))
      (let ((data (make-octets (length octets))))
        (replace data octets)
        data))))

(defun write-file-octets (path octets)
  (let ((name (native-path path)))
    (unless (sys::%fs-write-octets nil name octets (length octets))
      (file-error-with-errno name "write")))
  path)

(defun file-exists-p (path)
  (/= 0 (sys::%native-file-kind (native-path path))))

(defun ensure-directory (path)
  "Make the directory PATH (a string ending in /) and those above it."
  (ensure-directories-exist path)
  path)

(defun move-file (from to)
  "Rename the file FROM to TO (paths), replacing TO."
  (unless (sys::%host-rename-file (native-path from) (native-path to))
    (file-error-with-errno from "rename"))
  to)

(defun remove-file (path)
  "Delete the file PATH."
  ;; (clysm's DELETE-FILE parses a string as a pathname and refuses a wild one)
  (let ((name (native-path path)))
    (when (= 0 (sys::%native-file-kind name))
      (error 'file-error :pathname path
                         :format-control "~A: no such file" :format-arguments (list name)))
    (unless (= 0 (cffi:foreign-funcall "unlink" :string name :int))
      (file-error-with-errno name "delete")))
  t)

(defun compile-native (form)
  "No compiler at run time here: NIL (the callers keep what they have)."
  (declare (ignore form))
  nil)

(defun compile-native-later (form done)
  "As on SBCL: here at once (COMPILE-NATIVE gives NIL)."
  (funcall done (let ((maker (compile-native form)))
                  (and maker (multiple-value-list (funcall maker))))))

(defun current-time-ms ()
  "Milliseconds since the Unix epoch."
  (cffi:with-foreign-object (tv :long 2)
    (cffi:foreign-funcall "gettimeofday" :pointer tv :pointer (cffi:null-pointer) :int)
    (+ (* (cffi:mem-aref tv :long 0) 1000) (floor (cffi:mem-aref tv :long 1) 1000))))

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
;;; (A thread of the OS of clysm's runtime, which shares the heap: its
;;; result comes through a mailbox.)

(defstruct (background (:constructor make-background (thread mailbox)))
  thread mailbox (done nil) (value nil) (error nil))

(defun run-in-background (function)
  (let* ((mailbox (sys:make-mailbox))
         (thread (sys:make-os-thread
                  (lambda ()
                    (sys:mailbox-send mailbox (handler-case (cons :done (funcall function))
                                                (error (e) (cons :failed e)))))
                  :name "clairn background")))
    (make-background thread mailbox)))

(defun background-result (handle)
  (unless (background-done handle)
    (multiple-value-bind (outcome got) (sys:mailbox-receive (background-mailbox handle) :wait nil)
      (when got
        (sys:join-os-thread (background-thread handle))
        (sys:close-mailbox (background-mailbox handle))
        (setf (background-done handle) t)
        (if (eq (car outcome) :done)
            (setf (background-value handle) (cdr outcome))
            (setf (background-error handle) (cdr outcome))))))
  (values (background-done handle) (background-value handle) (background-error handle)))

(defun pmap (function list &key (limit 8))
  "Call FUNCTION on each element of LIST, several at a time (they wait for
the network); the results in order.  An error in a call gives NIL."
  (if (or (null list) (null (cdr list)))
      (mapcar (lambda (x) (handler-case (funcall function x) (error () nil))) list)
      (let* ((items (coerce list 'vector))
             (results (make-array (length items) :initial-element nil))
             (next 0)
             (bindings (list (cons '*standard-output* *standard-output*)
                             (cons '*error-output* *error-output*)))
             (threads
               (loop repeat (min limit (length items))
                     collect (sys::make-thread
                              (lambda ()
                                (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                                  (loop
                                    ;; (threads take turns: no lock is needed here)
                                    (let ((i (prog1 next (incf next))))
                                      (when (>= i (length items)) (return))
                                      (setf (aref results i)
                                            (handler-case (funcall function (aref items i))
                                              (error () nil)))))))))))
        (mapc #'sys::join-thread threads)
        (coerce results 'list))))

(defvar *global-lock* (sys::make-mutex :name "clairn"))

(defmacro with-global-lock (&body body)
  "Run BODY while no other thread of PMAP runs a WITH-GLOBAL-LOCK body."
  `(sys::with-mutex (*global-lock* :recursive t) ,@body))

;;; ---- things that happen later
;;;
;;; RUN-ASYNC runs a function in another thread; its callback is POSTed and
;;; runs in the main thread, which collects what was posted with TAKE-POSTED.

(defvar *posted* '())
(defvar *posted-lock* (sys::make-mutex :name "clairn posted"))
(defvar *posted-queue* (sys::make-waitqueue))
(defvar *wake-window* nil "A function that wakes the window's event loop, if one runs.")

(defun post (function)
  "Have FUNCTION called by the main thread (see TAKE-POSTED)."
  (sys::with-mutex (*posted-lock*)
    (push function *posted*)
    (sys::condition-broadcast *posted-queue*))
  (when *wake-window* (funcall *wake-window*))
  nil)

(defun take-posted ()
  "The functions posted since the last call, oldest first."
  (sys::with-mutex (*posted-lock*)
    (prog1 (reverse *posted*) (setf *posted* '()))))

(defun wait-for-posted (timeout-ms)
  "Wait until something is posted, at most TIMEOUT-MS."
  (sys::with-mutex (*posted-lock*)
    (unless *posted*
      (sys::condition-wait *posted-queue* *posted-lock*
                           :timeout (/ (max 0 timeout-ms) 1000d0))))
  nil)

(defun run-async (function callback)
  "Call FUNCTION in another thread; then have CALLBACK called in the main
thread with its values (with NIL when it signalled an error)."
  (let ((bindings (list (cons '*standard-output* *standard-output*)
                        (cons '*error-output* *error-output*))))
    (sys::make-thread
     (lambda ()
       (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
         (let ((values (multiple-value-list (handler-case (funcall function)
                                                             (error (c) (values nil c))))))
           (post (lambda () (apply callback values))))))
     :name "clairn async"))
  nil)
