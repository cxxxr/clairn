;;;; Developing an application of Stele's framework on SBCL (bin/stele run):
;;;; the application's system is loaded with ASDF and its window opened;
;;;; its style sheets are read again when they are saved; with --watch its
;;;; Lisp files are compiled and loaded again when they are saved, and with
;;;; --swank PORT a Swank server (SLIME, `bin/stele eval`) changes the
;;;; running application.  After each reload or evaluation every component
;;;; is rendered again (UI:REFRESH).
;;;;
;;;; The window's thread (the main thread) owns the page.  An evaluation
;;;; from Swank runs in Swank's thread while the window's thread waits (it
;;;; is parked between two frames), so that the two never touch the page at
;;;; once; a reload runs in the window's thread, between frames.  When a
;;;; reload fails (a compile error, an error while loading), the error is
;;;; printed with its file and the window goes on with the code it had.
;;;;
;;;; From a REPL (SLIME, Lem, a plain SBCL), RUN opens the window of a
;;;; project in the main thread (asked from the REPL's thread):
;;;;   (asdf:load-system "stele/dev")
;;;;   (stele/dev:run "notes")          ; a system, or the project's directory
;;;; and in SLIME its evaluations wait for the window as with --swank.
;;;;
;;;; The system stele/dev (stele.asd; SBCL only, never in a native program),
;;;; which bin/stele run loads after scripts/ui-sbcl.lisp.

(defpackage :stele/dev
  (:use :cl)
  (:import-from :stele/ui) (:import-from :stele/backend) (:import-from :stele/window)
  ;; the menus of the windows (clairn/stele loads them too)
  (:import-from :stele/menus) (:import-from :clairn/platform)
  (:import-from :stele/project
                #:find-project #:project-system #:project-asd #:project-title
                #:project-width #:project-height #:project-entry #:project-css-files
                #:project-source-files #:project-app-id)
  (:export #:run #:run-project #:on-ui #:refresh #:reload #:restart-application
           #:eval-string))

(in-package :stele/dev)

(defvar *project* nil "The project that runs.")
(defvar *ui-thread* nil "The window's thread.")
(defvar *dates* '() "(path . write-date) of the watched Lisp files.")
(defvar *ui-parked* nil "True in a thread while the window's thread waits for it.")

(defun say (control &rest args)
  (fresh-line *error-output*)
  (format *error-output* "stele: ~?~%" control args)
  (finish-output *error-output*))

(defun application ()
  (stele/window:install-application))

(defun relative-name (path)
  "PATH relative to the project's directory when it is inside."
  (let ((name (namestring path))
        (dir (and *project* (namestring (make-pathname :name nil :type nil :version nil
                                                       :defaults (project-asd *project*))))))
    (if (and dir (> (length name) (length dir)) (string= dir name :end2 (length dir)))
        (subseq name (length dir))
        name)))

;;; ---- loading the system, with its errors shown

(defun first-line (string)
  (let ((end (position #\Newline string)))
    (if end (subseq string 0 end) string)))

(defun condition-message (condition)
  "The first line of CONDITION's message, with the line of the form when
the message says it (SBCL's read errors: \"in form starting at line: N\")."
  (let* ((text (princ-to-string condition))
         (at (search "starting at line: " text))
         (end (and at (position #\, text :start at))))
    (format nil "~A~@[ (at line ~A)~]" (string-right-trim ": " (first-line text))
            (and end (subseq text (+ at (length "starting at line: ")) end)))))

(defun condition-file (condition)
  "The file of a compile error of ASDF (UIOP:COMPILE-FILE-ERROR), or NIL."
  (handler-case
      (let ((action (first (uiop/lisp-build::compile-condition-context-arguments condition))))
        (and (consp action) (asdf:component-pathname (cdr action))))
    (error () nil)))

(defun compiled-form ()
  "In a handler of the compiler's conditions: the form being compiled, as
\"DEFUN NAME\" (SBCL's \"; in:\"), or NIL."
  (handler-case
      (let* ((context (sb-c::find-error-context nil))
             (form (and context (first (sb-c::compiler-error-context-context context)))))
        (and (consp form)
             (format nil "~(~{~A~^ ~}~)"
                     (loop for part in (subseq form 0 (min 2 (length form)))
                           collect (if (symbolp part) (symbol-name part) part)))))
    (error () nil)))

(defun load-system (&key (initial nil))
  "Compile and load the project's system (the files changed since it was
loaded).  True when it loaded.  Else print what failed (the compiler's
messages are printed above it, with the form: SBCL's \"; in: DEFUN ...\")
and return NIL."
  (let ((problems '())
        (*compile-verbose* nil) (*compile-print* nil)
        (start (get-internal-real-time)))
    (flet ((note (condition)
             ;; where: the file being compiled or loaded
             (let ((file (or *compile-file-truename* *load-truename*)))
               (when file
                 (push (list (relative-name file)
                             (if (typep condition 'style-warning) "style warning"
                                 (if (typep condition 'warning) "warning" "error"))
                             (format nil "~@[in (~A): ~]~A" (compiled-form)
                                     (condition-message condition)))
                       problems)))))
      (handler-case
          (handler-bind ((sb-ext:compiler-note #'muffle-warning)
                         (sb-kernel:redefinition-warning #'muffle-warning)
                         (warning #'note)
                         ;; (SBCL's compile errors, as a malformed form or a
                         ;; read error, are not ERRORs)
                         (sb-c:compiler-error #'note)
                         (error #'note))
            (asdf:load-system (project-system *project*))
            (when problems
              (say "~D warning~:P while compiling:" (length problems))
              (loop for (file kind message) in (reverse problems)
                    do (format *error-output* "  ~A: ~A: ~A~%" file kind message)))
            (unless initial
              (say "reloaded in ~D ms"
                   (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))
            t)
        (error (e)
          (let ((file (condition-file e))
                (errors (remove "error" (reverse problems) :key #'second :test-not #'string=))
                (warnings (remove "warning" (reverse problems) :key #'second :test-not #'string=)))
            (say "~:[reload failed~;cannot load ~:*~A~]~@[ (~A)~]:"
                 (and initial (project-system *project*))
                 (and file (relative-name file)))
            (loop for (file kind message) in (or errors warnings)
                  do (format *error-output* "  ~A: ~A: ~A~%" file kind message))
            (unless (or errors warnings)
              (format *error-output* "  ~A~%" (first-line (princ-to-string e))))
            (unless initial
              (format *error-output* "  (the window keeps the code it had; save the file again to retry)~%"))
            (finish-output *error-output*)
            nil))))))

;;; ---- the window's thread

(defun in-ui-p ()
  "True when this thread may touch the page: the window's thread, or one
it waits for."
  (or (null *ui-thread*) *ui-parked* (eq sb-thread:*current-thread* *ui-thread*)))

(defun call-on-ui (function)
  "Call FUNCTION in the window's thread, wait for it and return its values."
  (if (in-ui-p)
      (funcall function)
      (let ((done (sb-thread:make-semaphore)) (values '()) (failure nil))
        (clairn.platform:post
         (lambda ()
           (unwind-protect
                (handler-case
                    (setf values (multiple-value-list
                                  (stele/window:with-application ((application))
                                    (funcall function))))
                  (error (e) (setf failure e)))
             (sb-thread:signal-semaphore done))))
        (sb-thread:wait-on-semaphore done)
        (when failure (error failure))
        (values-list values))))

(defun on-ui (function)
  "Call FUNCTION (of no arguments) in the window's thread, with UI:*BACKEND*
the application's backend, then render again (REFRESH).  Its values."
  (multiple-value-prog1 (call-on-ui function)
    (refresh)))

(defun refresh-now ()
  (handler-case (stele/window:with-application ((application))
                  (stele/ui:refresh))
    (error (e) (say "error while rendering again: ~A" e))))

(defvar *refresh-pending* nil)

(defun refresh ()
  "Render every component again, in the window's thread (after functions
they call were redefined)."
  (if (in-ui-p)
      (refresh-now)
      (unless *refresh-pending*
        (setf *refresh-pending* t)
        (clairn.platform:post (lambda ()
                                (setf *refresh-pending* nil)
                                (refresh-now)))))
  nil)

(defun interface-definitions ()
  "(class-name . definition) of each interface class: what its
DEFINE-INTERFACE says (STELE/UI::INTERFACE-DEFINITION), which is EQUAL to
the one before unless the form changed."
  (loop for method in (sb-mop:generic-function-methods #'stele/ui::make-interface-panes)
        for class = (first (sb-mop:method-specializers method))
        for name = (and (typep class 'class) (class-name class))
        when name
          collect (cons name (get name 'stele/ui::interface-definition))))

(defun show-changes (definitions)
  "Show what changed after code was loaded or evaluated: render again, or,
when the DEFINE-INTERFACE of an interface changed since DEFINITIONS (its
panes, layouts or their initargs: they are made once, with the interface),
take the application off the window and call the entry point again."
  (if (set-difference (interface-definitions) definitions :test #'equal)
      (progn (say "an interface was defined again: the application starts again")
             (restart-application))
      (refresh)))

(defun call-with-ui-parked (function)
  "Call FUNCTION in this thread while the window's thread waits between
two frames; then show what changed (SHOW-CHANGES)."
  (if (in-ui-p)
      (let ((definitions (interface-definitions)))
        (multiple-value-prog1 (funcall function) (show-changes definitions)))
      (let ((definitions (interface-definitions))
            (parked (sb-thread:make-semaphore)) (release (sb-thread:make-semaphore)))
        (clairn.platform:post (lambda ()
                                (sb-thread:signal-semaphore parked)
                                (sb-thread:wait-on-semaphore release)))
        ;; (if the window does not take it within a second (a long callback),
        ;; evaluate anyway)
        (sb-thread:wait-on-semaphore parked :timeout 1)
        (unwind-protect
             (let ((*ui-parked* t))
               (stele/window:with-application ((application))
                 ;; (shown before the window goes on: an interface defined
                 ;; again is made again before it draws a frame with the
                 ;; old one, whose class lost or changed its panes)
                 (unwind-protect (funcall function)
                   (show-changes definitions))))
          (sb-thread:signal-semaphore release)))))

(defun restart-application ()
  "Take the application off the window and call the entry point again
\(after its interface's definition changed: new panes or layouts).  Its
state in global variables stays."
  (call-on-ui (lambda ()
                ;; (the other windows of the system close: the entry point
                ;; opens them again if it opens them)
                (dolist (interface (copy-list stele/ui:*interfaces*))
                  (when (stele/ui:interface-system-window interface)
                    (stele/ui:quit-interface interface :force t)))
                (dolist (root (copy-list stele/ui::*roots*))
                  (stele/ui:unmount root))
                (start))))

;;; ---- watching the Lisp files

(defun file-date (path)
  (handler-case (file-write-date path) (error () nil)))

(defun note-dates ()
  (setf *dates* (mapcar (lambda (path) (cons path (file-date path)))
                        (project-source-files *project*))))

(defun changed-files ()
  (loop for (path . date) in *dates*
        unless (eql date (file-date path)) collect path))

(defun reload ()
  "Compile and load what changed of the system, then show it (SHOW-CHANGES).
True when it loaded."
  (let ((changed (changed-files))
        (definitions (interface-definitions)))
    (when (member (project-asd *project*) changed :test #'equal)
      (handler-case (asdf:load-asd (project-asd *project*))
        (error (e) (say "~A: ~A" (relative-name (project-asd *project*)) e))))
    (prog1 (and (load-system) (progn (show-changes definitions) t))
      (note-dates))))

(defun watch ()
  (note-dates)
  (stele/window:poll-while (lambda ()
                                 (when (changed-files)
                                   (say "~{~A~^, ~} changed" (mapcar #'relative-name (changed-files)))
                                   (reload))
                                 t)
                               300))

;;; ---- Swank

(defparameter *evaluating-requests*
  '("INTERACTIVE-EVAL" "INTERACTIVE-EVAL-REGION" "EVAL-AND-GRAB-OUTPUT" "LISTENER-EVAL"
    "COMPILE-STRING-FOR-EMACS" "COMPILE-MULTIPLE-STRINGS-FOR-EMACS" "COMPILE-FILE-FOR-EMACS"
    "LOAD-FILE" "RE-EVALUATE-DEFVAR" "PPRINT-EVAL" "UNDEFINE-FUNCTION" "COMPILE-FILE-IF-NEEDED"
    "EVAL-STRING-IN-FRAME" "PPRINT-EVAL-STRING-IN-FRAME")
  "The requests of SLIME that evaluate (and may change the application):
they run while the window waits, and then everything is rendered again.
Others (completion, documentation) run as ever.")

(defun park-swank-evaluations ()
  "Have the requests of SLIME that evaluate run while the window waits
\(once Swank is loaded; again, the same)."
  (let ((eval-for-emacs (and (find-package "SWANK") (find-symbol "EVAL-FOR-EMACS" "SWANK"))))
    (when (and eval-for-emacs (fboundp eval-for-emacs))
      (sb-int:unencapsulate eval-for-emacs 'stele)
      (sb-int:encapsulate eval-for-emacs 'stele
                          (lambda (function form &rest args)
                            (if (and (consp form) (symbolp (first form))
                                     (member (symbol-name (first form)) *evaluating-requests*
                                             :test #'string=)
                                     ;; (only while a window runs)
                                     *ui-thread*)
                                (call-with-ui-parked (lambda () (apply function form args)))
                                (apply function form args)))))))

(defun start-swank (port)
  (handler-bind ((warning #'muffle-warning))
    (let ((*standard-output* (make-broadcast-stream)))
      (funcall (find-symbol "QUICKLOAD" "QL") :swank :silent t)))
  (park-swank-evaluations)
  (let ((*standard-output* (make-broadcast-stream)))
    (funcall (find-symbol "CREATE-SERVER" "SWANK") :port port :dont-close t))
  (say "Swank on port ~D (M-x slime-connect, or bin/stele eval FORM)" port))

;;; ---- `bin/stele eval`

(defun application-package ()
  "The package of the entry point, else CL-USER."
  (let* ((entry (and *project* (project-entry *project*)))
         (colon (and entry (position #\: entry))))
    (or (and colon (find-package (string-upcase (subseq entry 0 colon))))
        (find-package "CL-USER"))))

(defun eval-string (string)
  "Evaluate the forms of STRING in the package of the application (a
request of Swank: the window waits meanwhile).  The values of the last, as a string."
  (let ((*package* (application-package)) (values '()) (position 0))
    (loop
      (multiple-value-bind (form next) (read-from-string string nil string :start position)
        (when (eq form string) (return))
        (setf values (multiple-value-list
                      ;; (evaluating what the developer typed is the point)
                      (locally #+mallet (declare (mallet:suppress :no-eval))
                        (eval form)))
              position next)))
    (format nil "~{~S~^~%~}" values)))

;;; ---- running

(defun start ()
  "Mount the application: call its entry point."
  (let ((entry (project-entry *project*)))
    (when entry
      (funcall (let ((*package* (find-package "CL-USER"))) (read-from-string entry))))))

(defun run-project (directory &key system swank watch width height title)
  "Load the project in DIRECTORY (its system SYSTEM, else its only .asd),
open its window in this thread and handle its events until it is closed.
NIL when the system cannot be loaded (the errors are printed)."
  (setf *project* (find-project directory system))
  ;; (the class of the window: the project's name, not "sbcl")
  (setf stele/backend:*application-id* (project-app-id *project*))
  (setf stele/window:*watched-css-files*
        (mapcar #'namestring (project-css-files *project*)))
  (stele/window:install-watched-sheets)
  (unless (load-system :initial t)
    (return-from run-project nil))
  (setf *ui-thread* sb-thread:*current-thread*)
  (when watch (watch))
  (when swank
    (handler-case (start-swank swank)
      (error (e) (say "no Swank server: ~A" e))))
  (say "~A runs~:[~;; Lisp files are reloaded when saved~]; style sheets are read again when saved"
       (project-system *project*) watch)
  (unwind-protect
       (handle-window title width height)
    (setf *ui-thread* nil)))

(defun handle-window (title width height)
  (stele/window:run-application
   (lambda ()
     (handler-bind ((error (lambda (e)
                             (say "error in the entry point ~A: ~A"
                                  (project-entry *project*) e))))
       (start)))
   :application (application)
   :title (or title (project-title *project*))
   :width (or width (project-width *project*))
   :height (or height (project-height *project*))))

;;; ---- from a REPL

(defun project-directory-of (project)
  "The directory and the system of PROJECT: the name of a system that ASDF
knows (a string or a symbol), or a project's directory."
  (let ((system (and (or (symbolp project)
                         (and (stringp project) (not (find #\/ project))))
                     (asdf:find-system (string-downcase (string project)) nil))))
    (if system
        (values (asdf:system-source-directory system) (asdf:component-name system))
        (values (uiop:ensure-directory-pathname
                 (uiop:native-namestring (merge-pathnames project)))
                nil))))

(defun run (project &key system watch width height title thread)
  "Open the window of PROJECT from a REPL: PROJECT is the name of its system
\(once its .asd is loaded: \"notes\" or :notes) or its directory.  WATCH,
WIDTH, HEIGHT, TITLE as stele run's options.

The window runs in the main thread of the Lisp, where the desktop wants it
\(GNOME's frame on Wayland, libdecor's GTK plugin, is drawn only there;
macOS has its windows there).  Called from another thread, as SLIME's and
Lem's REPLs are, RUN asks the main thread (which waits for input) to run
it and returns T at once: the REPL stays usable (change the application
with ON-UI or EVAL-STRING, or from SLIME, whose evaluations wait for the
window).  Called in the main thread (a REPL in a terminal), it returns
when the window is closed.  With THREAD true the window runs in a thread
of its own (RUN returns it), without the frame of GNOME on Wayland.  NIL
when the system cannot be loaded or a window already runs."
  (when (and *ui-thread* (sb-thread:thread-alive-p *ui-thread*))
    (say "a window already runs (~A); close it first" (project-system *project*))
    (return-from run nil))
  (multiple-value-bind (directory found) (project-directory-of project)
    (park-swank-evaluations)
    (let ((out *standard-output*) (err *error-output*)
          (main (sb-thread:main-thread)))
      (flet ((open-window ()
               ;; (its messages where RUN was called)
               (let ((*standard-output* out) (*error-output* err))
                 (handler-case
                     (run-project directory :system (or system found) :watch watch
                                            :width width :height height :title title)
                   (error (e) (say "the window ended with an error: ~A" e) nil)))))
        (cond (thread
               (sb-thread:make-thread #'open-window :name "stele window"))
              ((or (eq sb-thread:*current-thread* main)
                   (not (sb-thread:thread-alive-p main)))
               (open-window))
              (t
               (sb-thread:interrupt-thread main (lambda ()
                                                  (sb-sys:with-interrupts (open-window))))
               t))))))
