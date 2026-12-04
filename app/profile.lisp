;;;; The profile of the application: where cookies, localStorage and the
;;;; zoom of each site are kept, and when they are saved.  How they are
;;;; kept is the core's (CLAIRN/NET: the parts, their files, SAVE-PROFILE).
;;;;
;;;; A command keeps its profile in $CLAIRN_PROFILE (nothing when it is not
;;;; set or empty) and saves it when it ends; the window keeps it there or
;;;; else in DEFAULT-PROFILE-DIRECTORY, and saves it every few seconds.

(defpackage :clairn-app/profile
  (:use :cl :clairn/util)
  (:import-from :clairn) (:import-from :clairn/net) (:import-from :clairn/platform)
  (:export #:default-profile-directory #:call-with-profile #:use-window-profile))

(in-package :clairn-app/profile)

(defun default-profile-directory ()
  "Where the window keeps its profile when CLAIRN_PROFILE is not set:
$XDG_DATA_HOME/clairn/ or ~/.local/share/clairn/ (NIL when the environment
variable is set, also when it is empty: then nothing is kept)."
  (unless (clairn/platform:getenv "CLAIRN_PROFILE")
    (let ((data (clairn/net:directory-name (clairn/platform:getenv "XDG_DATA_HOME")))
          (home (clairn/net:directory-name (clairn/platform:getenv "HOME"))))
      (cond (data (concat data "clairn/"))
            (home (concat home ".local/share/clairn/"))))))

(defun call-with-profile (thunk)
  "Run THUNK (a command) with the profile that CLAIRN_PROFILE names; what
changed is saved when it ends."
  (let ((env (clairn/platform:getenv "CLAIRN_PROFILE")))
    (when env
      (setf clairn/net:*profile-directory* (clairn/net:directory-name env))))
  (unwind-protect (funcall thunk)
    (clairn/net:save-profile)))

(setf clairn:*call-command* #'call-with-profile)

(defun use-window-profile ()
  "The window keeps cookies and localStorage: in CLAIRN_PROFILE, or else in
the default profile."
  (unless (clairn/net:profile-directory)
    (setf clairn/net:*profile-directory* (default-profile-directory))))
