;;;; Passed to `clysm build` before the files of a program of clysm's ui
;;;; written for a page (scripts/ui-build): when the program starts, its
;;;; application is made and its backend is UI:*BACKEND*, before the forms
;;;; of the program mount into "#app".  (Not part of the system
;;;; clairn/ui-backend: the image that builds the program loads the system,
;;;; and makes no application.)

(clairn-ui/window:install-application)
