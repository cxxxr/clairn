;;;; Passed to `clysm build` before the files of a program of Stele's
;;;; framework written for a page (scripts/ui-build): when the program starts,
;;;; its application is made and its backend is STELE/UI:*BACKEND*, before the forms
;;;; of the program mount into "#app".  (Not part of the system
;;;; clairn/stele: the image that builds the program loads the system,
;;;; and makes no application.)

(stele/window:install-application)
