;;;; The time to read prelude.js in a new realm (the window of a page, a
;;;; frame or a worker).  Run by scripts/bench-prelude on SBCL and clysm.

(defpackage :clairn/scripts/bench-prelude
  (:use :cl)
  (:import-from :clairn/script/window #:make-window #:*prelude-function*)
  (:import-from :clairn/script/prelude-source #:*prelude-source*)
  (:export #:bench-prelude))
(in-package :clairn/scripts/bench-prelude)

(defmacro bench-prelude-add (place form)
  "FORM, adding the milliseconds it takes to PLACE."
  (let ((start (gensym "START")))
    `(let ((,start (clairn/platform:current-time-ms)))
       (multiple-value-prog1 ,form
         (incf ,place (- (clairn/platform:current-time-ms) ,start))))))

(defun bench-prelude-window ()
  (make-window (clairn/html:parse-html "<p>x</p>" :url "http://example.test/")))

(defun bench-prelude (&optional (n 20))
  "Print the time of the first window, and the average over N windows of
reading the prelude: converting, parsing and analyzing the source, and the
whole window with and without the prelude."
  (let ((first 0) (convert 0) (parse 0) (analyze 0) (with 0) (without 0))
    (bench-prelude-add first (bench-prelude-window))
    (dotimes (i n)
      (let* ((text (bench-prelude-add convert (clairn/js/types::js-string *prelude-source*)))
             (program (bench-prelude-add parse (clairn/js/parser-stmt::parse-script text)))
             (source (clairn/js/types::make-source text "clairn:prelude"))
             (clairn/js/scope::*current-source* source))
        (bench-prelude-add analyze (clairn/js/scope::analyze-program program :script :source source))))
    (dotimes (i n)
      (bench-prelude-add with (bench-prelude-window)))
    (dotimes (i n)
      (bench-prelude-add without (let ((*prelude-function* nil)) (bench-prelude-window))))
    (format t "prelude: ~D characters~%" (length *prelude-source*))
    (format t "first window: ~,1F ms~%" first)
    (format t "per window (average of ~D): convert ~,1F, parse ~,1F, analyze ~,1F ms~%"
            n (/ convert n 1.0) (/ parse n 1.0) (/ analyze n 1.0))
    (format t "  window ~,1F ms, without the prelude ~,1F ms~%"
            (/ with n 1.0) (/ without n 1.0))))
