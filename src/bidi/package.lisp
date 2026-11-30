;;;; The Unicode bidirectional algorithm and the data of Unicode it needs
;;;; (also for Arabic shaping).

(defpackage :clairn.bidi
  (:use :cl)
  (:export #:bidi-class #:bidi-levels #:bidi-visual-order #:bidi-mirror
           #:bidi-may-need-levels-p #:strong-direction #:rtl-runs #:reversed-run #:visual-string
           #:+bc-l+ #:+bc-r+ #:+bc-al+ #:+bc-en+ #:+bc-an+ #:+bc-nsm+ #:+bc-ws+ #:+bc-on+
           #:*arabic-forms* #:*arabic-lam-alef*))
