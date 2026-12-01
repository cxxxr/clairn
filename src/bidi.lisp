;;;; The Unicode bidirectional algorithm and the data of Unicode it needs
;;;; (also for Arabic shaping): the entry of src/bidi/, which re-exports the
;;;; names the other parts use.  The nickname clairn.bidi is the name the
;;;; callers have used.

(defpackage :clairn/bidi
  (:nicknames :clairn.bidi)
  (:use)
  (:import-from :clairn/bidi/bidi
                #:bidi-class #:bidi-levels #:bidi-visual-order #:bidi-mirror
                #:bidi-may-need-levels-p #:bidi-rtl-free-p #:strong-direction #:rtl-runs #:reversed-run #:visual-string
                #:+bc-l+ #:+bc-r+ #:+bc-al+ #:+bc-en+ #:+bc-an+ #:+bc-nsm+ #:+bc-ws+ #:+bc-on+)
  (:import-from :clairn/bidi/data #:*arabic-forms* #:*arabic-lam-alef*)
  (:export #:bidi-class #:bidi-levels #:bidi-visual-order #:bidi-mirror
           #:bidi-may-need-levels-p #:bidi-rtl-free-p #:strong-direction #:rtl-runs #:reversed-run #:visual-string
           #:+bc-l+ #:+bc-r+ #:+bc-al+ #:+bc-en+ #:+bc-an+ #:+bc-nsm+ #:+bc-ws+ #:+bc-on+
           #:*arabic-forms* #:*arabic-lam-alef*))
