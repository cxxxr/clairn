;;;; Tests of the time counted for each stage (src/stages.lisp).

(defpackage :clairn-tests/stages
  (:use :cl :clairn.test)
  (:import-from :clairn/stages #:*clock* #:reset-stage-times #:stage-times #:with-stage
                              #:without-stages))

(in-package :clairn-tests/stages)

(defmacro with-fake-clock ((advance) &body body)
  "Run BODY with a clock that moves only when (ADVANCE MS) is called."
  (let ((now (gensym "NOW")))
    `(let* ((,now 0d0)
            (*clock* (lambda () ,now)))
       (flet ((,advance (ms) (incf ,now ms)))
         (reset-stage-times)
         ,@body))))

(defun stage-ms (stage)
  (getf (stage-times) stage))

(deftest stages-are-exclusive
  (with-fake-clock (advance)
    (advance 1)                         ; outside any stage
    (with-stage (:style)
      (advance 2)
      (with-stage (:layout)
        (advance 4)
        ;; a stage inside itself goes on
        (with-stage (:layout) (advance 8)))
      (advance 16))
    (is (= 1 (stage-ms :other)))
    (is (= 18 (stage-ms :style)))
    (is (= 12 (stage-ms :layout)))))

(deftest stages-inside-fetch-count-as-fetch
  (with-fake-clock (advance)
    (with-stage (:fetch)
      (advance 2)
      (with-stage (:parse) (advance 4)))
    (is (= 6 (stage-ms :fetch)))
    (is (= 0 (stage-ms :parse)))))

(deftest stages-left-by-a-non-local-exit
  (with-fake-clock (advance)
    (catch 'out
      (with-stage (:script)
        (advance 2)
        (with-stage (:layout)
          (advance 4)
          (throw 'out nil))))
    (advance 8)
    (is (= 2 (stage-ms :script)))
    (is (= 4 (stage-ms :layout)))
    (is (= 8 (stage-ms :other)))))

(deftest stages-not-counted
  (with-fake-clock (advance)
    (without-stages
      (with-stage (:style) (advance 2)))
    (is (= 0 (stage-ms :style)))))
