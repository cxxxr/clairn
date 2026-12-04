;;;; Tests of the work in the background (clairn/platform:run-in-background).

(defpackage :clairn-tests/background
  (:use :cl :clairn/test)
  (:import-from :clairn/platform))

(in-package :clairn-tests/background)

(defun wait-for (handle)
  "The result of the work HANDLE, asked until it is done (at most 10 s)."
  (let ((start (clairn/platform:current-time-ms)))
    (loop
      (multiple-value-bind (done result) (clairn/platform:background-result handle)
        (when done (return result)))
      (when (> (- (clairn/platform:current-time-ms) start) 10000)
        (return :timeout)))))

(deftest background-work-gives-its-result
  (let ((handle (clairn/platform:run-in-background
                 (lambda () (loop for i below 100000 sum i)))))
    (is-equal (wait-for handle) 4999950000)
    ;; (asked again: the same)
    (is-equal (nth-value 1 (clairn/platform:background-result handle)) 4999950000)))

(deftest background-work-shares-the-heap
  (let* ((lines (loop for i below 1000 collect (format nil "line ~D" i)))
         (handle (clairn/platform:run-in-background
                  (lambda () (count-if (lambda (line) (search "9" line)) lines)))))
    (is-equal (wait-for handle) 271)))

(deftest background-error-gives-nil
  (is-equal (wait-for (clairn/platform:run-in-background (lambda () (error "no"))))
            nil))

(deftest background-error-is-the-third-value
  ;; a failure is told from a result of NIL, and from work that runs
  (let ((failed (clairn/platform:run-in-background (lambda () (error "no such file"))))
        (empty (clairn/platform:run-in-background (lambda () nil))))
    (wait-for failed)
    (wait-for empty)
    (multiple-value-bind (done result error) (clairn/platform:background-result failed)
      (is done)
      (is (null result))
      (is (typep error 'error))
      (is-equal "no such file" (and error (princ-to-string error))))
    (multiple-value-bind (done result error) (clairn/platform:background-result empty)
      (is done)
      (is (null result))
      (is (null error)))))

(deftest background-work-that-runs-is-not-done
  ;; (in a page there is no other thread: the work is done at once)
  #-(and clysm (not clysm-native))
  (let ((handle (clairn/platform:run-in-background (lambda () (sleep 0.5) :finished))))
    (multiple-value-bind (done result error) (clairn/platform:background-result handle)
      (is (not done))
      (is (null result))
      (is (null error)))
    (is-equal (wait-for handle) :finished)))
