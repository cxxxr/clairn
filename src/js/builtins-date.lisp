;;;; Built-ins: Date.
;;;;
;;;; The time value of a Date object is (DATE-TIME d): a double, NaN when
;;;; the date is invalid.  All the arithmetic here is done with Lisp
;;;; integers (milliseconds since the epoch; NIL stands for NaN), so MakeDay,
;;;; MakeTime, MakeDate and TimeClip are exact.
;;;;
;;;; The time zone.  The engine has no time zone database; the embedder
;;;; supplies local time through (REALM-TIME-ZONE-OFFSET-HOOK realm), a
;;;; function
;;;;
;;;;     (lambda (utc-time-ms) ...) -> offset-minutes [, name [, id]]
;;;;
;;;; called with an instant (an integer, milliseconds since the epoch, UTC)
;;;; and returning the offset of local time from UTC at that instant in
;;;; minutes (540 for Japan), optionally the name of the zone at that
;;;; instant for Date.prototype.toString ("Japan Standard Time") and its
;;;; IANA identifier for Intl ("Asia/Tokyo").  Without a hook the zone is
;;;; the fixed offset *DEFAULT-TIME-ZONE-OFFSET*.
;;;;
;;;; The clock is *CURRENT-TIME-FUNCTION* (tests bind it).

(defpackage :clairn/js/builtins-date
  (:use :cl :clairn/util)
  (:import-from :clairn/platform)
  (:import-from :clairn/js/float #:+nan+ #:finite-p)
  (:import-from :clairn/js/types #:*realm* #:*symbol-to-primitive* #:+attr-configurable+
                #:+no-slots+ #:code #:date-time #:intrinsic #:js-date-p #:js-object-p #:js-string-p
                #:key #:make-js-date #:realm #:realm-time-zone-offset-hook)
  (:import-from :clairn/js/shapes #:make-object #:put #:root-shape)
  (:import-from :clairn/js/objects #:call0 #:js-get)
  (:import-from :clairn/js/convert #:display #:flat #:ordinary-to-primitive #:to-number #:to-object
                #:to-primitive #:to-string)
  (:import-from :clairn/js/function #:&argc #:&args #:&fn #:defnative
                #:get-prototype-from-constructor #:make-native-constructor #:make-native-function
                #:native #:throw-range-error #:throw-type-error)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:export #:current-time-value #:date-fields #:default-time-zone-name #:pad-integer #:strcat
           #:time-clip #:time-value-number #:time-zone-at)
  ;; Forward declarations: this file calls these first; their definitions are in builtins-intl.lisp
  ;; (which import them from here).
  (:export #:intl-format-date))
(in-package :clairn/js/builtins-date)

;;; ---- the clock and the time zone

(defvar *default-time-zone-offset* 540
  "The offset of local time from UTC in minutes, when the realm has no
time zone hook.")
(defvar *default-time-zone-name* nil
  "The name of the default zone in Date.prototype.toString; NIL: derived
from the offset (\"Japan Standard Time\" for 540).")
(defvar *default-time-zone-id* nil
  "The IANA identifier of the default zone; NIL: derived from the offset.")

(defvar *date-clock-base* nil)

(defun default-current-time-ms ()
  "Milliseconds since 1970-01-01T00:00Z, from the clock of the platform."
  (let ((ms (clairn/platform:current-time-ms)))
    (if (> ms 946684800000)
        ms                              ; the platform counts from the epoch
        ;; a clock that counts from some other moment: anchor it once
        (+ ms (or *date-clock-base*
                  (setf *date-clock-base*
                        (- (* 1000 (- (get-universal-time) 2208988800)) ms)))))))

(defvar *current-time-function* 'default-current-time-ms
  "A function of no arguments: the current time in milliseconds since the
epoch (an integer or a float).")

(defun current-time-value ()
  "The current time as an integer time value."
  (values (floor (funcall *current-time-function*))))

(defun time-zone-offset-name (offset)
  "The text of OFFSET (minutes) as in GMT+09:00."
  (multiple-value-bind (h m) (floor (abs offset) 60)
    (format nil "GMT~A~2,'0D:~2,'0D" (if (< offset 0) "-" "+") h m)))

(defun default-time-zone-name (offset)
  (case offset
    (540 "Japan Standard Time")
    (0 "Coordinated Universal Time")
    (t (time-zone-offset-name offset))))

(defun default-time-zone-id (offset)
  (case offset
    (540 "Asia/Tokyo")
    (0 "UTC")
    (t (multiple-value-bind (h m) (floor (abs offset) 60)
         (format nil "~A~2,'0D:~2,'0D" (if (< offset 0) "-" "+") h m)))))

(defun time-zone-at (utc)
  "Three values: the offset in minutes of local time at the instant UTC (an
integer time value), the name of the zone and its identifier."
  (let ((hook (and *realm* (realm-time-zone-offset-hook *realm*))))
    (if hook
        (multiple-value-bind (offset name id) (funcall hook utc)
          (let ((offset (if (integerp offset) offset (round offset))))
            (values offset
                    (or name (default-time-zone-name offset))
                    (or id (default-time-zone-id offset)))))
        (let ((offset *default-time-zone-offset*))
          (values offset
                  (or *default-time-zone-name* (default-time-zone-name offset))
                  (or *default-time-zone-id* (default-time-zone-id offset)))))))

(defconstant +ms-per-day+ 86400000)
(defconstant +max-time+ 8640000000000000)

(defun local-time (tv)
  "LocalTime: the local time value of the UTC time value TV."
  (+ tv (* 60000 (time-zone-at tv))))

(defun utc-from-local (local)
  "UTC(t): the time value of the local time value LOCAL (NIL stays NIL)."
  (cond ((null local) nil)
        ((> (abs local) (+ +max-time+ (* 2 +ms-per-day+))) nil)
        (t (let* ((o1 (time-zone-at local))
                  (o2 (time-zone-at (- local (* 60000 o1)))))
             (- local (* 60000 o2))))))

(defun time-clip (tv)
  (if (and tv (<= (abs tv) +max-time+)) tv nil))

;;; ---- the calendar

(defun days-from-civil (year month day)
  "The day number (days since 1970-01-01) of YEAR, MONTH (1 to 12), DAY."
  (let* ((y (if (<= month 2) (1- year) year))
         (era (floor y 400))
         (yoe (- y (* era 400)))
         (doy (+ (floor (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5) (1- day)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun civil-from-days (days)
  "Three values: the year, month (1 to 12) and day of the day number DAYS."
  (let* ((z (+ days 719468))
         (era (floor z 146097))
         (doe (- z (* era 146097)))
         (yoe (floor (- (+ (- doe (floor doe 1460)) (floor doe 36524)) (floor doe 146096)) 365))
         (doy (- doe (- (+ (* 365 yoe) (floor yoe 4)) (floor yoe 100))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (d (1+ (- doy (floor (+ (* 153 mp) 2) 5))))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (values (+ yoe (* era 400) (if (<= m 2) 1 0)) m d)))

(defun date-fields (tv)
  "The fields of the time value TV: year, month (0 to 11), day of the
month, hours, minutes, seconds, milliseconds, day of the week."
  (multiple-value-bind (days rem) (floor tv +ms-per-day+)
    (multiple-value-bind (y m d) (civil-from-days days)
      (values y (1- m) d
              (floor rem 3600000)
              (mod (floor rem 60000) 60)
              (mod (floor rem 1000) 60)
              (mod rem 1000)
              (mod (+ days 4) 7)))))

(defun date-arg (number)
  "The integer of the number NUMBER (ToIntegerOrInfinity), NIL when it is
not finite."
  (cond ((integerp number) number)
        ((finite-p number) (values (truncate number)))
        (t nil)))

(defun ieee-integer (x)
  "The integer X (or NIL) rounded as a double would hold it (ties to even);
NIL beyond the doubles.  Sums and products of integral doubles made with it
are the IEEE 754 results that MakeTime and MakeDate ask for."
  (cond ((null x) nil)
        ((< (integer-length x) 54) x)
        (t (let* ((m (abs x))
                  (drop (- (integer-length m) 53))
                  (q (ash m (- drop))))
             (when (and (logbitp (1- drop) m)
                        (or (oddp q)
                            (and (> drop 1) (logtest m (1- (ash 1 (1- drop)))))))
               (setf q (1+ q)))
             (let ((r (ash q drop)))
               (cond ((> (integer-length r) 1024) nil)
                     ((minusp x) (- r))
                     (t r)))))))

(defun ieee+ (a b) (and a b (ieee-integer (+ a b))))
(defun ieee* (a b) (and a b (ieee-integer (* a b))))

(defun make-day (year month date)
  "MakeDay of integers (NIL: not finite): a day number or NIL."
  (and year month date
       (let ((ym (+ year (floor month 12)))
             (mn (mod month 12)))
         (and (<= -1000000 ym 1000000)
              (ieee+ (ieee+ (days-from-civil ym (1+ mn) 1) date) -1)))))

(defun make-time (hour min sec ms)
  (ieee+ (ieee+ (ieee+ (ieee* hour 3600000) (ieee* min 60000)) (ieee* sec 1000)) ms))

(defun make-date (day time)
  (ieee+ (ieee* day +ms-per-day+) time))

(defun make-full-year (number)
  "MakeFullYear of the number NUMBER: an integer or NIL."
  (let ((y (date-arg number)))
    (cond ((null y) nil)
          ((<= 0 y 99) (+ 1900 y))
          (t y))))

;;; ---- Date objects

(defun time-value-number (tv)
  "The JavaScript number of the time value TV."
  (if tv (float tv 1d0) +nan+))

(defun date-value (this)
  "thisTimeValue: an integer or NIL."
  (unless (js-date-p this)
    (throw-type-error "this is not a Date object."))
  (let ((x (date-time this)))
    (cond ((integerp x) x)
          ((finite-p x) (values (truncate x)))
          (t nil))))

(defun set-date-value (date tv)
  (setf (date-time date) (time-value-number tv)))

(defun make-date-object (tv &optional (proto (intrinsic :date)))
  "A new Date object with the time value TV (an integer or NIL)."
  (make-js-date :shape (root-shape proto) :slots +no-slots+
                :time (time-value-number (time-clip tv))))

;;; ---- formatting

(defvar *date-day-names* #("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
(defvar *date-month-names*
  #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(defun pad-integer (n width)
  "The decimal digits of the non-negative integer N, zero-padded to WIDTH."
  (let* ((digits (format nil "~D" n))
         (len (length digits)))
    (if (>= len width)
        (coerce digits 'simple-string)
        (let ((s (make-string width :initial-element #\0)))
          (replace s digits :start1 (- width len))
          s))))

(defun strcat (&rest strings)
  (let* ((n (let ((n 0)) (dolist (s strings n) (incf n (length s)))))
         (out (make-string n))
         (pos 0))
    (dolist (s strings out)
      (replace out s :start1 pos)
      (incf pos (length s)))))

(defun date-year-string (year)
  (if (>= year 0)
      (pad-integer year 4)
      (strcat "-" (pad-integer (- year) 4))))

(defun date-string-date (local)
  "Tue Nov 15 1994"
  (multiple-value-bind (y mo d h mi s ms wd) (date-fields local)
    (declare (ignore h mi s ms))
    (strcat (svref *date-day-names* wd) " " (svref *date-month-names* mo) " "
            (pad-integer d 2) " " (date-year-string y))))

(defun date-string-time (local tv)
  "08:12:31 GMT+0900 (Japan Standard Time)"
  (multiple-value-bind (y mo d h mi s) (date-fields local)
    (declare (ignore y mo d))
    (multiple-value-bind (offset name) (time-zone-at tv)
      (multiple-value-bind (oh om) (floor (abs offset) 60)
        (strcat (pad-integer h 2) ":" (pad-integer mi 2) ":" (pad-integer s 2)
                " GMT" (if (< offset 0) "-" "+") (pad-integer oh 2) (pad-integer om 2)
                " (" name ")")))))

(defun date-to-string (tv)
  (if (null tv)
      "Invalid Date"
      (let ((local (local-time tv)))
        (strcat (date-string-date local) " " (date-string-time local tv)))))

(defun date-to-utc-string (tv)
  (if (null tv)
      "Invalid Date"
      (multiple-value-bind (y mo d h mi s ms wd) (date-fields tv)
        (declare (ignore ms))
        (strcat (svref *date-day-names* wd) ", " (pad-integer d 2) " "
                (svref *date-month-names* mo) " " (date-year-string y) " "
                (pad-integer h 2) ":" (pad-integer mi 2) ":" (pad-integer s 2) " GMT"))))

(defun date-to-iso-string (tv)
  (multiple-value-bind (y mo d h mi s ms) (date-fields tv)
    (strcat (cond ((<= 0 y 9999) (pad-integer y 4))
                  ((< y 0) (strcat "-" (pad-integer (- y) 6)))
                  (t (strcat "+" (pad-integer y 6))))
            "-" (pad-integer (1+ mo) 2) "-" (pad-integer d 2)
            "T" (pad-integer h 2) ":" (pad-integer mi 2) ":" (pad-integer s 2)
            "." (pad-integer ms 3) "Z")))

;;; ---- parsing

(defun parse-iso-date (s)
  "The time value of the string S in the date-time format of ECMAScript
 (with the liberties V8 takes), NIL when it is such a string with a field
out of range, :FAIL when it is not in the format."
  (let ((i 0) (n (length s)))
    (labels ((digits (count)
               ;; COUNT digits at I, or :FAIL
               (if (> (+ i count) n)
                   (return-from parse-iso-date :fail)
                   (let ((v 0))
                     (dotimes (k count)
                       (let ((d (- (char-code (char s (+ i k))) 48)))
                         (unless (<= 0 d 9) (return-from parse-iso-date :fail))
                         (setf v (+ (* v 10) d))))
                     (incf i count)
                     v)))
             (at (char)
               (and (< i n) (char= (char s i) char)))
             (digit-p ()
               (and (< i n) (char<= #\0 (char s i) #\9))))
      (let ((year 0) (month 1) (day 1) (hour 0) (min 0) (sec 0) (ms 0)
            (offset nil) (time-p nil))
        (cond ((or (at #\+) (at #\-))
               (let ((negative (at #\-)))
                 (incf i)
                 (setf year (digits 6))
                 (when negative
                   (when (= year 0) (return-from parse-iso-date nil))
                   (setf year (- year)))))
              (t (setf year (digits 4))))
        (when (at #\-)
          (incf i)
          (setf month (digits 2))
          (when (at #\-)
            (incf i)
            (setf day (digits 2))))
        (when (or (at #\T) (at #\t))
          (incf i)
          (setf time-p t)
          (setf hour (digits 2))
          (unless (at #\:) (return-from parse-iso-date :fail))
          (incf i)
          (setf min (digits 2))
          (when (at #\:)
            (incf i)
            (setf sec (digits 2))
            (when (or (at #\.) (at #\,))
              (incf i)
              (unless (digit-p) (return-from parse-iso-date :fail))
              (let ((scale 100))
                (loop while (digit-p)
                      do (incf ms (* scale (- (char-code (char s i)) 48)))
                         (setf scale (floor scale 10))
                         (incf i)))))
          (cond ((or (at #\Z) (at #\z)) (incf i) (setf offset 0))
                ((or (at #\+) (at #\-))
                 (let ((sign (if (at #\-) -1 1)))
                   (incf i)
                   (let ((oh (digits 2)))
                     (unless (at #\:) (return-from parse-iso-date :fail))
                     (incf i)
                     (let ((om (digits 2)))
                       (when (or (> oh 23) (> om 59)) (return-from parse-iso-date nil))
                       (setf offset (* sign (+ (* oh 60) om)))))))))
        (unless (= i n) (return-from parse-iso-date :fail))
        (cond ((not (and (<= 1 month 12) (<= 1 day 31)
                         (<= min 59) (<= sec 59)
                         (or (<= hour 23) (and (= hour 24) (= min 0) (= sec 0) (= ms 0)))))
               nil)
              (t
               (let ((local (make-date (make-day year (1- month) day)
                                       (make-time hour min sec ms))))
                 (time-clip (cond (offset (- local (* offset 60000)))
                                  (time-p (utc-from-local local))
                                  (t local))))))))))

(defvar *date-parse-months*
  '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))
(defvar *date-parse-zones*
  '(("z" . 0) ("ut" . 0) ("utc" . 0) ("gmt" . 0)
    ("est" . -300) ("edt" . -240) ("cst" . -360) ("cdt" . -300)
    ("mst" . -420) ("mdt" . -360) ("pst" . -480) ("pdt" . -420) ("jst" . 540)))

(defun date-tokenize (s)
  "The tokens of the date string S: (:number value digits), (:word string),
or a character."
  (let ((tokens '()) (i 0) (n (length s)))
    (loop
      (when (>= i n) (return (nreverse tokens)))
      (let* ((c (char s i)) (code (char-code c)))
        (cond ((or (<= code 32) (char= c #\,) (= code #xA0) (= code #x202F)) (incf i))
              ((char= c #\()
               (let ((depth 0))
                 (loop
                   (when (>= i n) (return))
                   (let ((ch (char s i)))
                     (incf i)
                     (cond ((char= ch #\() (incf depth))
                           ((char= ch #\)) (decf depth) (when (= depth 0) (return))))))))
              ((<= 48 code 57)
               (let ((start i) (v 0))
                 (loop while (and (< i n) (char<= #\0 (char s i) #\9))
                       do (when (< v 100000000000000000000)
                            (setf v (+ (* v 10) (- (char-code (char s i)) 48))))
                          (incf i))
                 (push (list :number v (- i start)) tokens)))
              ((or (<= 65 code 90) (<= 97 code 122))
               (let ((start i))
                 (loop while (and (< i n)
                                  (let ((k (char-code (char s i))))
                                    (or (<= 65 k 90) (<= 97 k 122))))
                       do (incf i))
                 (let ((w (subseq s start i)))
                   (dotimes (k (length w))
                     (let ((kc (char-code (char w k))))
                       (when (<= 65 kc 90) (setf (char w k) (code-char (+ kc 32))))))
                   (cond ((and (string= w "t") (> start 0) (< i n)
                               (char<= #\0 (char s (1- start)) #\9) (char<= #\0 (char s i) #\9))
                          ;; the T between a date and a time
                          (push :t tokens))
                         (t
                          (when (and (< i n) (char= (char s i) #\.)) (incf i)) ; "Jan."
                          (push (list :word w) tokens))))))
              ((and (char= c #\-) (or (= i 0) (<= (char-code (char s (1- i))) 32)))
               ;; a minus sign that does not follow a number or a word directly
               (incf i)
               (push (if (and (< i n) (char<= #\0 (char s i) #\9)) :minus #\!) tokens))
              (t (push c tokens) (incf i)))))))

(defun parse-legacy-date (s)
  "The time value of the date string S in one of the formats that are not
the standard one (as V8 reads them), or NIL."
  (let ((tokens (date-tokenize s))
        (numbers '())                   ; the numbers of the date: (value . digits)
        (month nil) (hour nil) (min 0) (sec 0) (ms 0)
        (zone nil) (pm nil) (am nil) (any-number nil) (iso-like nil))
    (flet ((number-p (tok) (and (consp tok) (eq (first tok) :number)))
           (word-p (tok) (and (consp tok) (eq (first tok) :word))))
      (loop
        (when (null tokens) (return))
        (let ((tok (pop tokens)))
          (cond
            ((number-p tok)
             (setf any-number t)
             (cond ((eql (first tokens) #\:)
                    ;; a time
                    (when hour (return-from parse-legacy-date nil))
                    (pop tokens)
                    (setf hour (second tok))
                    (unless (number-p (first tokens)) (return-from parse-legacy-date nil))
                    (setf min (second (pop tokens)))
                    (when (eql (first tokens) #\:)
                      (pop tokens)
                      (unless (number-p (first tokens)) (return-from parse-legacy-date nil))
                      (setf sec (second (pop tokens)))
                      (when (and (eql (first tokens) #\.) (number-p (second tokens)))
                        (pop tokens)
                        (let* ((f (pop tokens)) (v (second f)) (len (third f)))
                          (setf ms (cond ((= len 3) v)
                                         ((< len 3) (* v (expt 10 (- 3 len))))
                                         (t (floor v (expt 10 (- len 3))))))))))
                   (t (push (cons (second tok) (third tok)) numbers))))
            ((word-p tok)
             (let* ((w (second tok))
                    (len (length w))
                    (m (and (>= len 3)
                            (position (subseq w 0 3) *date-parse-months* :test #'string=)))
                    (z (assoc w *date-parse-zones* :test #'string=)))
               (cond ((string= w "am") (setf am t))
                     ((string= w "pm") (setf pm t))
                     (z (setf zone (cdr z)))
                     (m (when month (return-from parse-legacy-date nil))
                        (setf month (1+ m)))
                     ((and (>= len 3)
                           (member (subseq w 0 3) '("sun" "mon" "tue" "wed" "thu" "fri" "sat")
                                   :test #'string=)))
                     (any-number (return-from parse-legacy-date nil))
                     (t nil))))         ; garbage before the first number
            ((eq tok :t) (setf iso-like t))
            ((and (or (eql tok #\+) (eql tok #\-) (eq tok :minus))
                  (or hour zone)
                  (number-p (first tokens)))
             ;; a zone offset: +hh, +hhmm or +hh:mm
             (let* ((sign (if (eql tok #\+) 1 -1))
                    (num (pop tokens))
                    (v (second num)) (len (third num)))
               (cond ((and (eql (first tokens) #\:) (number-p (second tokens)))
                      (pop tokens)
                      (setf zone (* sign (+ (* v 60) (second (pop tokens))))))
                     ((<= len 2)
                      (when iso-like (return-from parse-legacy-date nil))
                      (setf zone (* sign v 60)))
                     (t (setf zone (* sign (+ (* 60 (floor v 100)) (mod v 100))))))))
            ((member tok '(#\- #\/ #\.))
             (unless (or any-number month) (return-from parse-legacy-date nil)))
            (t (return-from parse-legacy-date nil)))))
      (setf numbers (nreverse numbers))
      (let ((year nil) (day nil))
        (flet ((year-like (x) (or (> (car x) 31) (>= (cdr x) 3)))
               (full-year (x)
                 (let ((v (car x)))
                   (cond ((and (< v 50) (<= (cdr x) 2)) (+ 2000 v))
                         ((and (< v 100) (<= (cdr x) 2)) (+ 1900 v))
                         (t v)))))
          (cond (month
                 (case (length numbers)
                   (1 (let ((a (first numbers)))
                        (if (year-like a)
                            (setf year (full-year a) day 1)
                            (setf day (car a) year 2001))))
                   (2 (destructuring-bind (a b) numbers
                        (if (year-like a)
                            (setf year (full-year a) day (car b))
                            (setf day (car a) year (full-year b)))))
                   (t (return-from parse-legacy-date nil))))
                (t
                 (case (length numbers)
                   (1 (let* ((a (first numbers)) (v (car a)))
                        (cond ((and (<= 1 v 12) (<= (cdr a) 2)) (setf month v day 1 year 2001))
                              ((and (<= 13 v 31) (<= (cdr a) 2)) (return-from parse-legacy-date nil))
                              (t (setf year (full-year a) month 1 day 1)))))
                   (2 (destructuring-bind (a b) numbers
                        (if (year-like a)
                            (setf year (full-year a) month (car b) day 1)
                            (setf month (car a) day (car b) year 2001))))
                   (3 (destructuring-bind (a b c) numbers
                        (if (year-like a)
                            (setf year (full-year a) month (car b) day (car c))
                            (setf month (car a) day (car b) year (full-year c)))))
                   (t (return-from parse-legacy-date nil))))))
        (when (or am pm)
          (unless (and hour (<= 0 hour 12)) (return-from parse-legacy-date nil))
          (setf hour (+ (mod hour 12) (if pm 12 0))))
        (unless hour (setf hour 0))
        (unless (and (<= 1 month 12) (<= 1 day 31)
                     (<= min 59) (<= sec 59)
                     (or (<= hour 23) (and (= hour 24) (= min 0) (= sec 0) (= ms 0))))
          (return-from parse-legacy-date nil))
        (let ((local (make-date (make-day year (1- month) day)
                                (make-time hour min sec ms))))
          (time-clip (if zone
                         (- local (* zone 60000))
                         (utc-from-local local))))))))

(defun parse-date-string (string)
  "Date.parse: an integer time value or NIL."
  (let* ((s string)
         (iso (if (= (length s) 0) nil (parse-iso-date s))))
    (cond ((eq iso :fail) (if (find-if (lambda (c) (char<= #\0 c #\9)) s)
                              (parse-legacy-date s)
                              nil))
          (t iso))))

;;; ---- setters

(defun date-set-time-fields (this local first argc a0 a1 a2 a3)
  "setHours and the like: the arguments replace the fields of the time
within the day from the FIRST (0: hours ... 3: milliseconds)."
  (let* ((tv (date-value this))
         (count (max 1 (min argc (- 4 first))))
         (n0 (to-number a0))
         (n1 (if (> count 1) (to-number a1) nil))
         (n2 (if (> count 2) (to-number a2) nil))
         (n3 (if (> count 3) (to-number a3) nil)))
    (if (null tv)
        +nan+
        (let ((local-tv (if local (local-time tv) tv)))
          (multiple-value-bind (day rem) (floor local-tv +ms-per-day+)
            (let ((fields (vector (floor rem 3600000) (mod (floor rem 60000) 60)
                                  (mod (floor rem 1000) 60) (mod rem 1000))))
              (setf (svref fields first) (date-arg n0))
              (when n1 (setf (svref fields (+ first 1)) (date-arg n1)))
              (when n2 (setf (svref fields (+ first 2)) (date-arg n2)))
              (when n3 (setf (svref fields (+ first 3)) (date-arg n3)))
              (let* ((date (make-date day (make-time (svref fields 0) (svref fields 1)
                                                     (svref fields 2) (svref fields 3))))
                     (u (time-clip (if local (utc-from-local date) date))))
                (set-date-value this u))))))))

(defun date-set-date-fields (this local first argc a0 a1 a2)
  "setFullYear, setMonth, setDate: the arguments replace the year, month
and day from the FIRST (0: year, 1: month, 2: day)."
  (let* ((tv (date-value this))
         (count (max 1 (min argc (- 3 first))))
         (n0 (to-number a0))
         (n1 (if (> count 1) (to-number a1) nil))
         (n2 (if (> count 2) (to-number a2) nil)))
    (if (and (null tv) (/= first 0))
        +nan+
        (let ((local-tv (cond ((null tv) 0)
                              (local (local-time tv))
                              (t tv))))
          (multiple-value-bind (day rem) (floor local-tv +ms-per-day+)
            (multiple-value-bind (y m d) (civil-from-days day)
              (let ((fields (vector y (1- m) d)))
                (setf (svref fields first) (date-arg n0))
                (when n1 (setf (svref fields (+ first 1)) (date-arg n1)))
                (when n2 (setf (svref fields (+ first 2)) (date-arg n2)))
                (let* ((date (make-date (make-day (svref fields 0) (svref fields 1)
                                                  (svref fields 2))
                                        rem))
                       (u (time-clip (if local (utc-from-local date) date))))
                  (set-date-value this u)))))))))

(defun date-from-components (args utc)
  "The time value of the arguments (year, month, ...) of the constructor
 (local time) or of Date.UTC."
  (let ((n (length args))
        (numbers (make-array 7 :initial-element nil)))
    (dotimes (i (min n 7))
      (setf (svref numbers i) (to-number (svref args i))))
    (flet ((arg (i default)
             (if (svref numbers i) (date-arg (svref numbers i)) default)))
      (let* ((year (if (svref numbers 0) (make-full-year (svref numbers 0)) nil))
             (date (make-date (make-day year (arg 1 0) (arg 2 1))
                              (make-time (arg 3 0) (arg 4 0) (arg 5 0) (arg 6 0)))))
        (time-clip (if utc date (utc-from-local date)))))))

;;; ---- the Date constructor and prototype

(define-realm-initializer init-date (realm)
  (let* ((proto (make-object))
         (ctor (make-native-constructor
                "Date" 7
                (native (new-target value &args args &argc argc &fn fn)
                  (if (eq new-target :undefined)
                      (date-to-string (current-time-value))
                      (let ((tv (cond ((= argc 0) (current-time-value))
                                      ((= argc 1)
                                       (if (js-date-p value)
                                           (date-value value)
                                           (let ((v (to-primitive value)))
                                             (if (js-string-p v)
                                                 (parse-date-string (flat v))
                                                 (date-arg (to-number v))))))
                                      (t (date-from-components args nil)))))
                        (make-date-object
                         tv (if (eq new-target fn)
                                proto
                                (get-prototype-from-constructor new-target :date))))))
                proto)))
    (setf (intrinsic :date realm) proto
          (intrinsic :date-constructor realm) ctor)
    (defglobal "Date" ctor)
    (defnative ctor "now" 0 (this)
      (time-value-number (current-time-value)))
    (defnative ctor "parse" 1 (this string)
      (time-value-number (parse-date-string (to-string string))))
    (defnative ctor "UTC" 7 (this &args args)
      (time-value-number (date-from-components args t)))

    ;; ---- getters
    (macrolet ((getter (name local (&rest vars) form)
                 `(defnative proto ,name 0 (this)
                    (let ((tv (date-value this)))
                      (if (null tv)
                          +nan+
                          (multiple-value-bind (year month date hours minutes seconds ms day)
                              (date-fields ,(if local '(local-time tv) 'tv))
                            (declare (ignorable year month date hours minutes seconds ms day))
                            ,@vars
                            ,form))))))
      (getter "getFullYear" t () year)
      (getter "getUTCFullYear" nil () year)
      (getter "getMonth" t () month)
      (getter "getUTCMonth" nil () month)
      (getter "getDate" t () date)
      (getter "getUTCDate" nil () date)
      (getter "getDay" t () day)
      (getter "getUTCDay" nil () day)
      (getter "getHours" t () hours)
      (getter "getUTCHours" nil () hours)
      (getter "getMinutes" t () minutes)
      (getter "getUTCMinutes" nil () minutes)
      (getter "getSeconds" t () seconds)
      (getter "getUTCSeconds" nil () seconds)
      (getter "getMilliseconds" t () ms)
      (getter "getUTCMilliseconds" nil () ms)
      (getter "getYear" t () (- year 1900)))
    (flet ((time-of (this) (time-value-number (date-value this))))
      (defnative proto "getTime" 0 (this) (time-of this))
      (defnative proto "valueOf" 0 (this) (time-of this)))
    (defnative proto "getTimezoneOffset" 0 (this)
      (let ((tv (date-value this)))
        (if tv
            (let ((offset (time-zone-at tv)))
              (if (= offset 0) 0 (- offset)))
            +nan+)))

    ;; ---- setters
    (defnative proto "setTime" 1 (this time)
      (date-value this)
      (let ((n (to-number time)))
        (set-date-value this (time-clip (date-arg n)))))
    (macrolet ((time-setter (name local first length)
                 `(defnative proto ,name ,length (this a0 a1 a2 a3 &argc argc)
                    (date-set-time-fields this ,local ,first argc a0 a1 a2 a3)))
               (date-setter (name local first length)
                 `(defnative proto ,name ,length (this a0 a1 a2 &argc argc)
                    (date-set-date-fields this ,local ,first argc a0 a1 a2))))
      (time-setter "setMilliseconds" t 3 1)
      (time-setter "setUTCMilliseconds" nil 3 1)
      (time-setter "setSeconds" t 2 2)
      (time-setter "setUTCSeconds" nil 2 2)
      (time-setter "setMinutes" t 1 3)
      (time-setter "setUTCMinutes" nil 1 3)
      (time-setter "setHours" t 0 4)
      (time-setter "setUTCHours" nil 0 4)
      (date-setter "setDate" t 2 1)
      (date-setter "setUTCDate" nil 2 1)
      (date-setter "setMonth" t 1 2)
      (date-setter "setUTCMonth" nil 1 2)
      (date-setter "setFullYear" t 0 3)
      (date-setter "setUTCFullYear" nil 0 3))
    (defnative proto "setYear" 1 (this year)
      (let* ((tv (date-value this))
             (y (to-number year))
             (local (if tv (local-time tv) 0))
             (yyyy (make-full-year y)))
        (multiple-value-bind (day rem) (floor local +ms-per-day+)
          (multiple-value-bind (cy m d) (civil-from-days day)
            (declare (ignore cy))
            (set-date-value
             this (time-clip (utc-from-local (make-date (make-day yyyy (1- m) d) rem))))))))

    ;; ---- conversions to strings
    (defnative proto "toString" 0 (this)
      (date-to-string (date-value this)))
    (defnative proto "toDateString" 0 (this)
      (let ((tv (date-value this)))
        (if tv (date-string-date (local-time tv)) "Invalid Date")))
    (defnative proto "toTimeString" 0 (this)
      (let ((tv (date-value this)))
        (if tv (date-string-time (local-time tv) tv) "Invalid Date")))
    (let ((f (defnative proto "toUTCString" 0 (this)
               (date-to-utc-string (date-value this)))))
      (put proto "toGMTString" f))
    (defnative proto "toISOString" 0 (this)
      (let ((tv (date-value this)))
        (unless tv (throw-range-error "Invalid time value"))
        (date-to-iso-string tv)))
    (defnative proto "toJSON" 1 (this key)
      (let* ((o (to-object this))
             (tv (to-primitive o :number)))
        (if (and (numberp tv) (not (finite-p tv)))
            :null
            (let ((f (js-get o (key "toISOString"))))
              (call0 f o)))))
    (defnative proto "toLocaleString" 0 (this locales options)
      (let ((tv (date-value this)))
        (if tv (intl-format-date (time-value-number tv) locales options :any) "Invalid Date")))
    (defnative proto "toLocaleDateString" 0 (this locales options)
      (let ((tv (date-value this)))
        (if tv (intl-format-date (time-value-number tv) locales options :date) "Invalid Date")))
    (defnative proto "toLocaleTimeString" 0 (this locales options)
      (let ((tv (date-value this)))
        (if tv (intl-format-date (time-value-number tv) locales options :time) "Invalid Date")))
    (put proto *symbol-to-primitive*
         (make-native-function
          *symbol-to-primitive* 1
          (native (this hint)
            (unless (js-object-p this)
              (throw-type-error "Date.prototype[Symbol.toPrimitive] called on a non-object"))
            (let ((h (if (js-string-p hint) (flat hint) "")))
              (cond ((or (string= h "string") (string= h "default"))
                     (ordinary-to-primitive this :string))
                    ((string= h "number") (ordinary-to-primitive this :number))
                    (t (throw-type-error "Invalid hint: ~A" (display hint)))))))
         +attr-configurable+)))
