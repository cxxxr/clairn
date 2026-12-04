;;;; Built-ins: Intl.
;;;;
;;;; A small Intl: no CLDR, two languages.  A locale whose language is "en"
;;;; gets the patterns of en-US, one whose language is "ja" those of ja-JP;
;;;; any other locale resolves to en-US.  The aim is that callers never
;;;; crash and that the common cases print what V8 prints.
;;;;
;;;; For the other built-ins:
;;;;   (intl-format-number number locales options)        Number/BigInt toLocaleString
;;;;   (intl-format-date time-value locales options kind) Date toLocale*String
;;;;   (locale-compare-strings a b &key numeric sensitivity)
;;;; The embedder sets *INTL-DEFAULT-LOCALE*.

(defpackage :clairn/js/builtins-intl
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:f64* #:finite-p #:infinite-p #:minus-zero-p #:nan-p)
  (:import-from :clairn/js/unicode #:code-info #:ensure-unicode-tables #:js-string-downcase
                #:js-string-normalize #:surrogate-code-p)
  (:import-from :clairn/js/numconv #:integer-to-double #:number-to-js-string)
  (:import-from :clairn/js/types #:*realm* #:*symbol-iterator* #:*symbol-to-string-tag*
                #:+attr-configurable+ #:+no-slots+ #:code #:date-time #:intern-key #:intrinsic
                #:js-bigint-p #:js-bigint-value #:js-date-p #:js-object #:js-object-p #:js-string-p
                #:js-wrapper-p #:key #:realm #:realm-bigint-prototype #:realm-iterator-prototype
                #:realm-number-prototype #:realm-object-shape #:realm-string-prototype
                #:wrapper-value)
  (:import-from :clairn/js/shapes #:get-slot-value #:make-array-from-list #:make-object #:put
                #:root-shape)
  (:import-from :clairn/js/objects #:create-data-property #:js-get #:js-has-property)
  (:import-from :clairn/js/convert #:display #:flat #:integer-to-js-string #:js-string-compare
                #:js-string= #:length-of #:to-integer-or-infinity #:to-number #:to-object
                #:to-primitive #:to-string #:truthy)
  (:import-from :clairn/js/function #:&fn #:defgetter #:defnative #:get-prototype-from-constructor
                #:make-native-constructor #:make-native-function #:native #:throw-range-error
                #:throw-type-error)
  (:import-from :clairn/js/iteration #:do-iterator #:make-iter-result)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/builtins-date #:current-time-value #:date-fields
                #:default-time-zone-name #:intl-format-date #:pad-integer #:strcat #:time-clip
                #:time-value-number #:time-zone-at)
  (:export #:*intl-date-format-cache* #:*intl-number-format-cache*))
(in-package :clairn/js/builtins-intl)

(defvar *intl-default-locale* "en-US" "The default locale (a canonical language tag).")

(defstruct (js-intl (:include js-object) (:conc-name intl-))
  "Every object of Intl with internal slots."
  (kind nil)                            ; :date-time-format :number-format ...
  (locale "en-US")
  (lang :en)                            ; :en or :ja
  (opts nil)                            ; a plist: the resolved options
  (bound nil))                          ; the bound format / compare function

;;; ---- small helpers

(defun intl-lower (s)
  (map 'simple-string (lambda (c) (if (char<= #\A c #\Z) (code-char (+ (char-code c) 32)) c)) s))
(defun intl-upper (s)
  (map 'simple-string (lambda (c) (if (char<= #\a c #\z) (code-char (- (char-code c) 32)) c)) s))
(defun intl-alpha-p (s)
  (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z))) s))
(defun intl-digits-p (s)
  (every (lambda (c) (char<= #\0 c #\9)) s))
(defun intl-alnum-p (s)
  (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9))) s))

(defun intl-split (string char)
  (let ((parts '()) (start 0))
    (loop
      (let ((p (position char string :start start)))
        (push (subseq string start p) parts)
        (if p (setf start (1+ p)) (return (nreverse parts)))))))

(defun intl-join (strings separator)
  (let ((out '()) (first t))
    (dolist (s strings)
      (unless first (push separator out))
      (setf first nil)
      (push s out))
    (apply #'strcat (nreverse out))))

(defun intl-string (x)
  "A simple string of characters for the Lisp string X."
  (coerce x 'simple-string))

(defun intl-object (&rest plist)
  "A plain object with the properties NAME VALUE ... (a value of '%SKIP
leaves the property out)."
  (let ((o (make-object)))
    (loop for (name value) on plist by #'cddr
          do (unless (eq value '%skip)
               (create-data-property o (intern-key name) value)))
    o))

(defun intl-parts-array (parts)
  "The Array of { type, value } objects for PARTS: a list of (type . value)
or (type value extra-name extra-value)."
  (make-array-from-list
   (mapcar (lambda (p)
             (if (listp (cdr p))
                 (intl-object "type" (first p) "value" (second p) (third p) (fourth p))
                 (intl-object "type" (car p) "value" (cdr p))))
           parts)))

(defun intl-parts-string (parts)
  (apply #'strcat (mapcar (lambda (p) (if (listp (cdr p)) (second p) (cdr p))) parts)))

(defun intl-merge-literals (parts)
  "PARTS with the adjacent literals joined and the empty ones dropped."
  (let ((out '()))
    (dolist (p parts (nreverse out))
      (cond ((and (stringp (cdr p)) (= (length (cdr p)) 0)))
            ((and out (stringp (cdr p)) (equal (car p) "literal") (equal (car (first out)) "literal")
                  (stringp (cdr (first out))))
             (setf (first out) (cons "literal" (strcat (cdr (first out)) (cdr p)))))
            (t (push p out))))))

;;; ---- options

(defun intl-options (options)
  "The options object, or NIL when there is none."
  (cond ((eq options :undefined) nil)
        ((eq options :null) (throw-type-error "Cannot convert undefined or null to object"))
        (t (to-object options))))

(defun intl-option (options name &optional allowed default)
  "GetOption for a string: the value of the option NAME, which must be one
of ALLOWED when that is given."
  (let ((v (if options (js-get options (intern-key name)) :undefined)))
    (if (eq v :undefined)
        default
        (let ((s (to-string v)))
          (when (and allowed (not (member s allowed :test #'string=)))
            (throw-range-error "Value ~A out of range for Intl options property ~A" s name))
          s))))

(defun intl-boolean-option (options name &optional (default :undefined))
  (let ((v (if options (js-get options (intern-key name)) :undefined)))
    (if (eq v :undefined) default (truthy v))))

(defun intl-number-option (options name min max default)
  (let ((v (if options (js-get options (intern-key name)) :undefined)))
    (if (eq v :undefined)
        default
        (let ((n (to-number v)))
          (when (or (nan-p n) (< n min) (> n max))
            (throw-range-error "~A value is out of range." name))
          (values (floor n))))))

;;; ---- locales

(defun intl-parse-tag (tag)
  "The parts of the language tag TAG as a plist (:language :script :region
:variants :extensions), or a RangeError.  EXTENSIONS is the list of the
subtags from the first singleton on."
  (let ((parts (intl-split tag #\-)))
    (flet ((bad () (throw-range-error "Incorrect locale information provided")))
      (when (some (lambda (p) (or (= (length p) 0) (> (length p) 8) (not (intl-alnum-p p)))) parts)
        (bad))
      (let ((language (first parts)) (script nil) (region nil) (variants '()) (extensions '())
            (stage 0))
        (unless (and (intl-alpha-p language)
                     (or (<= 2 (length language) 3) (<= 5 (length language) 8)))
          (bad))
        (loop for rest on (rest parts)
              do (let* ((p (first rest)) (n (length p)))
                   (cond ((= n 1)
                          (when (null (rest rest)) (bad))
                          (setf extensions (mapcar #'intl-lower rest))
                          (return))
                         ((and (= n 4) (intl-alpha-p p) (< stage 1))
                          (setf stage 1
                                script (strcat (intl-upper (subseq p 0 1)) (intl-lower (subseq p 1)))))
                         ((and (< stage 2)
                               (or (and (= n 2) (intl-alpha-p p)) (and (= n 3) (intl-digits-p p))))
                          (setf stage 2 region (intl-upper p)))
                         ((or (>= n 5) (and (= n 4) (char<= #\0 (char p 0) #\9)))
                          (setf stage 3)
                          (when (member (intl-lower p) variants :test #'string=) (bad))
                          (push (intl-lower p) variants))
                         (t (bad)))))
        (list :language (intl-lower language) :script script :region region
              :variants (nreverse variants) :extensions extensions)))))

(defun intl-tag-string (parsed &optional (extensions t))
  (intl-join (append (list (getf parsed :language))
                     (and (getf parsed :script) (list (getf parsed :script)))
                     (and (getf parsed :region) (list (getf parsed :region)))
                     (getf parsed :variants)
                     (and extensions (getf parsed :extensions)))
             "-"))

(defun intl-canonicalize-tag (tag)
  (intl-tag-string (intl-parse-tag tag)))

(defun intl-canonicalize-locale-list (locales)
  "CanonicalizeLocaleList: a list of canonical tags."
  (cond ((eq locales :undefined) '())
        ((js-string-p locales) (list (intl-canonicalize-tag (flat locales))))
        ((and (js-intl-p locales) (eq (intl-kind locales) :locale))
         (list (intl-locale-string locales)))
        (t
         (let* ((o (to-object locales))
                (len (length-of o))
                (seen '()))
           (dotimes (k len)
             (when (js-has-property o k)
               (let ((v (js-get o k)))
                 (unless (or (js-string-p v) (js-object-p v))
                   (throw-type-error "Language ID should be string or object."))
                 (let ((tag (if (and (js-intl-p v) (eq (intl-kind v) :locale))
                                (intl-locale-string v)
                                (intl-canonicalize-tag (to-string v)))))
                   (unless (member tag seen :test #'string=) (push tag seen))))))
           (nreverse seen)))))

(defun intl-tag-lang (tag)
  "The supported language of TAG: :en, :ja or NIL."
  (let ((language (subseq tag 0 (or (position #\- tag) (length tag)))))
    (cond ((string= language "en") :en)
          ((string= language "ja") :ja)
          (t nil))))

(defun intl-resolve-locale (locales)
  "Two values: the resolved locale (a tag without extensions) and its
language, for the requested LOCALES (a JavaScript value)."
  (dolist (tag (intl-canonicalize-locale-list locales)
               (let ((default *intl-default-locale*))
                 (if (intl-tag-lang default)
                     (values default (intl-tag-lang default))
                     (values "en-US" :en))))
    (let ((lang (intl-tag-lang tag)))
      (when lang
        (return (values (intl-tag-string (intl-parse-tag tag) nil) lang))))))

(defun intl-supported-locales (locales options)
  (let ((opts (intl-options options)))
    (intl-option opts "localeMatcher" '("lookup" "best fit") "best fit"))
  (make-array-from-list
   (remove-if-not #'intl-tag-lang (intl-canonicalize-locale-list locales))))

(defun intl-this (this kind name)
  (unless (and (js-intl-p this) (eq (intl-kind this) kind))
    (throw-type-error "Method Intl.~A called on incompatible receiver" name))
  this)

;;; ---- Intl.DateTimeFormat

(defvar *intl-fixed-zones*
  '(("UTC" . 0) ("GMT" . 0) ("Etc/UTC" . 0) ("Etc/GMT" . 0) ("Asia/Tokyo" . 540)
    ("Asia/Seoul" . 540) ("Asia/Shanghai" . 480) ("Asia/Hong_Kong" . 480)
    ("Asia/Singapore" . 480) ("Asia/Taipei" . 480) ("Asia/Kolkata" . 330)
    ("Asia/Calcutta" . 330) ("Asia/Bangkok" . 420) ("Asia/Jakarta" . 420)
    ("Asia/Dubai" . 240))
  "The zones without daylight saving time that are known by name.")

(defun intl-resolve-time-zone (value)
  "Two values for the timeZone option VALUE (a string): :LOCAL or an
offset in minutes, and the identifier to report."
  (let* ((s (to-string value))
         (known (assoc s *intl-fixed-zones* :test #'string-equal)))
    (cond (known (values (cdr known) (if (member (car known) '("GMT" "Etc/UTC" "Etc/GMT")
                                                 :test #'string=)
                                         "UTC"
                                         (car known))))
          ;; +hh:mm, -hhmm, +hh
          ((and (>= (length s) 3) (member (char s 0) '(#\+ #\-))
                (intl-digits-p (remove #\: (subseq s 1)))
                (member (length (remove #\: (subseq s 1))) '(2 4)))
           (let* ((digits (remove #\: (subseq s 1)))
                  (h (parse-integer digits :end 2))
                  (m (if (= (length digits) 4) (parse-integer digits :start 2) 0)))
             (when (or (> h 23) (> m 59))
               (throw-range-error "Invalid time zone specified: ~A" s))
             (let ((offset (* (if (char= (char s 0) #\-) -1 1) (+ (* h 60) m))))
               (values offset (strcat (subseq s 0 1) (pad-integer h 2) ":" (pad-integer m 2))))))
          ((and (> (length s) 0)
                (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                                       (member c '(#\/ #\_ #\- #\+))))
                       s)
                (or (find #\/ s) (>= (length s) 3)))
           ;; a zone the engine has no data for: local time
           (values :local s))
          (t (throw-range-error "Invalid time zone specified: ~A" s)))))

(defun intl-init-date-time-format (dtf locales options required defaults)
  "CreateDateTimeFormat.  REQUIRED is :date, :time or :any; DEFAULTS :date,
:time or :all."
  (multiple-value-bind (locale lang) (intl-resolve-locale locales)
    (let ((opts (intl-options options))
          (o '()))
      (flet ((opt (key name allowed)
               (let ((v (intl-option opts name allowed)))
                 (when v (setf (getf o key) v))
                 v)))
        (intl-option opts "localeMatcher" '("lookup" "best fit"))
        (intl-option opts "calendar")
        (intl-option opts "numberingSystem")
        (let ((hour12 (intl-boolean-option opts "hour12"))
              (hour-cycle (intl-option opts "hourCycle" '("h11" "h12" "h23" "h24")))
              (time-zone (if opts (js-get opts (key "timeZone")) :undefined)))
          (if (eq time-zone :undefined)
              (setf (getf o :zone) :local)
              (multiple-value-bind (zone id) (intl-resolve-time-zone time-zone)
                (setf (getf o :zone) zone (getf o :zone-id) id)))
          (opt :weekday "weekday" '("narrow" "short" "long"))
          (opt :era "era" '("narrow" "short" "long"))
          (opt :year "year" '("2-digit" "numeric"))
          (opt :month "month" '("2-digit" "numeric" "narrow" "short" "long"))
          (opt :day "day" '("2-digit" "numeric"))
          (opt :day-period "dayPeriod" '("narrow" "short" "long"))
          (opt :hour "hour" '("2-digit" "numeric"))
          (opt :minute "minute" '("2-digit" "numeric"))
          (opt :second "second" '("2-digit" "numeric"))
          (let ((fsd (intl-number-option opts "fractionalSecondDigits" 1 3 nil)))
            (when fsd (setf (getf o :fsd) fsd)))
          (opt :tz-name "timeZoneName"
               '("short" "long" "shortOffset" "longOffset" "shortGeneric" "longGeneric"))
          (intl-option opts "formatMatcher" '("basic" "best fit"))
          (let ((date-style (opt :date-style "dateStyle" '("full" "long" "medium" "short")))
                (time-style (opt :time-style "timeStyle" '("full" "long" "medium" "short")))
                (explicit (or (getf o :weekday) (getf o :era) (getf o :year) (getf o :month)
                              (getf o :day) (getf o :day-period) (getf o :hour) (getf o :minute)
                              (getf o :second) (getf o :fsd) (getf o :tz-name))))
            (cond ((or date-style time-style)
                   (when explicit
                     (throw-type-error "Can't set option ~A when ~A is used"
                                       (cond ((getf o :weekday) "weekday") ((getf o :era) "era")
                                             ((getf o :year) "year") ((getf o :month) "month")
                                             ((getf o :day) "day") ((getf o :hour) "hour")
                                             ((getf o :minute) "minute") ((getf o :second) "second")
                                             (t "timeZoneName"))
                                       (if date-style "dateStyle" "timeStyle")))
                   (when (and (eq required :date) time-style)
                     (throw-type-error "Invalid option : timeStyle"))
                   (when (and (eq required :time) date-style)
                     (throw-type-error "Invalid option : dateStyle")))
                  (t
                   (let ((need t))
                     (when (and (member required '(:date :any))
                                (or (getf o :weekday) (getf o :year) (getf o :month) (getf o :day)))
                       (setf need nil))
                     (when (and (member required '(:time :any))
                                (or (getf o :day-period) (getf o :hour) (getf o :minute)
                                    (getf o :second) (getf o :fsd)))
                       (setf need nil))
                     (when need
                       (when (member defaults '(:date :all))
                         (setf (getf o :year) "numeric" (getf o :month) "numeric"
                               (getf o :day) "numeric"))
                       (when (member defaults '(:time :all))
                         (setf (getf o :hour) "numeric" (getf o :minute) "numeric"
                               (getf o :second) "numeric")))))))
          ;; the hour cycle
          (let ((cycle (cond ((eq hour12 t) (if (eq lang :ja) "h11" "h12"))
                             ((eq hour12 nil) "h23")
                             (hour-cycle hour-cycle)
                             ((eq lang :ja) "h23")
                             (t "h12"))))
            (setf (getf o :hour-cycle) cycle))))
      (setf (intl-kind dtf) :date-time-format
            (intl-locale dtf) locale
            (intl-lang dtf) lang
            (intl-opts dtf) o)
      dtf)))

(defvar *intl-en-months*
  #("January" "February" "March" "April" "May" "June" "July" "August" "September"
    "October" "November" "December"))
(defvar *intl-en-weekdays*
  #("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(defvar *intl-ja-weekdays* #("日" "月" "火" "水" "木" "金" "土"))

(defun intl-zone-name (lang offset name style)
  "The name of the zone at OFFSET minutes whose English name is NAME."
  (let ((long (member style '("long" "longGeneric") :test #'string=))
        (offset-style (member style '("shortOffset" "longOffset") :test #'string=)))
    (flet ((gmt (padded)
             (multiple-value-bind (h m) (floor (abs offset) 60)
               (if (and (= offset 0) (not padded))
                   "GMT"
                   (strcat "GMT" (if (< offset 0) "-" "+")
                           (if padded (pad-integer h 2) (integer-to-js-string h))
                           (if (or padded (/= m 0)) (strcat ":" (pad-integer m 2)) ""))))))
      (cond (offset-style (gmt (string= style "longOffset")))
            ((and (= offset 0) (string= name "Coordinated Universal Time"))
             (if long (if (eq lang :ja) "協定世界時" name) "UTC"))
            ((and (= offset 540) (string= name "Japan Standard Time"))
             (if (eq lang :ja)
                 (if long "日本標準時" "JST")
                 (if long name (gmt nil))))
            (long (if (and (> (length name) 3) (string= (subseq name 0 3) "GMT")) (gmt t) name))
            (t (gmt nil))))))

(defun intl-dtf-parts (dtf tv)
  "The parts of the time value TV (a number) formatted by DTF: a list of
 (type . value)."
  (let* ((tvi (time-clip (cond ((integerp tv) tv)
                               ((finite-p tv) (values (truncate tv)))
                               (t nil))))
         (o (intl-opts dtf))
         (lang (intl-lang dtf))
         (zone (getf o :zone))
         (offset 0) (zone-name ""))
    (unless tvi (throw-range-error "Invalid time value"))
    (if (eq zone :local)
        (multiple-value-setq (offset zone-name) (time-zone-at tvi))
        (setf offset zone zone-name (default-time-zone-name zone)))
    (multiple-value-bind (y mo d h mi s ms wd) (date-fields (+ tvi (* offset 60000)))
      (let ((parts '())
            (date-style (getf o :date-style))
            (time-style (getf o :time-style))
            (weekday (getf o :weekday)) (year (getf o :year)) (month (getf o :month))
            (day (getf o :day)) (hour (getf o :hour)) (minute (getf o :minute))
            (second (getf o :second)) (fsd (getf o :fsd)) (tz-name (getf o :tz-name))
            (cycle (getf o :hour-cycle))
            (kanji-time nil)
            (long-date nil))
        ;; the styles are sets of fields
        (when date-style
          (setf year "numeric" day "numeric")
          (cond ((string= date-style "full") (setf weekday "long" month "long" long-date t))
                ((string= date-style "long") (setf month "long" long-date t))
                ((string= date-style "medium")
                 (if (eq lang :ja) (setf month "2-digit" day "2-digit") (setf month "short")))
                (t (if (eq lang :ja)
                       (setf month "2-digit" day "2-digit")
                       (setf month "numeric" year "2-digit")))))
        (when time-style
          (setf hour "numeric" minute "2-digit")
          (unless (string= time-style "short") (setf second "2-digit"))
          (cond ((string= time-style "full")
                 (setf tz-name "long")
                 (when (eq lang :ja) (setf kanji-time t)))
                ((string= time-style "long") (setf tz-name "short"))))
        (let* ((h12 (member cycle '("h11" "h12") :test #'string=))
               (hour-value (cond ((string= cycle "h12") (if (= (mod h 12) 0) 12 (mod h 12)))
                                 ((string= cycle "h11") (mod h 12))
                                 ((string= cycle "h24") (if (= h 0) 24 h))
                                 (t h)))
               (text-month (member month '("long" "short" "narrow") :test #'string=))
               (has-date (or weekday year month day))
               (has-time (or hour minute second fsd)))
          (labels ((lit (s) (push (cons "literal" s) parts))
                   (part (type s) (push (cons type (intl-string s)) parts))
                   (num (n style) (if (equal style "2-digit")
                                      (pad-integer (mod n 100) 2)
                                      (integer-to-js-string n)))
                   (year-part () (part "year" (if (equal year "2-digit")
                                                  (pad-integer (mod y 100) 2)
                                                  (integer-to-js-string y))))
                   (en-date ()
                     (let ((name (svref *intl-en-weekdays* wd)))
                       (when weekday
                         (part "weekday" (cond ((string= weekday "long") name)
                                               ((string= weekday "short") (subseq name 0 3))
                                               (t (subseq name 0 1))))
                         (when (or year month day) (lit ", "))))
                     (cond (text-month
                            (let ((name (svref *intl-en-months* mo)))
                              (part "month" (cond ((string= month "long") name)
                                                  ((string= month "short") (subseq name 0 3))
                                                  (t (subseq name 0 1)))))
                            (when day (lit " ") (part "day" (num d day)))
                            (when year (lit (if day ", " " ")) (year-part)))
                           (t
                            (let ((first t))
                              (flet ((sep () (if first (setf first nil) (lit "/"))))
                                (when month (sep) (part "month" (num (1+ mo) month)))
                                (when day (sep) (part "day" (num d day)))
                                (when year (sep) (year-part)))))))
                   (ja-date ()
                     (let ((alone (= 1 (count-if #'identity (list year month day)))))
                       (cond ((or text-month alone)
                              (when year (year-part) (lit "年"))
                              (when month (part "month" (num (1+ mo) (if text-month "numeric" month)))
                                    (lit "月"))
                              (when day (part "day" (num d day)) (lit "日")))
                             (t
                              (let ((first t))
                                (flet ((sep () (if first (setf first nil) (lit "/"))))
                                  (when year (sep) (year-part))
                                  (when month (sep) (part "month" (num (1+ mo) month)))
                                  (when day (sep) (part "day" (num d day))))))))
                     (when weekday
                       (let ((name (svref *intl-ja-weekdays* wd)))
                         (cond ((string= weekday "long") (part "weekday" (strcat name "曜日")))
                               ((or year month day) (lit "(") (part "weekday" name) (lit ")"))
                               (t (part "weekday" name))))))
                   (time-parts ()
                     (let ((period (if (< h 12)
                                       (if (eq lang :ja) "午前" "AM")
                                       (if (eq lang :ja) "午後" "PM"))))
                       (when (and hour h12 (eq lang :ja)) (part "dayPeriod" period))
                       (when hour
                         (part "hour"
                               (cond ((eq lang :ja)
                                      (if (and (equal hour "2-digit") (or h12 minute))
                                          (pad-integer hour-value 2)
                                          (integer-to-js-string hour-value)))
                                     (h12 (num hour-value hour))
                                     ((or minute (equal hour "2-digit")) (pad-integer hour-value 2))
                                     (t (integer-to-js-string hour-value))))
                         (cond (kanji-time (lit "時"))
                               ((and (eq lang :ja) (not minute)) (lit "時"))))
                       (when minute
                         (when (and hour (not kanji-time)) (lit ":"))
                         (part "minute" (if (or hour second) (pad-integer mi 2) (num mi minute)))
                         (when kanji-time (lit "分")))
                       (when second
                         (when (and minute (not kanji-time)) (lit ":"))
                         (part "second" (if minute (pad-integer s 2) (num s second)))
                         (when kanji-time (lit "秒")))
                       (when fsd
                         (when second (lit "."))
                         (part "fractionalSecond" (subseq (pad-integer ms 3) 0 fsd)))
                       (when (and hour h12 (not (eq lang :ja)))
                         (lit " ")
                         (part "dayPeriod" period)))))
            (when has-date (if (eq lang :ja) (ja-date) (en-date)))
            (when has-time
              (when has-date
                (lit (cond ((eq lang :ja) " ")
                           ((not (or year month day)) (if (equal weekday "long") " " ", "))
                           ((or long-date (equal month "long")) " at ")
                           (t ", "))))
              (time-parts))
            (when tz-name
              (when (or has-date has-time)
                (lit (if (or has-time (eq lang :ja)) " " ", ")))
              (part "timeZoneName" (intl-zone-name lang offset zone-name tz-name))))
          (intl-merge-literals (nreverse parts)))))))

(defun intl-dtf-resolved-options (dtf)
  (let* ((o (intl-opts dtf))
         (cycle (getf o :hour-cycle))
         (timed (or (getf o :hour) (getf o :time-style))))
    (flet ((opt (key) (or (getf o key) '%skip)))
      (intl-object "locale" (intl-locale dtf)
                   "calendar" "gregory"
                   "numberingSystem" "latn"
                   "timeZone" (or (getf o :zone-id)
                                  (nth-value 2 (time-zone-at (current-time-value))))
                   "hourCycle" (if timed cycle '%skip)
                   "hour12" (if timed (and (member cycle '("h11" "h12") :test #'string=) t) '%skip)
                   "weekday" (opt :weekday) "era" (opt :era) "year" (opt :year)
                   "month" (opt :month) "day" (opt :day) "dayPeriod" (opt :day-period)
                   "hour" (opt :hour) "minute" (opt :minute) "second" (opt :second)
                   "fractionalSecondDigits" (opt :fsd)
                   "timeZoneName" (opt :tz-name)
                   "dateStyle" (opt :date-style) "timeStyle" (opt :time-style)))))

(defun intl-date-argument (value)
  "The time value (a number) of the argument VALUE of format."
  (cond ((eq value :undefined) (time-value-number (current-time-value)))
        ((js-date-p value) (date-time value))
        (t (to-number value))))

(defvar *intl-date-format-cache* nil
  "(realm kind locale zone-offset . formatter) of the last default formatter")

(defun intl-format-date (time-value locales options kind)
  "The text of TIME-VALUE (a number) for Date.prototype.toLocaleString
 (KIND :any), toLocaleDateString (:date) and toLocaleTimeString (:time)."
  (let ((dtf (if (and (eq locales :undefined) (eq options :undefined))
                 (let ((c *intl-date-format-cache*)
                       (key (list *realm* kind *intl-default-locale*)))
                   (if (and c (equal (car c) key))
                       (cdr c)
                       (let ((f (intl-init-date-time-format
                                 (make-js-intl :shape (realm-object-shape *realm*))
                                 locales options kind (if (eq kind :any) :all kind))))
                         (setf *intl-date-format-cache* (cons key f))
                         f)))
                 (intl-init-date-time-format
                  (make-js-intl :shape (realm-object-shape *realm*))
                  locales options kind (if (eq kind :any) :all kind)))))
    (intl-parts-string (intl-dtf-parts dtf time-value))))

;;; ---- Intl.NumberFormat

(defvar *intl-currency-digits*
  '(("JPY" . 0) ("KRW" . 0) ("VND" . 0) ("CLP" . 0) ("ISK" . 0) ("PYG" . 0) ("UGX" . 0)
    ("XAF" . 0) ("XOF" . 0) ("XPF" . 0) ("BHD" . 3) ("KWD" . 3) ("JOD" . 3) ("OMR" . 3)
    ("TND" . 3)))

(defvar *intl-currency-symbols*
  ;; code, en symbol, ja symbol, narrow symbol
  '(("USD" "$" "$" "$") ("EUR" "€" "€" "€") ("GBP" "£" "£" "£") ("JPY" "¥" "￥" "¥")
    ("CNY" "CN¥" "元" "¥") ("KRW" "₩" "₩" "₩") ("INR" "₹" "₹" "₹") ("CAD" "CA$" "CA$" "$")
    ("AUD" "A$" "A$" "$") ("MXN" "MX$" "MX$" "$") ("BRL" "R$" "R$" "R$") ("HKD" "HK$" "HK$" "$")
    ("TWD" "NT$" "NT$" "$") ("NZD" "NZ$" "NZ$" "$") ("ILS" "₪" "₪" "₪") ("VND" "₫" "₫" "₫")
    ("PHP" "₱" "₱" "₱") ("XAF" "FCFA" "FCFA" "FCFA") ("XOF" "F CFA" "F CFA" "F CFA")
    ("XPF" "CFPF" "CFPF" "CFPF") ("XCD" "EC$" "EC$" "$")))

(defvar *intl-currency-names*
  ;; code, en, ja, en plural
  '(("USD" "US Dollar" "米ドル" "US dollars") ("JPY" "Japanese Yen" "日本円" "Japanese yen")
    ("EUR" "Euro" "ユーロ" "euros") ("GBP" "British Pound" "英国ポンド" "British pounds")
    ("CNY" "Chinese Yuan" "中国人民元" "Chinese yuan")
    ("KRW" "South Korean Won" "韓国ウォン" "South Korean won")
    ("CAD" "Canadian Dollar" "カナダ ドル" "Canadian dollars")
    ("AUD" "Australian Dollar" "オーストラリア ドル" "Australian dollars")
    ("INR" "Indian Rupee" "インド ルピー" "Indian rupees")))

(defvar *intl-units*
  ;; id, en short, en long singular, en long plural, narrow, ja short, ja long
  '(("second" "sec" "second" "seconds" "s" "秒" "秒")
    ("minute" "min" "minute" "minutes" "m" "分" "分")
    ("hour" "hr" "hour" "hours" "h" "時間" "時間")
    ("day" "day" "day" "days" "d" "日" "日")
    ("week" "wk" "week" "weeks" "w" "週間" "週間")
    ("month" "mth" "month" "months" "m" "か月" "か月")
    ("year" "yr" "year" "years" "y" "年" "年")
    ("millisecond" "ms" "millisecond" "milliseconds" "ms" "ms" "ミリ秒")
    ("microsecond" "μs" "microsecond" "microseconds" "μs" "μs" "マイクロ秒")
    ("nanosecond" "ns" "nanosecond" "nanoseconds" "ns" "ns" "ナノ秒")
    ("meter" "m" "meter" "meters" "m" "m" "メートル")
    ("kilometer" "km" "kilometer" "kilometers" "km" "km" "キロメートル")
    ("centimeter" "cm" "centimeter" "centimeters" "cm" "cm" "センチメートル")
    ("millimeter" "mm" "millimeter" "millimeters" "mm" "mm" "ミリメートル")
    ("mile" "mi" "mile" "miles" "mi" "mi" "マイル")
    ("yard" "yd" "yard" "yards" "yd" "yd" "ヤード")
    ("foot" "ft" "foot" "feet" "′" "ft" "フィート")
    ("inch" "in" "inch" "inches" "″" "in" "インチ")
    ("gram" "g" "gram" "grams" "g" "g" "グラム")
    ("kilogram" "kg" "kilogram" "kilograms" "kg" "kg" "キログラム")
    ("ounce" "oz" "ounce" "ounces" "oz" "oz" "オンス")
    ("pound" "lb" "pound" "pounds" "#" "lb" "ポンド")
    ("stone" "st" "stone" "stones" "st" "st" "ストーン")
    ("liter" "L" "liter" "liters" "L" "L" "リットル")
    ("milliliter" "mL" "milliliter" "milliliters" "mL" "mL" "ミリリットル")
    ("gallon" "gal" "gallon" "gallons" "gal" "gal" "ガロン")
    ("fluid-ounce" "fl oz" "fluid ounce" "fluid ounces" "fl oz" "fl oz" "液量オンス")
    ("celsius" "°C" "degree Celsius" "degrees Celsius" "°C" "°C" "摂氏")
    ("fahrenheit" "°F" "degree Fahrenheit" "degrees Fahrenheit" "°" "°F" "華氏")
    ("degree" "deg" "degree" "degrees" "°" "度" "度")
    ("percent" "%" "percent" "percent" "%" "%" "パーセント")
    ("bit" "bit" "bit" "bits" "bit" "bit" "ビット")
    ("byte" "byte" "byte" "bytes" "B" "byte" "バイト")
    ("kilobit" "kb" "kilobit" "kilobits" "kb" "kb" "キロビット")
    ("kilobyte" "kB" "kilobyte" "kilobytes" "kB" "KB" "キロバイト")
    ("megabit" "Mb" "megabit" "megabits" "Mb" "Mb" "メガビット")
    ("megabyte" "MB" "megabyte" "megabytes" "MB" "MB" "メガバイト")
    ("gigabit" "Gb" "gigabit" "gigabits" "Gb" "Gb" "ギガビット")
    ("gigabyte" "GB" "gigabyte" "gigabytes" "GB" "GB" "ギガバイト")
    ("terabit" "Tb" "terabit" "terabits" "Tb" "Tb" "テラビット")
    ("terabyte" "TB" "terabyte" "terabytes" "TB" "TB" "テラバイト")
    ("petabyte" "PB" "petabyte" "petabytes" "PB" "PB" "ペタバイト")
    ("acre" "ac" "acre" "acres" "ac" "ac" "エーカー")
    ("hectare" "ha" "hectare" "hectares" "ha" "ha" "ヘクタール")))

(defun intl-init-number-format (nf locales options)
  (multiple-value-bind (locale lang) (intl-resolve-locale locales)
    (let ((opts (intl-options options))
          (o '()))
      (intl-option opts "localeMatcher" '("lookup" "best fit"))
      (intl-option opts "numberingSystem")
      (let ((style (intl-option opts "style" '("decimal" "percent" "currency" "unit") "decimal"))
            (currency (intl-option opts "currency"))
            (currency-display (intl-option opts "currencyDisplay"
                                           '("code" "symbol" "narrowSymbol" "name") "symbol"))
            (currency-sign (intl-option opts "currencySign" '("standard" "accounting") "standard"))
            (unit (intl-option opts "unit"))
            (unit-display (intl-option opts "unitDisplay" '("short" "narrow" "long") "short"))
            (notation (intl-option opts "notation"
                                   '("standard" "scientific" "engineering" "compact") "standard")))
        (when currency
          (unless (and (= (length currency) 3) (intl-alpha-p currency))
            (throw-range-error "Invalid currency code : ~A" currency))
          (setf currency (intl-upper currency)))
        (when (and (string= style "currency") (null currency))
          (throw-type-error "Currency code is required with currency style."))
        (when (and (string= style "unit") (null unit))
          (throw-type-error "Unit is required with unit style."))
        (setf (getf o :style) style
              (getf o :notation) notation)
        (when (string= style "currency")
          (setf (getf o :currency) currency
                (getf o :currency-display) currency-display
                (getf o :currency-sign) currency-sign))
        (when (string= style "unit")
          (setf (getf o :unit) unit (getf o :unit-display) unit-display))
        ;; digits
        (let* ((currency-digits (if (string= style "currency")
                                    (let ((e (assoc currency *intl-currency-digits* :test #'string=)))
                                      (if e (cdr e) 2))
                                    nil))
               (default-min (or currency-digits 0))
               (default-max (cond (currency-digits currency-digits)
                                  ((string= style "percent") 0)
                                  (t 3)))
               (min-int (intl-number-option opts "minimumIntegerDigits" 1 21 1))
               (min-frac (intl-number-option opts "minimumFractionDigits" 0 100 nil))
               (max-frac (intl-number-option opts "maximumFractionDigits" 0 100 nil))
               (min-sig (intl-number-option opts "minimumSignificantDigits" 1 21 nil))
               (max-sig (intl-number-option opts "maximumSignificantDigits" 1 21 nil)))
          (setf (getf o :min-int) min-int)
          (cond ((or min-sig max-sig)
                 (let ((mn (or min-sig 1)) (mx (or max-sig 21)))
                   (when (> mn mx)
                     (throw-range-error "maximumSignificantDigits value is out of range."))
                   (setf (getf o :min-sig) mn (getf o :max-sig) mx)))
                ((and (string= notation "compact") (null min-frac) (null max-frac))
                 (setf (getf o :compact-rounding) t
                       (getf o :min-frac) 0 (getf o :max-frac) 0))
                (t
                 (let* ((mn (or min-frac (if max-frac (min default-min max-frac) default-min)))
                        (mx (or max-frac (max default-max mn))))
                   (when (> mn mx)
                     (throw-range-error "maximumFractionDigits value is out of range."))
                   (setf (getf o :min-frac) mn (getf o :max-frac) mx)))))
        (setf (getf o :rounding-mode)
              (intl-option opts "roundingMode"
                           '("ceil" "floor" "expand" "trunc" "halfCeil" "halfFloor"
                             "halfExpand" "halfTrunc" "halfEven")
                           "halfExpand"))
        (intl-option opts "roundingPriority" '("auto" "morePrecision" "lessPrecision"))
        (intl-option opts "trailingZeroDisplay" '("auto" "stripIfInteger"))
        (let ((compact-display (intl-option opts "compactDisplay" '("short" "long") "short"))
              (grouping (if opts (js-get opts (key "useGrouping")) :undefined)))
          (when (string= notation "compact") (setf (getf o :compact-display) compact-display))
          (setf (getf o :use-grouping)
                (cond ((eq grouping :undefined) (if (string= notation "compact") "min2" "auto"))
                      ((eq grouping t) "always")
                      ((eq grouping nil) nil)
                      (t (let ((s (to-string grouping)))
                           (cond ((member s '("min2" "auto" "always") :test #'string=) s)
                                 ((or (string= s "true") (string= s "false")) "auto")
                                 (t (throw-range-error "Value ~A out of range for Intl.NumberFormat options property useGrouping" s))))))))
        (setf (getf o :sign-display)
              (intl-option opts "signDisplay"
                           '("auto" "never" "always" "exceptZero" "negative") "auto")))
      (setf (intl-kind nf) :number-format
            (intl-locale nf) locale
            (intl-lang nf) lang
            (intl-opts nf) o)
      nf)))

(defun intl-strip-zeros (fraction min)
  "FRACTION without its trailing zeros beyond MIN digits."
  (let ((end (length fraction)))
    (loop while (and (> end min) (char= (char fraction (1- end)) #\0))
          do (decf end))
    (subseq fraction 0 end)))

(defun intl-decimal-digits (mag)
  "Two values for the non-negative integer or finite double MAG: its
shortest decimal digits (a string without leading zeros, \"\" for zero)
and the number of them before the decimal point (which may be negative or
more than there are)."
  (if (integerp mag)
      (if (eql mag 0)
          (values "" 0)
          (let ((s (intl-string (format nil "~D" mag))))
            (values s (length s))))
      (if (= mag 0d0)
          (values "" 0)
          (let* ((s (number-to-js-string mag))
                 (e (position #\e s))
                 (mantissa (if e (subseq s 0 e) s))
                 (exponent (if e (parse-integer s :start (1+ e)) 0))
                 (dot (position #\. mantissa))
                 (digits (remove #\. mantissa))
                 (point (+ (or dot (length mantissa)) exponent))
                 (zeros (or (position #\0 digits :test #'char/=) (length digits))))
            (values (subseq digits zeros) (- point zeros))))))

(defun intl-rounding-direction (mode negative)
  "The roundingMode MODE (a string; NIL: halfExpand) of a number that is
NEGATIVE or not, for its magnitude: :up (away from zero), :down, :half-up,
:half-down or :half-even."
  (let ((mode (or mode "halfExpand")))
    (cond ((string= mode "ceil") (if negative :down :up))
          ((string= mode "floor") (if negative :up :down))
          ((string= mode "expand") :up)
          ((string= mode "trunc") :down)
          ((string= mode "halfCeil") (if negative :half-down :half-up))
          ((string= mode "halfFloor") (if negative :half-up :half-down))
          ((string= mode "halfTrunc") :half-down)
          ((string= mode "halfEven") :half-even)
          (t :half-up))))

(defun intl-round-digits (digits point keep &optional (direction :half-up))
  "DIGITS (with the decimal point after POINT of them) rounded to its first
KEEP digits as DIRECTION says (INTL-ROUNDING-DIRECTION; by default half
away from zero): two values, the digits and the point."
  (cond ((>= keep (length digits)) (values digits point))
        ((< keep 0)
         ;; (all the digits are below the last place kept)
         (if (and (eq direction :up) (find #\0 digits :test #'char/=))
             (values "1" (1+ (- point keep)))
             (values "" 0)))
        (t
         (let* ((first (char digits keep))
                (rest-nonzero (find #\0 digits :start (1+ keep) :test #'char/=))
                (up (ecase direction
                      (:up (or (char/= first #\0) rest-nonzero))
                      (:down nil)
                      ((:half-up :half-down :half-even)
                       (cond ((char> first #\5) t)
                             ((char< first #\5) nil)
                             (rest-nonzero t)
                             ((eq direction :half-up) t)
                             ((eq direction :half-down) nil)
                             ;; (a tie: to the even digit)
                             (t (and (> keep 0)
                                     (oddp (digit-char-p (char digits (1- keep))))))))))
                (kept (subseq digits 0 keep)))
           (if (not up)
               (values kept point)
               (let ((i (1- keep)))
                 (loop
                   (cond ((< i 0)
                          (return (values (strcat "1" kept) (1+ point))))
                         ((char= (char kept i) #\9)
                          (setf (char kept i) #\0)
                          (decf i))
                         (t (setf (char kept i) (code-char (1+ (char-code (char kept i)))))
                            (return (values kept point)))))))))))

(defun intl-exponential-digits (x digits &optional (direction :half-up))
  "Two values: the DIGITS significant digits of the positive number X (a
string), rounded as DIRECTION says, and the decimal exponent of the first."
  (multiple-value-bind (d point) (intl-decimal-digits x)
    (multiple-value-bind (d point) (intl-round-digits d point digits direction)
      (values (if (< (length d) digits)
                  (strcat d (make-string (- digits (length d)) :initial-element #\0))
                  d)
              (1- point)))))

(defun intl-round-magnitude (mag o &optional compact negative)
  "Two values: the integer digits and the fraction digits (strings) of the
non-negative number MAG (an integer or a finite double) rounded as the
options O say (the magnitude of a NEGATIVE number, for roundingMode)."
  (let ((min-sig (getf o :min-sig)) (max-sig (getf o :max-sig))
        (min-frac (getf o :min-frac 0)) (max-frac (getf o :max-frac 3)))
    (when (and compact (getf o :compact-rounding))
      ;; two significant digits, or an integer
      (if (< mag 100)
          (setf min-sig 1 max-sig 2)
          (setf min-frac 0 max-frac 0 min-sig nil max-sig nil)))
    (multiple-value-bind (digits point) (intl-decimal-digits mag)
      (multiple-value-bind (digits point)
          (intl-round-digits digits point (if max-sig max-sig (+ point max-frac))
                             (intl-rounding-direction (getf o :rounding-mode) negative))
        ;; drop the trailing zeros
        (let ((end (length digits)))
          (loop while (and (> end 0) (char= (char digits (1- end)) #\0)) do (decf end))
          (setf digits (subseq digits 0 end)))
        (when (= (length digits) 0) (setf point (if max-sig 1 0)))
        (let* ((n (length digits))
               (int (cond ((<= point 0) "0")
                          ((>= point n)
                           (strcat digits (make-string (- point n) :initial-element #\0)))
                          (t (subseq digits 0 point))))
               (frac (cond ((<= point 0)
                            (strcat (make-string (- point) :initial-element #\0) digits))
                           ((>= point n) "")
                           (t (subseq digits point))))
               (min (if max-sig
                        (if (= n 0)
                            (1- min-sig)
                            (max 0 (- min-sig point)))
                        min-frac)))
          (when (= n 0) (setf frac ""))
          (when (< (length frac) min)
            (setf frac (strcat frac (make-string (- min (length frac)) :initial-element #\0))))
          (values int frac))))))

(defvar *intl-compact-en*
  '((12 "T" "trillion") (9 "B" "billion") (6 "M" "million") (3 "K" "thousand")))
(defvar *intl-compact-ja* '((12 "兆" "兆") (8 "億" "億") (4 "万" "万")))

(defun intl-nf-parts (nf value)
  "The parts of VALUE (a number or a JS-BIGINT) formatted by NF."
  (let* ((o (intl-opts nf))
         (lang (intl-lang nf))
         (style (getf o :style))
         (notation (getf o :notation))
         (x (if (js-bigint-p value) (js-bigint-value value) value))
         (nan (and (floatp x) (nan-p x)))
         (negative (and (not nan) (or (< x 0) (and (floatp x) (minus-zero-p x)))))
         (mag (cond (nan x) (negative (- x)) (t x)))
         (number-parts '())
         (zero nil)
         (compact-suffix nil)
         (exponent-parts '()))
    (when (and (string= style "percent") (not nan))
      (setf mag (if (integerp mag) (* mag 100) (f64* mag 100d0))))
    (cond (nan (push (cons "nan" "NaN") number-parts))
          ((and (floatp mag) (infinite-p mag)) (push (cons "infinity" "∞") number-parts))
          (t
           (let ((int "") (frac ""))
             (cond ((string= notation "compact")
                    (let* ((table (if (eq lang :ja) *intl-compact-ja* *intl-compact-en*))
                           (entry (find-if (lambda (e) (>= mag (expt 10 (first e)))) table)))
                      (loop
                        (let ((scaled (if entry
                                          (let ((p (expt 10 (first entry))))
                                            (if (and (integerp mag) (zerop (mod mag p)))
                                                (floor mag p)
                                                (/ (if (integerp mag) (integer-to-double mag) mag)
                                                   (integer-to-double p))))
                                          mag)))
                          (multiple-value-setq (int frac) (intl-round-magnitude scaled o t negative))
                          ;; rounding may reach the next group: 999999 is 1M
                          (let* ((pos (position entry table))
                                 (next (cond ((null entry) (car (last table)))
                                             ((and pos (> pos 0)) (nth (1- pos) table))
                                             (t nil))))
                            (if (and next
                                     (> (length int) (- (first next) (if entry (first entry) 0))))
                                (setf entry next)
                                (return)))))
                      (when entry
                        (setf compact-suffix
                              (if (equal (getf o :compact-display) "long")
                                  (if (eq lang :ja) (third entry) (strcat " " (third entry)))
                                  (second entry))))))
                   ((member notation '("scientific" "engineering") :test #'string=)
                    (if (or (eql mag 0) (and (floatp mag) (= mag 0d0)))
                        (setf int "0" frac "" exponent-parts (list (cons "exponentInteger" "0")))
                        (let ((x (if (integerp mag) (integer-to-double mag) mag))
                              (max-frac (if (getf o :max-sig)
                                            (1- (getf o :max-sig))
                                            (getf o :max-frac 3)))
                              (shift 0))
                          ;; SHIFT: the digits before the point besides the first
                          (dotimes (pass 3)
                            (multiple-value-bind (digits exponent)
                                (intl-exponential-digits x (min 100 (+ 1 shift max-frac))
                                                        (intl-rounding-direction
                                                         (getf o :rounding-mode) negative))
                              (let ((wanted (if (string= notation "engineering") (mod exponent 3) 0)))
                                (when (= wanted shift)
                                  (let ((e (- exponent shift)))
                                    (setf int (subseq digits 0 (1+ shift))
                                          frac (intl-strip-zeros (subseq digits (1+ shift))
                                                                 (getf o :min-frac 0))
                                          exponent-parts
                                          (append (when (< e 0) (list (cons "exponentMinusSign" "-")))
                                                  (list (cons "exponentInteger"
                                                              (integer-to-js-string (abs e)))))))
                                  (return))
                                (setf shift wanted)))))))
                   (t (multiple-value-setq (int frac) (intl-round-magnitude mag o nil negative))))
             (setf zero (and (every (lambda (c) (char= c #\0)) int)
                             (every (lambda (c) (char= c #\0)) frac)))
             ;; minimum integer digits
             (let ((min-int (getf o :min-int 1)))
               (when (< (length int) min-int)
                 (setf int (strcat (make-string (- min-int (length int)) :initial-element #\0) int))))
             ;; grouping
             (let ((grouping (getf o :use-grouping))
                   (n (length int)))
               (if (and grouping (> n (if (equal grouping "min2") 4 3)))
                   (let ((first (let ((r (mod n 3))) (if (= r 0) 3 r))))
                     (push (cons "integer" (subseq int 0 first)) number-parts)
                     (loop for i from first below n by 3
                           do (push (cons "group" ",") number-parts)
                              (push (cons "integer" (subseq int i (+ i 3))) number-parts)))
                   (push (cons "integer" int) number-parts)))
             (when (> (length frac) 0)
               (push (cons "decimal" ".") number-parts)
               (push (cons "fraction" frac) number-parts))
             (when exponent-parts
               (push (cons "exponentSeparator" "E") number-parts)
               (dolist (p exponent-parts) (push p number-parts)))
             (when compact-suffix
               (if (and (> (length compact-suffix) 0) (char= (char compact-suffix 0) #\Space))
                   (progn (push (cons "literal" " ") number-parts)
                          (push (cons "compact" (subseq compact-suffix 1)) number-parts))
                   (push (cons "compact" compact-suffix) number-parts))))))
    (setf number-parts (nreverse number-parts))
    ;; the sign
    (let* ((sign-display (getf o :sign-display "auto"))
           (sign (cond (nan (if (string= sign-display "always") "+" nil))
                       ((string= sign-display "never") nil)
                       ((string= sign-display "always") (if negative "-" "+"))
                       ((string= sign-display "exceptZero")
                        (cond (zero nil) (negative "-") (t "+")))
                       ((string= sign-display "negative") (if (and negative (not zero)) "-" nil))
                       (t (if negative "-" nil))))
           (accounting (and sign (string= sign "-") (equal (getf o :currency-sign) "accounting")))
           (sign-parts (cond ((null sign) '())
                             (accounting '())
                             ((string= sign "-") (list (cons "minusSign" "-")))
                             (t (list (cons "plusSign" "+")))))
           (nbsp (string (code-char #xA0))))
      (cond
        ((string= style "percent")
         (append sign-parts number-parts (list (cons "percentSign" "%"))))
        ((string= style "currency")
         (let* ((code (getf o :currency))
                (display (getf o :currency-display))
                (entry (assoc code *intl-currency-symbols* :test #'string=))
                (symbol (cond ((string= display "code") code)
                              ((string= display "name")
                               (let ((e (assoc code *intl-currency-names* :test #'string=)))
                                 (cond ((null e) code)
                                       ((eq lang :ja) (third e))
                                       (t (fourth e)))))
                              ((null entry) code)
                              ((string= display "narrowSymbol") (fourth entry))
                              ((eq lang :ja) (third entry))
                              (t (second entry))))
                (spaced (let ((last (char-code (char symbol (1- (length symbol))))))
                          (or (<= 65 last 90) (<= 97 last 122) (<= #x4E00 last #x9FFF))))
                (body (if (string= display "name")
                          (append number-parts
                                  (if (and (eq lang :ja) (> (char-code (char symbol 0)) 127))
                                      '()
                                      (list (cons "literal" " ")))
                                  (list (cons "currency" symbol)))
                          (append (list (cons "currency" symbol))
                                  (if spaced (list (cons "literal" nbsp)) '())
                                  number-parts))))
           (if accounting
               (append (list (cons "literal" "(")) body (list (cons "literal" ")")))
               (append sign-parts body))))
        ((string= style "unit")
         (let* ((unit (getf o :unit))
                (display (getf o :unit-display))
                (per (search "-per-" unit))
                (number-string (intl-parts-string number-parts)))
           (flet ((name (id)
                    (let ((e (assoc id *intl-units* :test #'string=)))
                      (cond ((null e) id)
                            ((eq lang :ja) (if (string= display "long") (seventh e) (sixth e)))
                            ((string= display "long")
                             (if (string= number-string "1") (third e) (fourth e)))
                            ((string= display "narrow") (fifth e))
                            ((and (member id '("day" "week" "month" "year") :test #'string=)
                                  (not (string= number-string "1")))
                             (strcat (second e) "s"))
                            (t (second e))))))
             (let* ((text (if per
                              (strcat (name (subseq unit 0 per))
                                      (if (and (string= display "long") (not (eq lang :ja)))
                                          " per "
                                          "/")
                                      (let ((e (assoc (subseq unit (+ per 5)) *intl-units*
                                                      :test #'string=)))
                                        (cond ((null e) (subseq unit (+ per 5)))
                                              ((and (string= display "long") (eq lang :ja)) (seventh e))
                                              ((string= display "long") (third e))
                                              (t (fifth e)))))
                              (name unit)))
                    (tight (or (string= display "narrow")
                               (string= text "%")
                               (and (string= display "short")
                                    (member unit '("celsius" "fahrenheit") :test #'string=)))))
               (append sign-parts number-parts
                       (if tight '() (list (cons "literal" " ")))
                       (list (cons "unit" text)))))))
        (t (append sign-parts number-parts))))))

(defun intl-nf-resolved-options (nf)
  (let ((o (intl-opts nf)))
    (flet ((opt (key) (let ((v (getf o key '%skip))) (if (null v) '%skip v))))
      (intl-object "locale" (intl-locale nf)
                   "numberingSystem" "latn"
                   "style" (getf o :style)
                   "currency" (opt :currency)
                   "currencyDisplay" (opt :currency-display)
                   "currencySign" (opt :currency-sign)
                   "unit" (opt :unit)
                   "unitDisplay" (opt :unit-display)
                   "minimumIntegerDigits" (getf o :min-int)
                   "minimumFractionDigits" (opt :min-frac)
                   "maximumFractionDigits" (opt :max-frac)
                   "minimumSignificantDigits" (if (getf o :compact-rounding) 1 (opt :min-sig))
                   "maximumSignificantDigits" (if (getf o :compact-rounding) 2 (opt :max-sig))
                   "useGrouping" (or (getf o :use-grouping) nil)
                   "notation" (getf o :notation)
                   "compactDisplay" (opt :compact-display)
                   "signDisplay" (getf o :sign-display)
                   "roundingIncrement" 1
                   "roundingMode" (getf o :rounding-mode "halfExpand")
                   "roundingPriority" (if (getf o :compact-rounding) "morePrecision" "auto")
                   "trailingZeroDisplay" "auto"))))

(defun intl-number-argument (value)
  "ToIntlMathematicalValue, more or less: a number or a JS-BIGINT."
  (let ((p (to-primitive value :number)))
    (if (js-bigint-p p) p (to-number p))))

(defvar *intl-number-format-cache* nil)

(defun intl-default-number-format ()
  (let ((c *intl-number-format-cache*)
        (key (list *realm* *intl-default-locale*)))
    (if (and c (equal (car c) key))
        (cdr c)
        (let ((f (intl-init-number-format (make-js-intl :shape (realm-object-shape *realm*))
                                          :undefined :undefined)))
          (setf *intl-number-format-cache* (cons key f))
          f))))

(defun intl-format-number (number locales options)
  "The text of NUMBER (a number or a JS-BIGINT) for toLocaleString."
  (let ((nf (if (and (eq locales :undefined) (eq options :undefined))
                (intl-default-number-format)
                (intl-init-number-format (make-js-intl :shape (realm-object-shape *realm*))
                                         locales options))))
    (intl-parts-string (intl-nf-parts nf number))))

;;; ---- collation

(defun intl-strip-marks (string)
  "The NFD string STRING without its combining marks."
  (ensure-unicode-tables)
  (let ((out (make-string (length string))) (n 0))
    (dotimes (i (length string) (subseq out 0 n))
      (let ((code (char-code (char string i))))
        (unless (and (>= code #x300) (not (surrogate-code-p code))
                     (/= 0 (logand (code-info code) #xFF)))
          (setf (char out n) (char string i))
          (incf n))))))

(defun intl-primary-weight (code)
  "Where the UTF-16 code unit CODE of a case-folded string sorts first:
punctuation and symbols, then digits, then letters."
  (cond ((<= 48 code 57) (+ #x10000 code))
        ((or (<= 97 code 122) (>= code #x80)) (+ #x20000 code))
        ((<= code 32) code)
        (t (+ 256 (or (position (code-char code) "_-,;:!?.'\"()[]{}@*/\\&#%`^+<=>|~$") 100)))))

(defun intl-compare-primary (a b numeric)
  (let ((i 0) (j 0) (la (length a)) (lb (length b)))
    (loop
      (cond ((>= i la) (return (if (>= j lb) 0 -1)))
            ((>= j lb) (return 1)))
      (let ((ca (char-code (char a i))) (cb (char-code (char b j))))
        (cond ((and numeric (<= 48 ca 57) (<= 48 cb 57))
               ;; compare the two runs of digits as numbers
               (let ((ea i) (eb j))
                 (loop while (and (< ea la) (<= 48 (char-code (char a ea)) 57)) do (incf ea))
                 (loop while (and (< eb lb) (<= 48 (char-code (char b eb)) 57)) do (incf eb))
                 (let ((sa i) (sb j))
                   (loop while (and (< sa (1- ea)) (char= (char a sa) #\0)) do (incf sa))
                   (loop while (and (< sb (1- eb)) (char= (char b sb) #\0)) do (incf sb))
                   (cond ((/= (- ea sa) (- eb sb)) (return (if (< (- ea sa) (- eb sb)) -1 1)))
                         (t (loop for k from 0 below (- ea sa)
                                  do (let ((x (char a (+ sa k))) (y (char b (+ sb k))))
                                       (unless (char= x y)
                                         (return-from intl-compare-primary (if (char< x y) -1 1)))))))
                   (setf i ea j eb))))
              ((= ca cb) (incf i) (incf j))
              (t (return (if (< (intl-primary-weight ca) (intl-primary-weight cb)) -1 1))))))))

(defun locale-compare-strings (a b &key numeric (sensitivity :variant))
  "Compare the strings A and B as a collator would: -1, 0 or 1.
SENSITIVITY is :base (a = á = A), :accent (a = A), :case (a = á) or
:variant.  With NUMERIC, runs of digits compare as numbers."
  (if (and (not numeric) (js-string= a b))
      0
      (let* ((na (js-string-normalize a :nfd))
             (nb (js-string-normalize b :nfd))
             (ba (intl-strip-marks na))
             (bb (intl-strip-marks nb))
             (primary (intl-compare-primary (js-string-downcase ba) (js-string-downcase bb) numeric)))
        (flet ((accents () (js-string-compare (js-string-downcase na) (js-string-downcase nb)))
               (cases ()
                 ;; lower case first
                 (let ((n (min (length ba) (length bb))))
                   (dotimes (i n 0)
                     (let ((x (char ba i)) (y (char bb i)))
                       (unless (char= x y)
                         (return (if (string= (js-string-downcase (string x)) (string x)) -1 1))))))))
          (cond ((/= primary 0) primary)
                ((eq sensitivity :base) 0)
                ((eq sensitivity :accent) (accents))
                ((eq sensitivity :case) (cases))
                (t (let ((x (accents)))
                     (if (/= x 0)
                         x
                         (let ((y (cases)))
                           (if (/= y 0) y (js-string-compare na nb)))))))))))

(defun intl-init-collator (collator locales options)
  (multiple-value-bind (locale lang) (intl-resolve-locale locales)
    (let* ((opts (intl-options options))
           (usage (intl-option opts "usage" '("sort" "search") "sort")))
      (intl-option opts "localeMatcher" '("lookup" "best fit"))
      (intl-option opts "collation")
      (let ((numeric (intl-boolean-option opts "numeric" nil))
            (case-first (intl-option opts "caseFirst" '("upper" "lower" "false") "false"))
            (sensitivity (intl-option opts "sensitivity" '("base" "accent" "case" "variant")
                                      "variant"))
            (punctuation (intl-boolean-option opts "ignorePunctuation" nil)))
        (setf (intl-kind collator) :collator
              (intl-locale collator) locale
              (intl-lang collator) lang
              (intl-opts collator)
              (list :usage usage :numeric numeric :case-first case-first
                    :sensitivity sensitivity :ignore-punctuation punctuation))
        collator))))

(defun intl-collator-compare (collator a b)
  (let ((o (intl-opts collator)))
    (locale-compare-strings a b
                            :numeric (getf o :numeric)
                            :sensitivity (let ((s (getf o :sensitivity)))
                                           (cond ((string= s "base") :base)
                                                 ((string= s "accent") :accent)
                                                 ((string= s "case") :case)
                                                 (t :variant))))))

;;; ---- plural rules

(defun intl-plural-category (lang type number)
  "The plural category (a string) of NUMBER."
  (cond ((eq lang :ja) "other")
        ((string= type "ordinal")
         (if (and (finite-p number) (= number (if (integerp number) number (ffloor number))))
             (let* ((n (abs (if (integerp number) number (truncate number))))
                    (m10 (mod n 10)) (m100 (mod n 100)))
               (cond ((and (= m10 1) (/= m100 11)) "one")
                     ((and (= m10 2) (/= m100 12)) "two")
                     ((and (= m10 3) (/= m100 13)) "few")
                     (t "other")))
             "other"))
        (t (if (and (numberp number) (= number 1)) "one" "other"))))

;;; ---- relative time

(defvar *intl-relative-units*
  ;; unit, en long, en short, ja
  '(("second" "second" "sec." "秒") ("minute" "minute" "min." "分") ("hour" "hour" "hr." "時間")
    ("day" "day" "day" "日") ("week" "week" "wk." "週間") ("month" "month" "mo." "か月")
    ("quarter" "quarter" "qtr." "四半期") ("year" "year" "yr." "年")))

(defvar *intl-relative-auto-en*
  '(("second" (0 . "now"))
    ("minute" (0 . "this minute"))
    ("hour" (0 . "this hour"))
    ("day" (-1 . "yesterday") (0 . "today") (1 . "tomorrow"))
    ("week" (-1 . "last week") (0 . "this week") (1 . "next week"))
    ("month" (-1 . "last month") (0 . "this month") (1 . "next month"))
    ("quarter" (-1 . "last quarter") (0 . "this quarter") (1 . "next quarter"))
    ("year" (-1 . "last year") (0 . "this year") (1 . "next year"))))

(defvar *intl-relative-auto-ja*
  '(("second" (0 . "今"))
    ("minute" (0 . "1 分以内"))
    ("hour" (0 . "1 時間以内"))
    ("day" (-2 . "一昨日") (-1 . "昨日") (0 . "今日") (1 . "明日") (2 . "明後日"))
    ("week" (-1 . "先週") (0 . "今週") (1 . "来週"))
    ("month" (-1 . "先月") (0 . "今月") (1 . "来月"))
    ("quarter" (-1 . "前四半期") (0 . "今四半期") (1 . "翌四半期"))
    ("year" (-1 . "昨年") (0 . "今年") (1 . "来年"))))

(defun intl-relative-parts (rtf value unit)
  (let* ((n (to-number value))
         (u (let ((s (to-string unit)))
              (if (and (> (length s) 1) (char= (char s (1- (length s))) #\s))
                  (subseq s 0 (1- (length s)))
                  s)))
         (entry (assoc u *intl-relative-units* :test #'string=))
         (o (intl-opts rtf))
         (lang (intl-lang rtf)))
    (unless (finite-p n)
      (throw-range-error "Invalid value for Intl.RelativeTimeFormat format()"))
    (unless entry
      (throw-range-error "Invalid unit argument for format() '~A'" (to-string unit)))
    (let ((auto (and (string= (getf o :numeric) "auto")
                     (not (and (floatp n) (minus-zero-p n)))
                     (cdr (assoc n (cdr (assoc u (if (eq lang :ja)
                                                     *intl-relative-auto-ja*
                                                     *intl-relative-auto-en*)
                                               :test #'string=))
                                 :test #'=)))))
      (if auto
          (list (cons "literal" auto))
          (let* ((past (or (< n 0) (and (floatp n) (minus-zero-p n))))
                 (mag (if past (- n) n))
                 (number-parts
                   (mapcar (lambda (p) (list (car p) (cdr p) "unit" u))
                           (intl-nf-parts (intl-default-number-format-for lang) mag)))
                 (number-string (apply #'strcat (mapcar #'second number-parts))))
            (if (eq lang :ja)
                (append number-parts
                        (list (cons "literal" (strcat " " (fourth entry) (if past "前" "後")))))
                (let* ((short (not (string= (getf o :style) "long")))
                       (name (if short (third entry) (second entry)))
                       (plural (not (string= number-string "1")))
                       (name (cond ((not plural) name)
                                   ((not short) (strcat name "s"))
                                   ((string= u "day") "days")
                                   ((string= u "quarter") "qtrs.")
                                   (t name))))
                  (if past
                      (append number-parts (list (cons "literal" (strcat " " name " ago"))))
                      (append (list (cons "literal" "in ")) number-parts
                              (list (cons "literal" (strcat " " name))))))))))))

(defun intl-default-number-format-for (lang)
  (intl-init-number-format (make-js-intl :shape (realm-object-shape *realm*))
                           (if (eq lang :ja) "ja-JP" "en-US") :undefined))

;;; ---- lists

(defun intl-list-parts (lf strings)
  (let* ((o (intl-opts lf))
         (lang (intl-lang lf))
         (type (getf o :type))
         (style (getf o :style))
         (n (length strings))
         (parts '()))
    (multiple-value-bind (middle last pair)
        (cond ((eq lang :ja)
               (cond ((string= type "disjunction") (values "、" "、または" "または"))
                     ((string= type "unit")
                      (if (string= style "narrow") (values "" "" "") (values " " " " " ")))
                     (t (values "、" "、" "、"))))
              ((string= type "disjunction") (values ", " ", or " " or "))
              ((string= type "unit")
               (if (string= style "narrow") (values " " " " " ") (values ", " ", " ", ")))
              ((string= style "long") (values ", " ", and " " and "))
              ((string= style "short") (values ", " ", & " " & "))
              (t (values ", " ", " ", ")))
      (loop for s in strings
            for i from 0
            do (when (> i 0)
                 (push (cons "literal" (cond ((= n 2) pair)
                                             ((= i (1- n)) last)
                                             (t middle)))
                       parts))
               (push (cons "element" s) parts)))
    (nreverse parts)))

(defun intl-string-list (iterable)
  "The strings of ITERABLE (a TypeError for another element)."
  (if (eq iterable :undefined)
      '()
      (let ((out '()))
        (do-iterator (v iterable)
          (unless (js-string-p v)
            (throw-type-error "Iterable yielded ~A which is not a string" (display v)))
          (push (flat v) out))
        (nreverse out))))

;;; ---- segmentation

(defun intl-code-point-at (s i)
  "Two values: the code point of S at I and the index after it."
  (let ((c (char-code (char s i))))
    (if (and (<= #xD800 c #xDBFF) (< (1+ i) (length s))
             (<= #xDC00 (char-code (char s (1+ i))) #xDFFF))
        (values (+ #x10000 (ash (- c #xD800) 10) (- (char-code (char s (1+ i))) #xDC00)) (+ i 2))
        (values c (1+ i)))))

(defun intl-extend-p (cp)
  "True for a code point that continues a grapheme cluster."
  (or (<= #x300 cp #x36F) (<= #x1AB0 cp #x1AFF) (<= #x1DC0 cp #x1DFF) (<= #x20D0 cp #x20FF)
      (<= #xFE00 cp #xFE0F) (<= #xFE20 cp #xFE2F) (= cp #x200C) (<= #x1F3FB cp #x1F3FF)
      (<= #xE0020 cp #xE007F) (<= #xE0100 cp #xE01EF)
      (<= #x3099 cp #x309A) (<= #xFF9E cp #xFF9F)
      (and (>= cp #x300) (< cp #x30000) (not (surrogate-code-p cp))
           (/= 0 (logand (code-info cp) #xFF)))))

(defun intl-grapheme-end (s start)
  "The index after the grapheme cluster of S that starts at START."
  (let ((n (length s)))
    (multiple-value-bind (cp i) (intl-code-point-at s start)
      (cond ((and (= cp 13) (< i n) (char= (char s i) (code-char 10))) (1+ i))
            ((< cp 32) i)
            (t
             (let ((regional (<= #x1F1E6 cp #x1F1FF))
                   (prev cp))
               (loop
                 (when (>= i n) (return i))
                 (multiple-value-bind (next j) (intl-code-point-at s i)
                   (cond ((intl-extend-p next) (setf i j))
                         ((= next #x200D)
                          (setf i j)
                          (when (< i n)
                            (multiple-value-bind (after k) (intl-code-point-at s i)
                              (when (>= after #x2190) (setf i k prev after)))))
                         ((and regional (<= #x1F1E6 next #x1F1FF))
                          (setf regional nil i j))
                         ;; Hangul syllables made of jamo
                         ((and (or (<= #x1100 prev #x115F))
                               (or (<= #x1100 next #x11A7) (<= #xAC00 next #xD7A3)))
                          (setf i j prev next))
                         ((and (or (<= #x1160 prev #x11FF) (<= #xAC00 prev #xD7A3))
                               (<= #x1160 next #x11FF))
                          (setf i j prev next))
                         (t (return i)))))))))))

(defun intl-word-class (cp)
  (cond ((or (= cp 32) (<= 9 cp 13) (= cp #xA0) (= cp #x3000) (<= #x2000 cp #x200A)) :space)
        ((<= 48 cp 57) :number)
        ((or (<= 65 cp 90) (<= 97 cp 122) (= cp 95)) :word)
        ((< cp #xC0) :other)
        ((<= #x3040 cp #x309F) :hiragana)
        ((or (<= #x30A0 cp #x30FF) (<= #xFF66 cp #xFF9F)) (if (= cp #x30FB) :other :katakana))
        ((or (<= #x3400 cp #x9FFF) (<= #xF900 cp #xFAFF) (<= #x20000 cp #x2FFFF) (= cp #x3005))
         :kanji)
        ((or (<= #x2000 cp #x2BFF) (<= #x3000 cp #x303F) (<= #xFF00 cp #xFF0F)
             (<= #xFF1A cp #xFF20) (<= #xFF3B cp #xFF40) (<= #xFF5B cp #xFF65) (= cp #xD7) (= cp #xF7)
             (>= cp #x1F000))
         :other)
        ((<= #xFF10 cp #xFF19) :number)
        (t :word)))

(defun intl-word-end (s start)
  "Two values: the index after the word-level segment of S that starts at
START, and whether the segment is word-like."
  (let ((n (length s)))
    (multiple-value-bind (cp i) (intl-code-point-at s start)
      (let ((class (intl-word-class cp)))
        (case class
          (:other (values (intl-grapheme-end s start) nil))
          (t
           (loop
             (when (>= i n) (return))
             (multiple-value-bind (next j) (intl-code-point-at s i)
               (let ((c (intl-word-class next)))
                 (cond ((eq c class) (setf i j))
                       ((and (member class '(:word :number)) (member c '(:word :number)))
                        (setf i j))
                       ((intl-extend-p next) (setf i j))
                       ;; don't, 3.14, 1,000
                       ((and (member class '(:word :number))
                             (member next '(39 46 44 #x2019))
                             (< j n)
                             (member (intl-word-class (intl-code-point-at s j)) '(:word :number))
                             (or (eq class :number) (member next '(39 #x2019))))
                        (setf i j))
                       (t (return))))))
           (values i (not (eq class :space)))))))))

(defun intl-sentence-end (s start)
  (let ((n (length s)) (i start))
    (flet ((spaces ()
             (loop while (and (< i n) (eq (intl-word-class (char-code (char s i))) :space)
                              (not (member (char-code (char s i)) '(10 13))))
                   do (incf i))))
      (loop
        (when (>= i n) (return n))
        (let ((c (char-code (char s i))))
          (incf i)
          (cond ((member c '(10 13))
                 (when (and (= c 13) (< i n) (= (char-code (char s i)) 10)) (incf i))
                 (return i))
                ((member c '(#x3002 #xFF01 #xFF1F #xFF0E))
                 (loop while (and (< i n) (member (char-code (char s i))
                                                  '(#x300D #x300F #xFF09 #x3002 #xFF01 #xFF1F)))
                       do (incf i))
                 (spaces)
                 (return i))
                ((member c '(46 33 63))
                 (loop while (and (< i n) (member (char-code (char s i)) '(46 33 63 34 39 41 93 #x201D #x2019)))
                       do (incf i))
                 (when (or (>= i n) (eq (intl-word-class (char-code (char s i))) :space))
                   (spaces)
                   (when (or (>= i n) (/= c 46)
                             (not (<= 97 (char-code (char s i)) 122)))
                     (return i))))))))))

(defun intl-segment-end (s start granularity)
  "Two values: the end of the segment of S at START and whether it is word-like."
  (cond ((string= granularity "word") (intl-word-end s start))
        ((string= granularity "sentence") (values (intl-sentence-end s start) nil))
        (t (values (intl-grapheme-end s start) nil))))

(defun intl-segment-object (s start end word-like granularity)
  (intl-object "segment" (subseq s start end)
               "index" start
               "input" s
               "isWordLike" (if (string= granularity "word") (and word-like t) '%skip)))

;;; ---- display names

(defvar *intl-language-names*
  '(("en" "English" "英語") ("ja" "Japanese" "日本語") ("zh" "Chinese" "中国語")
    ("ko" "Korean" "韓国語") ("fr" "French" "フランス語") ("de" "German" "ドイツ語")
    ("es" "Spanish" "スペイン語") ("it" "Italian" "イタリア語") ("pt" "Portuguese" "ポルトガル語")
    ("ru" "Russian" "ロシア語") ("ar" "Arabic" "アラビア語") ("hi" "Hindi" "ヒンディー語")
    ("nl" "Dutch" "オランダ語") ("sv" "Swedish" "スウェーデン語") ("pl" "Polish" "ポーランド語")
    ("tr" "Turkish" "トルコ語") ("vi" "Vietnamese" "ベトナム語") ("th" "Thai" "タイ語")
    ("id" "Indonesian" "インドネシア語") ("uk" "Ukrainian" "ウクライナ語")
    ("he" "Hebrew" "ヘブライ語") ("el" "Greek" "ギリシャ語")))

(defvar *intl-region-names*
  '(("US" "United States" "アメリカ合衆国") ("JP" "Japan" "日本") ("GB" "United Kingdom" "イギリス")
    ("CN" "China" "中国") ("KR" "South Korea" "韓国") ("FR" "France" "フランス")
    ("DE" "Germany" "ドイツ") ("ES" "Spain" "スペイン") ("IT" "Italy" "イタリア")
    ("CA" "Canada" "カナダ") ("AU" "Australia" "オーストラリア") ("IN" "India" "インド")
    ("BR" "Brazil" "ブラジル") ("RU" "Russia" "ロシア") ("TW" "Taiwan" "台湾")
    ("MX" "Mexico" "メキシコ") ("NL" "Netherlands" "オランダ") ("SE" "Sweden" "スウェーデン")
    ("CH" "Switzerland" "スイス") ("HK" "Hong Kong SAR China" "中華人民共和国香港特別行政区")
    ("SG" "Singapore" "シンガポール")))

(defvar *intl-script-names*
  '(("Latn" "Latin" "ラテン文字") ("Jpan" "Japanese" "日本語の文字") ("Hans" "Simplified Han" "簡体字")
    ("Hant" "Traditional Han" "繁体字") ("Cyrl" "Cyrillic" "キリル文字") ("Arab" "Arabic" "アラビア文字")
    ("Kore" "Korean" "韓国語の文字") ("Hira" "Hiragana" "ひらがな") ("Kana" "Katakana" "カタカナ")))

(defun intl-display-name (dn code)
  (let* ((o (intl-opts dn))
         (type (getf o :type))
         (ja (eq (intl-lang dn) :ja))
         (code (to-string code)))
    (flet ((look (table key)
             (let ((e (assoc key table :test #'string=)))
               (and e (if ja (third e) (second e))))))
      (let ((name
              (cond ((string= type "language")
                     (let* ((parsed (intl-parse-tag code))
                            (language (look *intl-language-names* (getf parsed :language)))
                            (region (and (getf parsed :region)
                                         (look *intl-region-names* (getf parsed :region)))))
                       (setf code (intl-tag-string parsed))
                       (cond ((null language) nil)
                             ((string= code "en-US") (if ja "アメリカ英語" "American English"))
                             ((string= code "en-GB") (if ja "イギリス英語" "British English"))
                             (region (strcat language " (" region ")"))
                             ((getf parsed :region) nil)
                             (t language))))
                    ((string= type "region")
                     (unless (or (and (= (length code) 2) (intl-alpha-p code))
                                 (and (= (length code) 3) (intl-digits-p code)))
                       (throw-range-error "Invalid argument to Intl.DisplayNames.prototype.of"))
                     (setf code (intl-upper code))
                     (look *intl-region-names* code))
                    ((string= type "script")
                     (unless (and (= (length code) 4) (intl-alpha-p code))
                       (throw-range-error "Invalid argument to Intl.DisplayNames.prototype.of"))
                     (setf code (strcat (intl-upper (subseq code 0 1)) (intl-lower (subseq code 1))))
                     (look *intl-script-names* code))
                    ((string= type "currency")
                     (unless (and (= (length code) 3) (intl-alpha-p code))
                       (throw-range-error "Invalid argument to Intl.DisplayNames.prototype.of"))
                     (setf code (intl-upper code))
                     (look *intl-currency-names* code))
                    (t nil))))
        (cond (name name)
              ((string= (getf o :fallback) "none") :undefined)
              (t code))))))

;;; ---- Intl.Locale

(defvar *intl-likely-subtags*
  '(("en" "Latn" "US") ("ja" "Jpan" "JP") ("zh" "Hans" "CN") ("ko" "Kore" "KR")
    ("fr" "Latn" "FR") ("de" "Latn" "DE") ("es" "Latn" "ES") ("it" "Latn" "IT")
    ("pt" "Latn" "BR") ("ru" "Cyrl" "RU") ("ar" "Arab" "EG") ("hi" "Deva" "IN")
    ("th" "Thai" "TH") ("vi" "Latn" "VN") ("id" "Latn" "ID") ("nl" "Latn" "NL")
    ("pl" "Latn" "PL") ("tr" "Latn" "TR") ("sv" "Latn" "SE") ("uk" "Cyrl" "UA")
    ("he" "Hebr" "IL") ("el" "Grek" "GR")))

(defvar *intl-locale-keywords*
  '(("ca" . :calendar) ("co" . :collation) ("hc" . :hour-cycle) ("kf" . :case-first)
    ("kn" . :numeric) ("nu" . :numbering-system)))

(defun intl-locale-string (locale &optional (extensions t))
  "The tag of the Intl.Locale object LOCALE."
  (let* ((o (intl-opts locale))
         (base (intl-tag-string (list :language (getf o :language) :script (getf o :script)
                                      :region (getf o :region) :variants (getf o :variants))))
         (keywords (loop for (key . name) in *intl-locale-keywords*
                         for v = (getf o name)
                         when v append (if (and (string= key "kn") (string= v "true"))
                                           (list key)
                                           (list key v)))))
    (if extensions
        (intl-join (append (list base)
                           (and keywords (cons "u" keywords))
                           (getf o :other-extensions))
                   "-")
        base)))

(defun intl-init-locale (locale tag options)
  (unless (or (js-string-p tag) (js-object-p tag))
    (throw-type-error "First argument to Intl.Locale constructor can't be empty or missing"))
  (let* ((parsed (intl-parse-tag (if (and (js-intl-p tag) (eq (intl-kind tag) :locale))
                                     (intl-locale-string tag)
                                     (to-string tag))))
         (opts (intl-options options))
         (o (list :language (getf parsed :language) :script (getf parsed :script)
                  :region (getf parsed :region) :variants (getf parsed :variants)))
         (extensions (getf parsed :extensions))
         (other '()))
    ;; the -u- keywords
    (loop while extensions
          do (let ((singleton (pop extensions)))
               (if (string= singleton "u")
                   (let ((key nil) (values '()))
                     (flet ((flush ()
                              (when key
                                (let ((name (cdr (assoc key *intl-locale-keywords* :test #'string=))))
                                  (if name
                                      (unless (getf o name)
                                        (setf (getf o name)
                                              (if values (intl-join (reverse values) "-") "true")))
                                      (setf other (append other (list key) (reverse values))))))))
                       (loop while (and extensions (> (length (first extensions)) 1))
                             do (let ((p (pop extensions)))
                                  (if (= (length p) 2)
                                      (progn (flush) (setf key p values '()))
                                      (push p values))))
                       (flush)))
                   (progn
                     (setf other (append other (list singleton)))
                     (loop while (and extensions (> (length (first extensions)) 1))
                           do (setf other (append other (list (pop extensions)))))))))
    (when other (setf (getf o :other-extensions) other))
    (let ((language (intl-option opts "language"))
          (script (intl-option opts "script"))
          (region (intl-option opts "region")))
      (when language
        (unless (and (intl-alpha-p language) (or (<= 2 (length language) 3) (<= 5 (length language) 8)))
          (throw-range-error "Incorrect locale information provided"))
        (setf (getf o :language) (intl-lower language)))
      (when script
        (unless (and (= (length script) 4) (intl-alpha-p script))
          (throw-range-error "Incorrect locale information provided"))
        (setf (getf o :script) (strcat (intl-upper (subseq script 0 1)) (intl-lower (subseq script 1)))))
      (when region
        (unless (or (and (= (length region) 2) (intl-alpha-p region))
                    (and (= (length region) 3) (intl-digits-p region)))
          (throw-range-error "Incorrect locale information provided"))
        (setf (getf o :region) (intl-upper region))))
    (flet ((kw (key name allowed)
             (let ((v (intl-option opts name allowed)))
               (when v (setf (getf o key) (intl-lower v))))))
      (kw :calendar "calendar" nil)
      (kw :collation "collation" nil)
      (kw :hour-cycle "hourCycle" '("h11" "h12" "h23" "h24"))
      (kw :case-first "caseFirst" '("upper" "lower" "false"))
      (let ((numeric (intl-boolean-option opts "numeric")))
        (unless (eq numeric :undefined)
          (setf (getf o :numeric) (if numeric "true" "false"))))
      (kw :numbering-system "numberingSystem" nil))
    (setf (intl-kind locale) :locale
          (intl-opts locale) o
          (intl-locale locale) (intl-tag-string o nil))
    locale))

;;; ---- the Intl object

(defmacro define-intl-class ((intl realm name kind length &key callable) (object locales options)
                             &body init)
  "Define the constructor Intl.NAME, whose objects are JS-INTL structures
of KIND initialized by INIT.  Returns the prototype object."
  `(intl-make-class ,intl ,realm ,name ,kind ,length ,callable
                    (lambda (,object ,locales ,options)
                      (declare (ignorable ,locales ,options))
                      ,@init)))

(defun intl-make-class (intl realm name kind length callable init)
  (let* ((proto (make-object))
         (intrinsic-key (intern (concatenate 'string "INTL-" (symbol-name kind)) :keyword))
         (ctor (make-native-constructor
                name length
                (native (new-target locales options &fn fn)
                  (when (and (eq new-target :undefined) (not callable))
                    (throw-type-error "Constructor Intl.~A requires 'new'" name))
                  (let* ((nt (if (eq new-target :undefined) fn new-target))
                         (p (if (eq nt fn) proto (get-prototype-from-constructor nt intrinsic-key)))
                         (object (make-js-intl :shape (root-shape p) :slots +no-slots+ :kind kind)))
                    (funcall init object locales options)
                    object))
                proto)))
    (setf (intrinsic intrinsic-key realm) proto)
    (put proto *symbol-to-string-tag* (strcat "Intl." name) +attr-configurable+)
    (put intl name ctor)
    (unless (eq kind :locale)
      (defnative ctor "supportedLocalesOf" 1 (this locales options)
        (intl-supported-locales locales options)))
    proto))

(defun intl-number-receiver (this name)
  (cond ((numberp this) this)
        ((js-bigint-p this) this)
        ((and (js-wrapper-p this)
              (or (numberp (wrapper-value this)) (js-bigint-p (wrapper-value this))))
         (wrapper-value this))
        (t (throw-type-error "~A requires that 'this' be a Number" name))))

(define-realm-initializer init-intl (realm)
  (let ((intl (make-object)))
    (defglobal "Intl" intl)
    (setf (intrinsic :intl realm) intl)
    (put intl *symbol-to-string-tag* "Intl" +attr-configurable+)
    (defnative intl "getCanonicalLocales" 1 (this locales)
      (make-array-from-list (intl-canonicalize-locale-list locales)))
    (defnative intl "supportedValuesOf" 1 (this key)
      (let ((k (to-string key)))
        (make-array-from-list
         (cond ((string= k "calendar") (list "gregory"))
               ((string= k "collation") (list "default"))
               ((string= k "currency")
                (sort (mapcar #'first *intl-currency-symbols*) #'string<))
               ((string= k "numberingSystem") (list "latn"))
               ((string= k "timeZone")
                (sort (remove-if (lambda (z) (member z '("GMT" "Etc/UTC" "Etc/GMT" "Asia/Calcutta")
                                                     :test #'string=))
                                 (mapcar #'car *intl-fixed-zones*))
                      #'string<))
               ((string= k "unit") (sort (mapcar #'first *intl-units*) #'string<))
               (t (throw-range-error "Invalid key : ~A" k))))))

    ;; ---- DateTimeFormat
    (let ((proto (define-intl-class (intl realm "DateTimeFormat" :date-time-format 0 :callable t)
                     (object locales options)
                   (intl-init-date-time-format object locales options :any :date))))
      (defgetter proto "format" (this)
        (let ((dtf (intl-this this :date-time-format "DateTimeFormat.prototype.format")))
          (or (intl-bound dtf)
              (setf (intl-bound dtf)
                    (make-native-function
                     "" 1
                     (native (self date)
                       (intl-parts-string (intl-dtf-parts dtf (intl-date-argument date)))))))))
      (defnative proto "formatToParts" 1 (this date)
        (let ((dtf (intl-this this :date-time-format "DateTimeFormat.prototype.formatToParts")))
          (intl-parts-array (intl-dtf-parts dtf (intl-date-argument date)))))
      (flet ((range (this start end)
               (let ((dtf (intl-this this :date-time-format "DateTimeFormat.prototype.formatRange")))
                 (when (or (eq start :undefined) (eq end :undefined))
                   (throw-type-error "startDate or endDate cannot be undefined"))
                 (let* ((x (intl-date-argument start))
                        (y (intl-date-argument end))
                        (a (intl-dtf-parts dtf x))
                        (b (intl-dtf-parts dtf y)))
                   (if (string= (intl-parts-string a) (intl-parts-string b))
                       (mapcar (lambda (p) (list (car p) (cdr p) "source" "shared")) a)
                       (append (mapcar (lambda (p) (list (car p) (cdr p) "source" "startRange")) a)
                               (list (list "literal"
                                           (if (eq (intl-lang dtf) :ja)
                                               "～"
                                               (intl-string (list (code-char #x2009) (code-char #x2013)
                                                                  (code-char #x2009))))
                                           "source" "shared"))
                               (mapcar (lambda (p) (list (car p) (cdr p) "source" "endRange")) b)))))))
        (defnative proto "formatRange" 2 (this start end)
          (intl-parts-string (range this start end)))
        (defnative proto "formatRangeToParts" 2 (this start end)
          (intl-parts-array (range this start end))))
      (defnative proto "resolvedOptions" 0 (this)
        (intl-dtf-resolved-options
         (intl-this this :date-time-format "DateTimeFormat.prototype.resolvedOptions"))))

    ;; ---- NumberFormat
    (let ((proto (define-intl-class (intl realm "NumberFormat" :number-format 0 :callable t)
                     (object locales options)
                   (intl-init-number-format object locales options))))
      (defgetter proto "format" (this)
        (let ((nf (intl-this this :number-format "NumberFormat.prototype.format")))
          (or (intl-bound nf)
              (setf (intl-bound nf)
                    (make-native-function
                     "" 1
                     (native (self value)
                       (intl-parts-string (intl-nf-parts nf (intl-number-argument value)))))))))
      (defnative proto "formatToParts" 1 (this value)
        (let ((nf (intl-this this :number-format "NumberFormat.prototype.formatToParts")))
          (intl-parts-array (intl-nf-parts nf (intl-number-argument value)))))
      (flet ((range (this start end)
               (let ((nf (intl-this this :number-format "NumberFormat.prototype.formatRange")))
                 (when (or (eq start :undefined) (eq end :undefined))
                   (throw-type-error "start or end cannot be undefined"))
                 (let ((x (intl-number-argument start))
                       (y (intl-number-argument end)))
                   (when (or (and (floatp x) (nan-p x)) (and (floatp y) (nan-p y)))
                     (throw-range-error "Invalid number range"))
                   (let ((a (intl-nf-parts nf x))
                         (b (intl-nf-parts nf y)))
                     (if (string= (intl-parts-string a) (intl-parts-string b))
                         (cons (list "approximatelySign" "~" "source" "shared")
                               (mapcar (lambda (p) (list (car p) (cdr p) "source" "shared")) a))
                         (append (mapcar (lambda (p) (list (car p) (cdr p) "source" "startRange")) a)
                                 (list (list "literal"
                                             (if (eq (intl-lang nf) :ja) "～" "–")
                                             "source" "shared"))
                                 (mapcar (lambda (p) (list (car p) (cdr p) "source" "endRange")) b))))))))
        (defnative proto "formatRange" 2 (this start end)
          (intl-parts-string (range this start end)))
        (defnative proto "formatRangeToParts" 2 (this start end)
          (intl-parts-array (range this start end))))
      (defnative proto "resolvedOptions" 0 (this)
        (intl-nf-resolved-options
         (intl-this this :number-format "NumberFormat.prototype.resolvedOptions"))))

    ;; ---- Collator
    (let ((proto (define-intl-class (intl realm "Collator" :collator 0 :callable t)
                     (object locales options)
                   (intl-init-collator object locales options))))
      (defgetter proto "compare" (this)
        (let ((collator (intl-this this :collator "Collator.prototype.compare")))
          (or (intl-bound collator)
              (setf (intl-bound collator)
                    (make-native-function
                     "" 2
                     (native (self x y)
                       (let ((a (to-string x)) (b (to-string y)))
                         (intl-collator-compare collator a b))))))))
      (defnative proto "resolvedOptions" 0 (this)
        (let* ((collator (intl-this this :collator "Collator.prototype.resolvedOptions"))
               (o (intl-opts collator)))
          (intl-object "locale" (intl-locale collator)
                       "usage" (getf o :usage)
                       "sensitivity" (getf o :sensitivity)
                       "ignorePunctuation" (getf o :ignore-punctuation)
                       "collation" "default"
                       "numeric" (getf o :numeric)
                       "caseFirst" (getf o :case-first)))))

    ;; ---- PluralRules
    (let ((proto (define-intl-class (intl realm "PluralRules" :plural-rules 0)
                     (object locales options)
                   (multiple-value-bind (locale lang) (intl-resolve-locale locales)
                     (let* ((opts (intl-options options))
                            (type (intl-option opts "type" '("cardinal" "ordinal") "cardinal"))
                            (digits (intl-opts (intl-init-number-format
                                                (make-js-intl :shape (realm-object-shape realm))
                                                :undefined
                                                (if opts
                                                    (intl-object
                                                     "minimumIntegerDigits" (js-get opts (key "minimumIntegerDigits"))
                                                     "minimumFractionDigits" (js-get opts (key "minimumFractionDigits"))
                                                     "maximumFractionDigits" (js-get opts (key "maximumFractionDigits"))
                                                     "minimumSignificantDigits" (js-get opts (key "minimumSignificantDigits"))
                                                     "maximumSignificantDigits" (js-get opts (key "maximumSignificantDigits")))
                                                    :undefined)))))
                       (setf (intl-locale object) (subseq locale 0 (or (position #\- locale)
                                                                         (length locale)))
                             (intl-lang object) lang
                             (intl-opts object) (list* :type type digits)))))))
      (defnative proto "select" 1 (this value)
        (let ((pr (intl-this this :plural-rules "PluralRules.prototype.select")))
          (intl-plural-category (intl-lang pr) (getf (intl-opts pr) :type) (to-number value))))
      (defnative proto "selectRange" 2 (this start end)
        (let ((pr (intl-this this :plural-rules "PluralRules.prototype.selectRange")))
          (when (or (eq start :undefined) (eq end :undefined))
            (throw-type-error "start or end cannot be undefined"))
          (let ((x (to-number start)) (y (to-number end)))
            (when (or (nan-p x) (nan-p y)) (throw-range-error "Invalid number range"))
            (intl-plural-category (intl-lang pr) (getf (intl-opts pr) :type) y))))
      (defnative proto "resolvedOptions" 0 (this)
        (let* ((pr (intl-this this :plural-rules "PluralRules.prototype.resolvedOptions"))
               (o (intl-opts pr)))
          (flet ((opt (key) (let ((v (getf o key '%skip))) (if (null v) '%skip v))))
            (intl-object "locale" (intl-locale pr)
                         "type" (getf o :type)
                         "minimumIntegerDigits" (getf o :min-int)
                         "minimumFractionDigits" (opt :min-frac)
                         "maximumFractionDigits" (opt :max-frac)
                         "minimumSignificantDigits" (opt :min-sig)
                         "maximumSignificantDigits" (opt :max-sig)
                         "pluralCategories"
                         (make-array-from-list
                          (cond ((eq (intl-lang pr) :ja) (list "other"))
                                ((string= (getf o :type) "ordinal") (list "few" "one" "two" "other"))
                                (t (list "one" "other"))))
                         "roundingIncrement" 1
                         "roundingMode" "halfExpand"
                         "roundingPriority" "auto"
                         "trailingZeroDisplay" "auto")))))

    ;; ---- RelativeTimeFormat
    (let ((proto (define-intl-class (intl realm "RelativeTimeFormat" :relative-time-format 0)
                     (object locales options)
                   (multiple-value-bind (locale lang) (intl-resolve-locale locales)
                     (let ((opts (intl-options options)))
                       (intl-option opts "localeMatcher" '("lookup" "best fit"))
                       (intl-option opts "numberingSystem")
                       (setf (intl-locale object) locale
                             (intl-lang object) lang
                             (intl-opts object)
                             (list :style (intl-option opts "style" '("long" "short" "narrow") "long")
                                   :numeric (intl-option opts "numeric" '("always" "auto") "always"))))))))
      (defnative proto "format" 2 (this value unit)
        (intl-parts-string
         (intl-relative-parts (intl-this this :relative-time-format "RelativeTimeFormat.prototype.format")
                              value unit)))
      (defnative proto "formatToParts" 2 (this value unit)
        (intl-parts-array
         (intl-relative-parts (intl-this this :relative-time-format
                                         "RelativeTimeFormat.prototype.formatToParts")
                              value unit)))
      (defnative proto "resolvedOptions" 0 (this)
        (let ((rtf (intl-this this :relative-time-format "RelativeTimeFormat.prototype.resolvedOptions")))
          (intl-object "locale" (intl-locale rtf)
                       "style" (getf (intl-opts rtf) :style)
                       "numeric" (getf (intl-opts rtf) :numeric)
                       "numberingSystem" "latn"))))

    ;; ---- ListFormat
    (let ((proto (define-intl-class (intl realm "ListFormat" :list-format 0)
                     (object locales options)
                   (multiple-value-bind (locale lang) (intl-resolve-locale locales)
                     (let ((opts (cond ((eq options :undefined) nil)
                                       ((js-object-p options) options)
                                       (t (throw-type-error "Incorrect ListFormat information provided")))))
                       (intl-option opts "localeMatcher" '("lookup" "best fit"))
                       (setf (intl-locale object) locale
                             (intl-lang object) lang
                             (intl-opts object)
                             (list :type (intl-option opts "type" '("conjunction" "disjunction" "unit")
                                                      "conjunction")
                                   :style (intl-option opts "style" '("long" "short" "narrow") "long"))))))))
      (defnative proto "format" 1 (this list)
        (let ((lf (intl-this this :list-format "ListFormat.prototype.format")))
          (intl-parts-string (intl-list-parts lf (intl-string-list list)))))
      (defnative proto "formatToParts" 1 (this list)
        (let ((lf (intl-this this :list-format "ListFormat.prototype.formatToParts")))
          (intl-parts-array (intl-list-parts lf (intl-string-list list)))))
      (defnative proto "resolvedOptions" 0 (this)
        (let ((lf (intl-this this :list-format "ListFormat.prototype.resolvedOptions")))
          (intl-object "locale" (intl-locale lf)
                       "type" (getf (intl-opts lf) :type)
                       "style" (getf (intl-opts lf) :style)))))

    ;; ---- Segmenter
    (let ((proto (define-intl-class (intl realm "Segmenter" :segmenter 0)
                     (object locales options)
                   (multiple-value-bind (locale lang) (intl-resolve-locale locales)
                     (let ((opts (cond ((eq options :undefined) nil)
                                       ((js-object-p options) options)
                                       (t (throw-type-error "Incorrect Segmenter information provided")))))
                       (intl-option opts "localeMatcher" '("lookup" "best fit"))
                       (setf (intl-locale object) locale
                             (intl-lang object) lang
                             (intl-opts object)
                             (list :granularity
                                   (intl-option opts "granularity" '("grapheme" "word" "sentence")
                                                "grapheme")))))))
          (segments-proto (make-object))
          (iterator-proto (make-object (realm-iterator-prototype realm))))
      (defnative proto "segment" 1 (this string)
        (let ((segmenter (intl-this this :segmenter "Segmenter.prototype.segment"))
              (s (to-string string)))
          (ensure-unicode-tables)
          (make-js-intl :shape (root-shape segments-proto) :slots +no-slots+ :kind :segments
                        :opts (list :string s
                                    :granularity (getf (intl-opts segmenter) :granularity)))))
      (defnative proto "resolvedOptions" 0 (this)
        (let ((segmenter (intl-this this :segmenter "Segmenter.prototype.resolvedOptions")))
          (intl-object "locale" (intl-locale segmenter)
                       "granularity" (getf (intl-opts segmenter) :granularity))))
      (defnative segments-proto "containing" 1 (this index)
        (let* ((segments (intl-this this :segments "%Segments.prototype%.containing"))
               (s (getf (intl-opts segments) :string))
               (granularity (getf (intl-opts segments) :granularity))
               (n (to-integer-or-infinity index)))
          (if (or (not (integerp n)) (< n 0) (>= n (length s)))
              :undefined
              (let ((start 0))
                (loop
                  (multiple-value-bind (end word-like) (intl-segment-end s start granularity)
                    (when (< n end)
                      (return (intl-segment-object s start end word-like granularity)))
                    (setf start end)))))))
      (defnative segments-proto *symbol-iterator* 0 (this)
        (let ((segments (intl-this this :segments "%Segments.prototype%[Symbol.iterator]")))
          (make-js-intl :shape (root-shape iterator-proto) :slots +no-slots+
                        :kind :segment-iterator
                        :opts (list :string (getf (intl-opts segments) :string)
                                    :granularity (getf (intl-opts segments) :granularity)
                                    :position 0))))
      (defnative iterator-proto "next" 0 (this)
        (let* ((iterator (intl-this this :segment-iterator "%SegmentIterator.prototype%.next"))
               (s (getf (intl-opts iterator) :string))
               (granularity (getf (intl-opts iterator) :granularity))
               (start (getf (intl-opts iterator) :position)))
          (if (>= start (length s))
              (make-iter-result :undefined t)
              (multiple-value-bind (end word-like) (intl-segment-end s start granularity)
                (setf (getf (intl-opts iterator) :position) end)
                (make-iter-result (intl-segment-object s start end word-like granularity) nil)))))
      (put iterator-proto *symbol-to-string-tag* "Segmenter String Iterator" +attr-configurable+))

    ;; ---- DisplayNames
    (let ((proto (define-intl-class (intl realm "DisplayNames" :display-names 2)
                     (object locales options)
                   (multiple-value-bind (locale lang) (intl-resolve-locale locales)
                     (unless (js-object-p options)
                       (throw-type-error "Incorrect DisplayNames information provided"))
                     (intl-option options "localeMatcher" '("lookup" "best fit"))
                     (let ((style (intl-option options "style" '("narrow" "short" "long") "long"))
                           (type (intl-option options "type"
                                              '("language" "region" "script" "currency" "calendar"
                                                "dateTimeField")))
                           (fallback (intl-option options "fallback" '("code" "none") "code"))
                           (language-display (intl-option options "languageDisplay"
                                                          '("dialect" "standard") "dialect")))
                       (unless type (throw-type-error "Required option \"type\" must be provided"))
                       (setf (intl-locale object) locale
                             (intl-lang object) lang
                             (intl-opts object)
                             (list :style style :type type :fallback fallback
                                   :language-display language-display)))))))
      (defnative proto "of" 1 (this code)
        (intl-display-name (intl-this this :display-names "DisplayNames.prototype.of") code))
      (defnative proto "resolvedOptions" 0 (this)
        (let* ((dn (intl-this this :display-names "DisplayNames.prototype.resolvedOptions"))
               (o (intl-opts dn)))
          (intl-object "locale" (intl-locale dn)
                       "style" (getf o :style)
                       "type" (getf o :type)
                       "fallback" (getf o :fallback)
                       "languageDisplay" (if (string= (getf o :type) "language")
                                             (getf o :language-display)
                                             '%skip)))))

    ;; ---- Locale
    (let ((proto (define-intl-class (intl realm "Locale" :locale 1)
                     (object tag options)
                   (intl-init-locale object tag options))))
      (flet ((locale-of (this name)
               (intl-this this :locale (strcat "Locale.prototype." name))))
        (defnative proto "toString" 0 (this)
          (intl-locale-string (locale-of this "toString")))
        (defgetter proto "baseName" (this)
          (intl-locale-string (locale-of this "baseName") nil))
        (macrolet ((field (name key)
                     `(defgetter proto ,name (this)
                        (or (getf (intl-opts (locale-of this ,name)) ,key) :undefined))))
          (field "language" :language)
          (field "script" :script)
          (field "region" :region)
          (field "calendar" :calendar)
          (field "collation" :collation)
          (field "hourCycle" :hour-cycle)
          (field "caseFirst" :case-first)
          (field "numberingSystem" :numbering-system))
        (defgetter proto "numeric" (this)
          (equal (getf (intl-opts (locale-of this "numeric")) :numeric) "true"))
        (labels ((maximal (language script region)
                   ;; the likely script and region of a language
                   (let ((likely (assoc language *intl-likely-subtags* :test #'string=)))
                     (if (null likely)
                         (values script region)
                         (let* ((chinese (string= language "zh"))
                                (s (or script
                                       (if (and chinese (member region '("TW" "HK" "MO") :test #'equal))
                                           "Hant"
                                           (second likely))))
                                (r (or region
                                       (if (and chinese (string= s "Hant")) "TW" (third likely)))))
                           (values s r)))))
                 (derive (this name maximize)
                   (let* ((locale (locale-of this name))
                          (o (copy-list (intl-opts locale)))
                          (language (getf o :language)))
                     (multiple-value-bind (script region)
                         (maximal language (getf o :script) (getf o :region))
                       (if maximize
                           (setf (getf o :script) script (getf o :region) region)
                           (flet ((same (s r)
                                    (multiple-value-bind (s2 r2) (maximal language s r)
                                      (and (equal s2 script) (equal r2 region)))))
                             (cond ((same nil nil) (setf (getf o :script) nil (getf o :region) nil))
                                   ((same nil region) (setf (getf o :script) nil (getf o :region) region))
                                   ((same script nil) (setf (getf o :script) script (getf o :region) nil))
                                   (t (setf (getf o :script) script (getf o :region) region))))))
                     (make-js-intl :shape (root-shape proto) :slots +no-slots+ :kind :locale
                                   :opts o :locale (intl-tag-string o nil)))))
          (defnative proto "maximize" 0 (this) (derive this "maximize" t))
          (defnative proto "minimize" 0 (this) (derive this "minimize" nil)))
        (defnative proto "getTextInfo" 0 (this)
          (let ((language (getf (intl-opts (locale-of this "getTextInfo")) :language)))
            (intl-object "direction"
                         (if (member language '("ar" "he" "fa" "ur") :test #'string=) "rtl" "ltr"))))
        (defnative proto "getCalendars" 0 (this)
          (locale-of this "getCalendars")
          (make-array-from-list (list "gregory")))
        (defnative proto "getNumberingSystems" 0 (this)
          (locale-of this "getNumberingSystems")
          (make-array-from-list (list "latn")))
        (defnative proto "getHourCycles" 0 (this)
          (make-array-from-list
           (list (if (string= (getf (intl-opts (locale-of this "getHourCycles")) :language) "ja")
                     "h23"
                     "h12"))))
        (defnative proto "getWeekInfo" 0 (this)
          (locale-of this "getWeekInfo")
          (intl-object "firstDay" 7 "weekend" (make-array-from-list (list 6 7)) "minimalDays" 1))))

    ;; ---- the methods of other built-ins that use Intl: replaced when
    ;; they are there already
    (let ((number-proto (realm-number-prototype realm))
          (bigint-proto (realm-bigint-prototype realm))
          (string-proto (realm-string-prototype realm)))
      (when (get-slot-value number-proto "toLocaleString")
        (defnative number-proto "toLocaleString" 0 (this locales options)
          (intl-format-number (intl-number-receiver this "Number.prototype.toLocaleString")
                              locales options)))
      (when (get-slot-value bigint-proto "toLocaleString")
        (defnative bigint-proto "toLocaleString" 0 (this locales options)
          (let ((v (intl-number-receiver this "BigInt.prototype.toLocaleString")))
            (unless (js-bigint-p v)
              (throw-type-error "BigInt.prototype.toLocaleString requires that 'this' be a BigInt"))
            (intl-format-number v locales options))))
      (when (get-slot-value string-proto "localeCompare")
        (defnative string-proto "localeCompare" 1 (this that locales options)
          (when (or (eq this :undefined) (eq this :null))
            (throw-type-error "String.prototype.localeCompare called on null or undefined"))
          (let ((a (to-string this))
                (b (to-string that)))
            (if (and (eq locales :undefined) (eq options :undefined))
                (locale-compare-strings a b)
                (intl-collator-compare
                 (intl-init-collator (make-js-intl :shape (realm-object-shape realm)) locales options)
                 a b))))))))
