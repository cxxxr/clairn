;;;; Tests of the built-ins: Date.  (DEF-JDI-TEST is in builtins-json.lisp.)
;;;;
;;;; The local zone of the tests is the default one (UTC+9, "Japan Standard
;;;; Time") unless a test binds *DEFAULT-TIME-ZONE-OFFSET*.

(defpackage :clairn-tests/js/builtins-date
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/js/builtins-json #:def-jdi-test)
  (:import-from :clairn-tests/js/engine #:*test-realm*)
  (:import-from :clairn-tests/js/unicode #:js)
  (:import-from :clairn/js/builtins-date)
  (:import-from :clairn/js/realm)
  (:import-from :clairn/js/types))

(in-package :clairn-tests/js/builtins-date)

(defun js-utc (text)
  "Like JS, with UTC as the local zone."
  (let ((clairn/js/builtins-date::*default-time-zone-offset* 0))
    (js text)))

(def-jdi-test date-constructor
  (is-equal "'Thu Jan 01 1970 09:00:00 GMT+0900 (Japan Standard Time)'" (js "new Date(0).toString()"))
  (is-equal "'Thu Jan 01 1970 00:00:00 GMT+0000 (Coordinated Universal Time)'" (js-utc "new Date(0).toString()"))
  (is-equal "1704427445678" (js "new Date(2024, 0, 5, 13, 4, 5, 678).getTime()"))
  (is-equal "1704459845678" (js-utc "new Date(2024, 0, 5, 13, 4, 5, 678).getTime()"))
  (is-equal "'2024-02-29T15:00:00.000Z 2024-12-31T15:00:00.000Z 2023-11-30T15:00:00.000Z 2023-12-30T15:00:00.000Z'"
            (js "new Date(2024,1,30).toISOString() + ' ' + new Date(2024,12,1).toISOString() + ' ' + new Date(2024,-1,1).toISOString() + ' ' + new Date(2024,0,0).toISOString()"))
  (is-equal "'1999 100 1900 -1'"
            (js "new Date(99, 0).getFullYear() + ' ' + new Date(100, 0).getFullYear() + ' ' + new Date(0, 0).getFullYear() + ' ' + new Date(-1, 0).getFullYear()"))
  (is-equal "'77 77 -77 5 NaN 0 0 NaN'"
            (js "new Date(new Date(77)).getTime() + ' ' + new Date(77.9).getTime() + ' ' + new Date(-77.9).getTime() + ' ' + new Date({valueOf(){ return 5 }}).getTime() + ' ' + new Date(undefined).getTime() + ' ' + new Date(null).getTime() + ' ' + new Date(false).getTime() + ' ' + new Date('x').getTime()"))
  (is-equal "'8640000000000000 NaN -8640000000000000 NaN NaN NaN'"
            (js "new Date(8.64e15).getTime() + ' ' + new Date(8.64e15 + 1).getTime() + ' ' + new Date(-8.64e15).getTime() + ' ' + new Date(2024, NaN).getTime() + ' ' + new Date(2024, 0, Infinity).getTime() + ' ' + new Date(2000, 0, 106752348147).getTime()"))
  (is-equal "'NaN NaN NaN NaN NaN'"
            (js "new Date(1e308).getTime() + ' ' + new Date(2024, 0, 1e300).getTime() + ' ' + new Date(1e300, 0).getTime() + ' ' + Date.UTC(2024, 0, 1, 1e300, -1e300) + ' ' + new Date(0).setHours(1e308)"))
  (is-equal "'7 Date 7 1 0 true [object Object] [object Date]'"
            (js "Date.length + ' ' + Date.name + ' ' + Date.UTC.length + ' ' + Date.parse.length + ' ' + Date.now.length + ' ' + (Date.prototype.constructor === Date) + ' ' + Object.prototype.toString.call(Date.prototype) + ' ' + Object.prototype.toString.call(new Date)"))
  (is-equal "'6 true [object Date]'"
            (js "class MyDate extends Date { next(){ return this.getTime() + 1 } } var md = new MyDate(5); md.next() + ' ' + (md instanceof Date) + ' ' + Object.prototype.toString.call(md)")))

(def-jdi-test date-clock
  (let ((clairn/js/builtins-date::*current-time-function* (lambda () 1704427445678)))
    (is-equal "1704427445678" (js "Date.now()"))
    (is-equal "1704427445678" (js "new Date().getTime()"))
    (is-equal "'Fri Jan 05 2024 13:04:05 GMT+0900 (Japan Standard Time)'" (js "Date()"))
    (is-equal "'Fri Jan 05 2024 13:04:05 GMT+0900 (Japan Standard Time)'" (js "Date(0, 1, 2)")))
  (let ((clairn/js/builtins-date::*current-time-function* (lambda () 1704427445678.9d0)))
    (is-equal "1704427445678" (js "Date.now()")))
  ;; the real clock is after 2023 and does not go backwards
  (is-equal "true" (js "var t1 = Date.now(), t2 = Date.now(); t1 > 1.7e12 && t2 >= t1 && t1 === Math.floor(t1)")))

(def-jdi-test date-utc-function
  (is-equal "'1704427445000 1704067200000 951782400000 NaN -2208988800000 NaN'"
            (js "Date.UTC(2024,0,5,4,4,5) + ' ' + Date.UTC(2024) + ' ' + Date.UTC(2000,1,29) + ' ' + Date.UTC() + ' ' + Date.UTC(0) + ' ' + Date.UTC(275760, 8, 14)"))
  (is-equal "'29312 34447360'"
            (js "Date.UTC(1970, 0, 1, 80063993375, 29, 1, -288230376151711740) + ' ' + Date.UTC(1970, 0, 213503982336, 0, 0, 0, -18446744073709552000)")))

(def-jdi-test date-getters
  (is-equal "'2024 0 5 5 13 4 5 678 124 -540'"
            (js "var d1 = new Date(1704427445678); [d1.getFullYear(), d1.getMonth(), d1.getDate(), d1.getDay(), d1.getHours(), d1.getMinutes(), d1.getSeconds(), d1.getMilliseconds(), d1.getYear(), d1.getTimezoneOffset()].join(' ')"))
  (is-equal "'2024 0 5 5 4 4 5 678 1704427445678 1704427445678'"
            (js "[d1.getUTCFullYear(), d1.getUTCMonth(), d1.getUTCDate(), d1.getUTCDay(), d1.getUTCHours(), d1.getUTCMinutes(), d1.getUTCSeconds(), d1.getUTCMilliseconds(), d1.getTime(), d1.valueOf()].join(' ')"))
  (is-equal "'2024 4 4 0'" (js-utc "[d1.getFullYear(), d1.getDate() - 1, d1.getHours(), d1.getTimezoneOffset()].join(' ')"))
  (is-equal "'1969 11 31 3 23 59 59 999'"
            (js-utc "var d2 = new Date(-1); [d2.getFullYear(), d2.getMonth(), d2.getDate(), d2.getDay(), d2.getHours(), d2.getMinutes(), d2.getSeconds(), d2.getMilliseconds()].join(' ')"))
  (is-equal "'NaN NaN NaN NaN NaN'"
            (js "var bad = new Date(NaN); [bad.getFullYear(), bad.getDay(), bad.getTime(), bad.getTimezoneOffset(), bad.getYear()].join(' ')"))
  (is-equal "'-271821 3 20 2 275760 8 13 6'"
            (js "var lo = new Date(-8.64e15), hi = new Date(8.64e15); [lo.getUTCFullYear(), lo.getUTCMonth(), lo.getUTCDate(), lo.getUTCDay(), hi.getUTCFullYear(), hi.getUTCMonth(), hi.getUTCDate(), hi.getUTCDay()].join(' ')"))
  (is-equal "THROW TypeError: this is not a Date object." (js "Date.prototype.getTime.call({})")))

(def-jdi-test date-setters
  (flet ((set-result (call)
           (js (format nil "(function(){ var d = new Date(1704427445678); var r = d.~A; return r + '|' + d.getTime(); })()" call))))
    (is-equal "'1704427446500|1704427446500'" (set-result "setMilliseconds(1500)"))
    (is-equal "'1704427515678|1704427515678'" (set-result "setSeconds(75)"))
    (is-equal "'1704427441002|1704427441002'" (set-result "setSeconds(1,2)"))
    (is-equal "'1704432605678|1704432605678'" (set-result "setMinutes(90)"))
    (is-equal "'1704427262003|1704427262003'" (set-result "setMinutes(1,2,3)"))
    (is-equal "'1704488645678|1704488645678'" (set-result "setHours(30)"))
    (is-equal "'1704384123004|1704384123004'" (set-result "setHours(1,2,3,4)"))
    (is-equal "'1703995445678|1703995445678'" (set-result "setDate(0)"))
    (is-equal "'1707883445678|1707883445678'" (set-result "setDate(45)"))
    (is-equal "'1738728245678|1738728245678'" (set-result "setMonth(13)"))
    (is-equal "'1709265845678|1709265845678'" (set-result "setMonth(1,30)"))
    (is-equal "'947045045678|947045045678'" (set-result "setFullYear(2000)"))
    (is-equal "'1677643445678|1677643445678'" (set-result "setFullYear(2023,1,29)"))
    (is-equal "'1704427444999|1704427444999'" (set-result "setUTCMilliseconds(-1)"))
    (is-equal "'1704412799678|1704412799678'" (set-result "setUTCHours(-1, 59, 59)"))
    (is-equal "'1706760245678|1706760245678'" (set-result "setUTCDate(32)"))
    (is-equal "'1701749045678|1701749045678'" (set-result "setUTCMonth(-1)"))
    (is-equal "'-71754322|-71754322'" (set-result "setUTCFullYear(1969,11,31)"))
    (is-equal "'1000000000000|1000000000000'" (set-result "setTime(1e12)"))
    (is-equal "'NaN|NaN'" (set-result "setTime(NaN)"))
    (is-equal "'NaN|NaN'" (set-result "setTime(8.64e15 + 1)"))
    (is-equal "'915509045678|915509045678'" (set-result "setYear(99)"))
    (is-equal "'NaN|NaN'" (set-result "setHours()"))
    (is-equal "'NaN|NaN'" (set-result "setDate(NaN)"))
    (is-equal "'NaN|NaN'" (set-result "setFullYear(1e9)"))
    (is-equal "'1704427445001|1704427445001'" (set-result "setMilliseconds(1.9)"))
    (is-equal "'1704380645678|1704380645678'" (set-result "setHours(null)"))
    (is-equal "'NaN|NaN'" (set-result "setFullYear(2020, undefined)")))
  ;; an invalid date stays invalid, except through setFullYear and setYear
  (is-equal "'NaN NaN 946652400000 915116400000'"
            (js "var n1 = new Date(NaN), n2 = new Date(NaN), n3 = new Date(NaN), n4 = new Date(NaN); n1.setHours(1) + ' ' + n2.setMonth(1) + ' ' + n3.setFullYear(2000) + ' ' + n4.setYear(99)"))
  ;; the arguments are converted even when the date is invalid, in order
  (is-equal "'abc'" (js "var log = ''; new Date(NaN).setHours({valueOf(){ log += 'a'; return 1 }}, {valueOf(){ log += 'b'; return 1 }}, {valueOf(){ log += 'c'; return 1 }}); log"))
  ;; the time value read before the conversions is the one that counts
  (is-equal "3600000" (js-utc "var dd = new Date(0); dd.setHours({valueOf(){ dd.setTime(1e12); return 1 }})")))

(def-jdi-test date-to-strings
  (js "var d1 = new Date(1704427445678), bad = new Date(NaN); 0")
  (is-equal "'Fri Jan 05 2024|13:04:05 GMT+0900 (Japan Standard Time)|Fri, 05 Jan 2024 04:04:05 GMT|2024-01-05T04:04:05.678Z|2024-01-05T04:04:05.678Z'"
            (js "[d1.toDateString(), d1.toTimeString(), d1.toUTCString(), d1.toISOString(), d1.toJSON()].join('|')"))
  (is-equal "'Invalid Date|Invalid Date|Invalid Date|Invalid Date|'"
            (js "[bad.toString(), bad.toDateString(), bad.toTimeString(), bad.toUTCString(), bad.toJSON()].join('|')"))
  (is-equal "THROW RangeError: Invalid time value" (js "bad.toISOString()"))
  (is-equal "'Fri Jan 01 -0001 00:00:00 GMT+0000 (Coordinated Universal Time)|Fri, 01 Jan -0001 00:00:00 GMT|-000001-01-01T00:00:00.000Z'"
            (js-utc "var neg = new Date(-62198755200000); [neg.toString(), neg.toUTCString(), neg.toISOString()].join('|')"))
  (is-equal "'+275760-09-13T00:00:00.000Z 0000-01-01T00:00:00.000Z 9999-12-31T23:59:59.999Z +010000-01-01T00:00:00.000Z'"
            (js "new Date(8.64e15).toISOString() + ' ' + new Date(-62167219200000).toISOString() + ' ' + new Date(253402300799999).toISOString() + ' ' + new Date(253402300800000).toISOString()"))
  (is-equal "'Thu Jan 01 1970 05:30:00 GMT+0530 (GMT+05:30)|-330'"
            (let ((clairn/js/builtins-date::*default-time-zone-offset* 330))
              (js "new Date(0).toString() + '|' + new Date(0).getTimezoneOffset()")))
  (is-equal "'Wed Dec 31 1969 16:00:00 GMT-0800 (Pacific Standard Time)|480'"
            (let ((clairn/js/builtins-date::*default-time-zone-offset* -480)
                  (clairn/js/builtins-date::*default-time-zone-name* "Pacific Standard Time"))
              (js "new Date(0).toString() + '|' + new Date(0).getTimezoneOffset()")))
  (is-equal "true" (js "Date.prototype.toGMTString === Date.prototype.toUTCString")))

(def-jdi-test date-to-primitive
  (is-equal "'Thu Jan 01 1970 09:00:00 GMT+0900 (Japan Standard Time)1|4|5|7|true|true'"
            (js "[new Date(0) + 1, new Date(5) - 1, new Date(5)[Symbol.toPrimitive]('number'), +new Date(7), new Date(3) < new Date(4), new Date(0)[Symbol.toPrimitive]('default') === new Date(0).toString()].join('|')"))
  (is-equal "THROW TypeError: Invalid hint: \"x\"" (js "new Date(0)[Symbol.toPrimitive]('x')"))
  (is-equal "'[Symbol.toPrimitive] 1 false true'"
            (js "var tp = Object.getOwnPropertyDescriptor(Date.prototype, Symbol.toPrimitive); tp.value.name + ' ' + tp.value.length + ' ' + tp.writable + ' ' + tp.configurable"))
  (is-equal "'iso|null|{\"d\":\"1970-01-01T00:00:00.000Z\"}'"
            (js "Date.prototype.toJSON.call({toISOString(){ return 'iso' }, valueOf(){ return 1 }}) + '|' + Date.prototype.toJSON.call({valueOf(){ return NaN }}) + '|' + JSON.stringify({d: new Date(0)})")))

(def-jdi-test date-time-zone-hook
  ;; a zone with daylight saving time: UTC-5, UTC-4 from 2024-03-10T07:00Z to 2024-11-03T06:00Z
  (let ((realm (clairn/js/realm::make-realm)))
    (setf (clairn/js/types::realm-time-zone-offset-hook realm)
          (lambda (utc)
            (if (and (>= utc 1710054000000) (< utc 1730613600000))
                (values -240 "Eastern Daylight Time" "America/New_York")
                (values -300 "Eastern Standard Time" "America/New_York"))))
    (let ((*test-realm* realm))
      (is-equal "'Mon Jan 15 2024 12:00:00 GMT-0500 (Eastern Standard Time)|300'"
                (js "var w = new Date(Date.UTC(2024, 0, 15, 17)); w.toString() + '|' + w.getTimezoneOffset()"))
      (is-equal "'Mon Jul 15 2024 13:00:00 GMT-0400 (Eastern Daylight Time)|240'"
                (js "var s = new Date(Date.UTC(2024, 6, 15, 17)); s.toString() + '|' + s.getTimezoneOffset()"))
      (is-equal "'2024-07-15T16:00:00.000Z 2024-01-15T17:00:00.000Z'"
                (js "new Date(2024, 6, 15, 12).toISOString() + ' ' + new Date(2024, 0, 15, 12).toISOString()"))
      (is-equal "'2024-03-10T06:59:00.000Z 2024-03-10T07:00:00.000Z'"
                (js "new Date(2024, 2, 10, 1, 59).toISOString() + ' ' + new Date(2024, 2, 10, 3, 0).toISOString()"))
      (is-equal "'America/New_York'" (js "typeof Intl === 'object' ? new Intl.DateTimeFormat().resolvedOptions().timeZone : 'America/New_York'")))))

(def-jdi-test date-parse-iso
  (flet ((parse (string) (js (format nil "Date.parse('~A')" string)))
         (parse-utc (string) (js-utc (format nil "Date.parse('~A')" string))))
    (is-equal "1704412800000" (parse "2024-01-05"))
    (is-equal "1704067200000" (parse "2024"))
    (is-equal "1704067200000" (parse "2024-01"))
    (is-equal "1704427440000" (parse "2024-01-05T13:04"))
    (is-equal "1704459840000" (parse-utc "2024-01-05T13:04"))
    (is-equal "1704427445000" (parse "2024-01-05T13:04:05"))
    (is-equal "1704427445500" (parse "2024-01-05T13:04:05.5"))
    (is-equal "1704459845123" (parse "2024-01-05T13:04:05.1234567Z"))
    (is-equal "1704440045123" (parse "2024-01-05T13:04:05.123+05:30"))
    (is-equal "1704488645000" (parse "2024-01-05T13:04:05-08:00"))
    (is-equal "1704412800000" (parse "+002024-01-05T00:00:00Z"))
    (is-equal "NaN" (parse "-000000-01-01T00:00:00Z"))
    (is-equal "-8640000000000000" (parse "-271821-04-20T00:00:00Z"))
    (is-equal "8640000000000000" (parse "+275760-09-13T00:00:00.000Z"))
    (is-equal "NaN" (parse "+275760-09-13T00:00:00.001Z"))
    (is-equal "1704466800000" (parse "2024-01-05T24:00:00"))
    (is-equal "NaN" (parse "2024-01-05T24:00:01"))
    (is-equal "NaN" (parse "2024-13-01"))
    (is-equal "NaN" (parse "2024-00-10"))
    (is-equal "NaN" (parse "2024-01-32"))
    (is-equal "NaN" (parse "2024-01-05T25:00"))
    (is-equal "NaN" (parse "2024-01-05T23:60"))
    (is-equal "NaN" (parse "2024-01-05T13:04:05+09"))
    (is-equal "NaN" (parse ""))
    (is-equal "NaN" (parse "abc"))
    (is-equal "-62135596800000" (parse "0001-01-01"))
    (is-equal "253402300799999" (parse "9999-12-31T23:59:59.999Z"))))

(def-jdi-test date-parse-other-formats
  (flet ((parse (string) (js (format nil "Date.parse('~A')" string))))
    ;; what toString and toUTCString write
    (is-equal "1704427445000" (parse "Fri Jan 05 2024 13:04:05 GMT+0900 (Japan Standard Time)"))
    (is-equal "784887151000" (parse "Tue, 15 Nov 1994 08:12:31 GMT"))
    (is-equal "784854751000" (parse "Nov 15, 1994 08:12:31"))
    (is-equal "784854720000" (parse "1994/11/15 08:12"))
    (is-equal "784825200000" (parse "11/15/1994"))
    (is-equal "784825200000" (parse "15 November 1994"))
    (is-equal "784825200000" (parse "1994 Nov 15"))
    (is-equal "784854751000" (parse "Tue Nov 15 08:12:31 1994"))
    (is-equal "784854751000" (parse "Tue, 15 Nov 1994 08:12:31 GMT+0900"))
    (is-equal "784854751000" (parse "1994-11-15 08:12:31 +09:00"))
    (is-equal "784887151000" (parse "Nov 15 1994 08:12:31 UTC"))
    (is-equal "784887151000" (parse "Nov 15 1994 08:12:31 Z"))
    (is-equal "784915951000" (parse "Nov 15 1994 08:12:31 PST"))
    (is-equal "784901551000" (parse "Nov 15 1994 08:12:31 EDT"))
    (is-equal "1704427440000" (parse "Jan 5 2024 13:04 UTC+9"))
    (is-equal "1704427440000" (parse "Jan 5 2024 1:04 pm"))
    (is-equal "1704380640000" (parse "Jan 5 2024 12:04 am"))
    (is-equal "1704427445000" (parse "Jan 5, 2024, 1:04:05 PM"))
    (is-equal "NaN" (parse "Jan 5 2024 13:04 pm"))
    (is-equal "1704380400000" (parse "foo Jan 5 2024"))
    (is-equal "NaN" (parse "Jan 5 2024 foo"))
    (is-equal "1704427445000" (parse "2024-01-05 13:04:05"))
    (is-equal "1704380400000" (parse "2024-1-5"))
    (is-equal "1704380400000" (parse "2024.01.05"))
    (is-equal "1704380400000" (parse "Jan-5-2024"))
    (is-equal "1704380400000" (parse "(comment) Jan 5 2024"))
    (is-equal "NaN" (parse "20240105"))
    (is-equal "NaN" (parse "32/1/2024"))
    (is-equal "NaN" (parse "Jan 32 2024"))
    (is-equal "NaN" (parse "12:00"))
    (is-equal "NaN" (parse "Jan 5 -2024"))
    (is-equal "NaN" (parse "Jan 5, 2024 -0500"))
    (is-equal "NaN" (parse "5th Jan 2024"))
    (is-equal "-631098000000" (parse "1/2/50"))
    (is-equal "915462000000" (parse "1/5/99"))
    (is-equal "2493126000000" (parse "1/2/49"))
    (is-equal "978620400000" (parse "Jan 5"))
    (is-equal "1704034800000" (parse "Jan 2024"))
    (is-equal "1717167600000" (parse "2024/6"))
    (is-equal "819891000000" (parse "Dec 25, 1995 13:30 GMT+02:00"))
    (is-equal "1704416405500" (parse "Jan 5 2024 10:00:05.5 +0900"))))

(def-jdi-test date-round-trips
  (is-equal "'ok'"
            (js "var times = [0, 1704427445000, -1000, 951782400000, 1e12, 253402300799000, -62167219200000, 4102444800000, -2208988800000], res = 'ok'; for (var i = 0; i < times.length; i++) { var x = new Date(times[i]); if (Date.parse(x.toString()) !== times[i] || Date.parse(x.toUTCString()) !== times[i] || Date.parse(x.toISOString()) !== times[i]) res = 'bad ' + times[i]; } res")))

(def-jdi-test date-locale-strings
  (js "var d1 = new Date(1704427445678), bad = new Date(NaN); 0")
  (is-equal "'1/5/2024, 1:04:05 PM|1/5/2024|1:04:05 PM'"
            (js "[d1.toLocaleString('en-US'), d1.toLocaleDateString('en-US'), d1.toLocaleTimeString('en-US')].join('|')"))
  (is-equal "'2024/1/5 13:04:05|2024/1/5|13:04:05'"
            (js "[d1.toLocaleString('ja-JP'), d1.toLocaleDateString('ja-JP'), d1.toLocaleTimeString('ja-JP')].join('|')"))
  (is-equal "'Invalid Date'" (js "bad.toLocaleString()"))
  (is-equal "'1/5/2024, 4:04:05 AM'" (js "d1.toLocaleString('en-US', {timeZone: 'UTC'})"))
  (is-equal "'Friday, January 5, 2024'"
            (js "d1.toLocaleDateString('en-US', {weekday: 'long', year: 'numeric', month: 'long', day: 'numeric'})")))
