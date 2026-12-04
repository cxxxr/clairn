;;;; Tests of the built-ins: Intl.  (DEF-JDI-TEST is in builtins-json.lisp.)
;;;;
;;;; The expected texts are what Node.js 24 prints (TZ=Asia/Tokyo), which is
;;;; the local zone of the tests.

(defpackage :clairn-tests/js/builtins-intl
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/builtins-json #:def-jdi-test)
  (:import-from :clairn-tests/js/unicode #:js)
  (:import-from :clairn/js/builtins-date)
  (:import-from :clairn/js/builtins-intl))

(in-package :clairn-tests/js/builtins-intl)

(defun intl-dtf (locale options)
  (js (format nil "new Intl.DateTimeFormat('~A', ~A).format(new Date(2024, 0, 5, 13, 4, 5, 678))"
              locale options)))

(defun intl-nf (locale number &optional (options "undefined"))
  (js (format nil "new Intl.NumberFormat('~A', ~A).format(~A)" locale options number)))

(def-jdi-test intl-date-time-format-english
  (is-equal "'1/5/2024'" (intl-dtf "en-US" "undefined"))
  (is-equal "'Friday, January 5, 2024'" (intl-dtf "en-US" "{dateStyle: 'full'}"))
  (is-equal "'January 5, 2024'" (intl-dtf "en-US" "{dateStyle: 'long'}"))
  (is-equal "'Jan 5, 2024'" (intl-dtf "en-US" "{dateStyle: 'medium'}"))
  (is-equal "'1/5/24'" (intl-dtf "en-US" "{dateStyle: 'short'}"))
  (is-equal "'1:04:05 PM Japan Standard Time'" (intl-dtf "en-US" "{timeStyle: 'full'}"))
  (is-equal "'1:04:05 PM GMT+9'" (intl-dtf "en-US" "{timeStyle: 'long'}"))
  (is-equal "'1:04:05 PM'" (intl-dtf "en-US" "{timeStyle: 'medium'}"))
  (is-equal "'1:04 PM'" (intl-dtf "en-US" "{timeStyle: 'short'}"))
  (is-equal "'Friday, January 5, 2024 at 1:04 PM'" (intl-dtf "en-US" "{dateStyle: 'full', timeStyle: 'short'}"))
  (is-equal "'Jan 5, 2024, 1:04:05 PM'" (intl-dtf "en-US" "{dateStyle: 'medium', timeStyle: 'medium'}"))
  (is-equal "'1/5/24, 1:04 PM'" (intl-dtf "en-US" "{dateStyle: 'short', timeStyle: 'short'}"))
  (is-equal "'January 5, 2024'" (intl-dtf "en-US" "{year: 'numeric', month: 'long', day: 'numeric'}"))
  (is-equal "'Jan 5'" (intl-dtf "en-US" "{month: 'short', day: 'numeric'}"))
  (is-equal "'Fri, Jan 5, 2024'" (intl-dtf "en-US" "{weekday: 'short', year: 'numeric', month: 'short', day: 'numeric'}"))
  (is-equal "'Fri, 1/5'" (intl-dtf "en-US" "{weekday: 'short', month: 'numeric', day: 'numeric'}"))
  (is-equal "'Friday'" (intl-dtf "en-US" "{weekday: 'long'}"))
  (is-equal "'January 2024'" (intl-dtf "en-US" "{month: 'long', year: 'numeric'}"))
  (is-equal "'01/05/2024'" (intl-dtf "en-US" "{year: 'numeric', month: '2-digit', day: '2-digit'}"))
  (is-equal "'1/2024'" (intl-dtf "en-US" "{year: 'numeric', month: 'numeric'}"))
  (is-equal "'1 PM'" (intl-dtf "en-US" "{hour: 'numeric'}"))
  (is-equal "'01:04 PM'" (intl-dtf "en-US" "{hour: '2-digit', minute: '2-digit'}"))
  (is-equal "'13:04'" (intl-dtf "en-US" "{hour: 'numeric', minute: 'numeric', hour12: false}"))
  (is-equal "'13:04'" (intl-dtf "en-US" "{hour: 'numeric', minute: 'numeric', hourCycle: 'h23'}"))
  (is-equal "'04:05'" (intl-dtf "en-US" "{minute: '2-digit', second: '2-digit'}"))
  (is-equal "'1:04:05.678 PM'" (intl-dtf "en-US" "{hour: 'numeric', minute: 'numeric', second: 'numeric', fractionalSecondDigits: 3}"))
  (is-equal "'1:04 PM GMT+9'" (intl-dtf "en-US" "{hour: 'numeric', minute: 'numeric', timeZoneName: 'short'}"))
  (is-equal "'4:04 AM UTC'" (intl-dtf "en-US" "{hour: 'numeric', minute: 'numeric', timeZone: 'UTC', timeZoneName: 'short'}"))
  (is-equal "'4 AM Coordinated Universal Time'" (intl-dtf "en-US" "{timeZone: 'UTC', timeZoneName: 'long', hour: 'numeric'}"))
  (is-equal "'1/5/2024, 1:04 PM'" (intl-dtf "en-US" "{year: 'numeric', month: 'numeric', day: 'numeric', hour: 'numeric', minute: 'numeric'}"))
  (is-equal "'January 5, 2024 at 1:04 PM'" (intl-dtf "en-US" "{year: 'numeric', month: 'long', day: 'numeric', hour: 'numeric', minute: 'numeric'}"))
  (is-equal "'Jan 5, 1:04 PM'" (intl-dtf "en-US" "{month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit'}"))
  ;; other locales are formatted as en-US
  (is-equal "'1/5/2024 en-US'" (js "var xx = new Intl.DateTimeFormat('xx-YY'); xx.format(new Date(2024, 0, 5)) + ' ' + xx.resolvedOptions().locale"))
  (is-equal "'12:04:05 AM|00:04:05|12:04:05 PM'"
            (js "new Date(2024,0,5,0,4,5).toLocaleTimeString('en-US') + '|' + new Date(2024,0,5,0,4,5).toLocaleTimeString('en-US', {hour12: false}) + '|' + new Date(2024,0,5,12,4,5).toLocaleTimeString('en-US')")))

(def-jdi-test intl-date-time-format-japanese
  (is-equal "'2024/1/5'" (intl-dtf "ja-JP" "undefined"))
  (is-equal "'2024年1月5日金曜日'" (intl-dtf "ja-JP" "{dateStyle: 'full'}"))
  (is-equal "'2024年1月5日'" (intl-dtf "ja-JP" "{dateStyle: 'long'}"))
  (is-equal "'2024/01/05'" (intl-dtf "ja-JP" "{dateStyle: 'medium'}"))
  (is-equal "'2024/01/05'" (intl-dtf "ja-JP" "{dateStyle: 'short'}"))
  (is-equal "'13時04分05秒 日本標準時'" (intl-dtf "ja-JP" "{timeStyle: 'full'}"))
  (is-equal "'13:04:05 JST'" (intl-dtf "ja-JP" "{timeStyle: 'long'}"))
  (is-equal "'13:04'" (intl-dtf "ja-JP" "{timeStyle: 'short'}"))
  (is-equal "'2024年1月5日金曜日 13:04'" (intl-dtf "ja-JP" "{dateStyle: 'full', timeStyle: 'short'}"))
  (is-equal "'2024年1月5日'" (intl-dtf "ja" "{year: 'numeric', month: 'long', day: 'numeric'}"))
  (is-equal "'1月5日'" (intl-dtf "ja" "{month: 'short', day: 'numeric'}"))
  (is-equal "'2024年1月5日(金)'" (intl-dtf "ja" "{weekday: 'short', year: 'numeric', month: 'short', day: 'numeric'}"))
  (is-equal "'1/5(金)'" (intl-dtf "ja" "{weekday: 'short', month: 'numeric', day: 'numeric'}"))
  (is-equal "'金曜日'" (intl-dtf "ja" "{weekday: 'long'}"))
  (is-equal "'2024年'" (intl-dtf "ja" "{year: 'numeric'}"))
  (is-equal "'2024年1月'" (intl-dtf "ja" "{month: 'long', year: 'numeric'}"))
  (is-equal "'2024/01/05'" (intl-dtf "ja" "{year: 'numeric', month: '2-digit', day: '2-digit'}"))
  (is-equal "'13時'" (intl-dtf "ja" "{hour: 'numeric'}"))
  (is-equal "'午後1:04'" (intl-dtf "ja" "{hour: 'numeric', minute: 'numeric', hour12: true}"))
  (is-equal "'13:04 JST'" (intl-dtf "ja" "{hour: 'numeric', minute: 'numeric', timeZoneName: 'short'}"))
  (is-equal "'4時 協定世界時'" (intl-dtf "ja" "{timeZone: 'UTC', timeZoneName: 'long', hour: 'numeric'}"))
  (is-equal "'2024年1月5日 13:04'" (intl-dtf "ja" "{year: 'numeric', month: 'long', day: 'numeric', hour: 'numeric', minute: 'numeric'}"))
  (is-equal "'0:04:05|04:04'"
            (js "new Date(2024,0,5,0,4,5).toLocaleTimeString('ja-JP') + '|' + new Date(2024,0,5,4,4,5).toLocaleTimeString('ja-JP', {hour: '2-digit', minute: '2-digit'})")))

(def-jdi-test intl-date-time-format-object
  (is-equal "'{\"locale\":\"en-US\",\"calendar\":\"gregory\",\"numberingSystem\":\"latn\",\"timeZone\":\"Asia/Tokyo\",\"year\":\"numeric\",\"month\":\"numeric\",\"day\":\"numeric\"}'"
            (js "JSON.stringify(new Intl.DateTimeFormat('en-US').resolvedOptions())"))
  (is-equal "'{\"locale\":\"ja-JP\",\"calendar\":\"gregory\",\"numberingSystem\":\"latn\",\"timeZone\":\"Asia/Tokyo\",\"hourCycle\":\"h23\",\"hour12\":false,\"dateStyle\":\"full\",\"timeStyle\":\"short\"}'"
            (js "JSON.stringify(new Intl.DateTimeFormat('ja-JP', {dateStyle: 'full', timeStyle: 'short'}).resolvedOptions())"))
  (is-equal "'UTC'" (js "new Intl.DateTimeFormat('en', {timeZone: 'utc'}).resolvedOptions().timeZone"))
  (is-equal "'UTC'" (let ((clairn/js/builtins-date::*default-time-zone-offset* 0))
                      (js "new Intl.DateTimeFormat().resolvedOptions().timeZone")))
  (is-equal "'[{\"type\":\"month\",\"value\":\"January\"},{\"type\":\"literal\",\"value\":\" \"},{\"type\":\"day\",\"value\":\"5\"},{\"type\":\"literal\",\"value\":\", \"},{\"type\":\"year\",\"value\":\"2024\"},{\"type\":\"literal\",\"value\":\" at \"},{\"type\":\"hour\",\"value\":\"1\"},{\"type\":\"literal\",\"value\":\":\"},{\"type\":\"minute\",\"value\":\"04\"},{\"type\":\"literal\",\"value\":\" \"},{\"type\":\"dayPeriod\",\"value\":\"PM\"}]'"
            (js "JSON.stringify(new Intl.DateTimeFormat('en-US', {dateStyle: 'long', timeStyle: 'short'}).formatToParts(new Date(2024, 0, 5, 13, 4, 5)))"))
  (is-equal "'[{\"type\":\"year\",\"value\":\"2024\"},{\"type\":\"literal\",\"value\":\"年\"},{\"type\":\"month\",\"value\":\"1\"},{\"type\":\"literal\",\"value\":\"月\"},{\"type\":\"day\",\"value\":\"5\"},{\"type\":\"literal\",\"value\":\"日 \"},{\"type\":\"hour\",\"value\":\"13\"},{\"type\":\"literal\",\"value\":\":\"},{\"type\":\"minute\",\"value\":\"04\"}]'"
            (js "JSON.stringify(new Intl.DateTimeFormat('ja-JP', {dateStyle: 'long', timeStyle: 'short'}).formatToParts(new Date(2024, 0, 5, 13, 4, 5)))"))
  (is-equal "'true|1/5/2024'"
            (js "var fr = new Intl.DateTimeFormat('en-US'); (fr.formatRange(new Date(2024, 0, 5), new Date(2024, 0, 7)) === '1/5/2024\\u2009\\u2013\\u20091/7/2024') + '|' + fr.formatRange(new Date(2024, 0, 5), new Date(2024, 0, 5, 3))"))
  ;; format is a bound function; the constructor works without new
  (is-equal "'1/5/2024 function true'"
            (js "var f0 = Intl.DateTimeFormat('en-US'), bound = f0.format; bound(new Date(2024, 0, 5)) + ' ' + typeof bound + ' ' + (bound === f0.format)"))
  (is-equal "'[object Intl.DateTimeFormat] [object Intl]'"
            (js "Object.prototype.toString.call(new Intl.DateTimeFormat()) + ' ' + Object.prototype.toString.call(Intl)"))
  (is-equal "THROW RangeError: Invalid time value" (js "new Intl.DateTimeFormat().format(NaN)"))
  (is-equal "THROW RangeError: Invalid time zone specified: Not A Zone" (js "new Intl.DateTimeFormat('en', {timeZone: 'Not A Zone'})"))
  (is-equal "THROW TypeError: Can't set option year when dateStyle is used" (js "new Intl.DateTimeFormat('en', {dateStyle: 'full', year: 'numeric'})"))
  (is-equal "THROW RangeError: Value bogus out of range for Intl options property month" (js "new Intl.DateTimeFormat('en', {month: 'bogus'})")))

(def-jdi-test intl-number-format-decimal
  (is-equal "'1,234.568'" (intl-nf "en-US" "1234.5678"))
  (is-equal "'1,234,567.891'" (intl-nf "en-US" "1234567.891"))
  (is-equal "'0'" (intl-nf "en-US" "0.000001234"))
  (is-equal "'-0'" (intl-nf "en-US" "-0"))
  (is-equal "'NaN'" (intl-nf "en-US" "NaN"))
  (is-equal "'-∞'" (intl-nf "en-US" "-Infinity"))
  (is-equal "'1,000,000,000,000,000,000,000'" (intl-nf "en-US" "1e21"))
  (is-equal "'123,456,789,012,345,680,000'" (intl-nf "en-US" "123456789012345680000"))
  (is-equal "'12,345,678,901,234,567,890'" (intl-nf "en-US" "12345678901234567890n"))
  (is-equal "'1,000'" (intl-nf "en-US" "999.9995"))
  (is-equal "'1.005'" (intl-nf "en-US" "1.005"))
  (is-equal "'1.01'" (intl-nf "en-US" "1.005" "{maximumFractionDigits: 2}"))
  (is-equal "'1,234.568'" (intl-nf "ja-JP" "1234.5678"))
  (is-equal "'1,234.50'" (intl-nf "en-US" "1234.5" "{minimumFractionDigits: 2}"))
  (is-equal "'1,235'" (intl-nf "en-US" "1234.5678" "{maximumFractionDigits: 0}"))
  (is-equal "'005'" (intl-nf "en-US" "5" "{minimumIntegerDigits: 3}"))
  (is-equal "'1,230'" (intl-nf "en-US" "1234.5678" "{maximumSignificantDigits: 3}"))
  (is-equal "'0.00012'" (intl-nf "en-US" "0.00012345" "{maximumSignificantDigits: 2}"))
  (is-equal "'1,234.00'" (intl-nf "en-US" "1234" "{minimumSignificantDigits: 6}"))
  (is-equal "'1234.5'" (intl-nf "en-US" "1234.5" "{useGrouping: false}"))
  (is-equal "'1000'" (intl-nf "en-US" "1000" "{useGrouping: 'min2'}"))
  (is-equal "'+5 +0 0 5 0'"
            (js "[new Intl.NumberFormat('en', {signDisplay: 'always'}).format(5), new Intl.NumberFormat('en', {signDisplay: 'always'}).format(0), new Intl.NumberFormat('en', {signDisplay: 'exceptZero'}).format(0), new Intl.NumberFormat('en', {signDisplay: 'never'}).format(-5), new Intl.NumberFormat('en', {signDisplay: 'negative'}).format(-0.0001)].join(' ')"))
  (is-equal "'1.235E5 123.456E3 1.2E-4'"
            (js "[new Intl.NumberFormat('en', {notation: 'scientific'}).format(123456), new Intl.NumberFormat('en', {notation: 'engineering'}).format(123456), new Intl.NumberFormat('en', {notation: 'scientific'}).format(0.00012)].join(' ')")))

(def-jdi-test intl-number-format-styles
  (is-equal "'$1,234.57'" (intl-nf "en-US" "1234.567" "{style: 'currency', currency: 'USD'}"))
  (is-equal "'¥1,235'" (intl-nf "en-US" "1234.567" "{style: 'currency', currency: 'JPY'}"))
  (is-equal "'€1,234.57'" (intl-nf "en-US" "1234.567" "{style: 'currency', currency: 'EUR'}"))
  (is-equal "'£1,234.57'" (intl-nf "en-US" "1234.567" "{style: 'currency', currency: 'gbp'}"))
  (is-equal "'-$1,234.57'" (intl-nf "en-US" "-1234.567" "{style: 'currency', currency: 'USD'}"))
  (is-equal "'($5.00)'" (intl-nf "en-US" "-5" "{style: 'currency', currency: 'USD', currencySign: 'accounting'}"))
  (is-equal "'1,234.50 US dollars'" (intl-nf "en-US" "1234.5" "{style: 'currency', currency: 'USD', currencyDisplay: 'name'}"))
  (is-equal "'￥1,235'" (intl-nf "ja-JP" "1234.567" "{style: 'currency', currency: 'JPY'}"))
  (is-equal "'$1,234.57'" (intl-nf "ja-JP" "1234.567" "{style: 'currency', currency: 'USD'}"))
  (is-equal "true" (js "new Intl.NumberFormat('en-US', {style: 'currency', currency: 'CHF'}).format(1234.567) === 'CHF\\u00a01,234.57'"))
  (is-equal "'26% 25.6% 1,200% -50%'"
            (js "[new Intl.NumberFormat('en', {style: 'percent'}).format(0.256), new Intl.NumberFormat('en', {style: 'percent', maximumFractionDigits: 1}).format(0.256), new Intl.NumberFormat('en', {style: 'percent'}).format(12), new Intl.NumberFormat('en', {style: 'percent'}).format(-0.5)].join(' ')"))
  (is-equal "'1.2K 12K 1M 1.5M 1.2B 15T 123 0.5 10K'"
            (js "var cf = new Intl.NumberFormat('en', {notation: 'compact'}); [cf.format(1234), cf.format(12345), cf.format(999999), cf.format(1500000), cf.format(1234567890), cf.format(1.5e13), cf.format(123), cf.format(0.5), cf.format(10000)].join(' ')"))
  (is-equal "'1234 1.2万 100万 150万 12億 15兆 1万'"
            (js "var cj = new Intl.NumberFormat('ja', {notation: 'compact'}); [cj.format(1234), cj.format(12345), cj.format(999999), cj.format(1500000), cj.format(1234567890), cj.format(1.5e13), cj.format(10000)].join(' ')"))
  (is-equal "'1.2 thousand|12 million'"
            (js "var cl = new Intl.NumberFormat('en', {notation: 'compact', compactDisplay: 'long'}); cl.format(1234) + '|' + cl.format(12345678)"))
  ;; roundingMode (the values are Chrome's)
  (is-equal "'ceil:1.3/-1.2/0.1/-0:5.2万:-1,200:1.3E4 floor:1.2/-1.3/0/-0.1:5.1万:-1,300:1.2E4 expand:1.3/-1.3/0.1/-0.1:5.2万:-1,300:1.3E4 trunc:1.2/-1.2/0/-0:5.1万:-1,200:1.2E4 halfCeil:1.3/-1.2/0/-0:5.2万:-1,200:1.2E4 halfFloor:1.2/-1.3/0/-0:5.2万:-1,200:1.2E4 halfExpand:1.3/-1.3/0/-0:5.2万:-1,200:1.2E4 halfTrunc:1.2/-1.2/0/-0:5.2万:-1,200:1.2E4 halfEven:1.2/-1.2/0/-0:5.2万:-1,200:1.2E4 1.4/1.4/2/2/4/0'"
            (js "['ceil', 'floor', 'expand', 'trunc', 'halfCeil', 'halfFloor', 'halfExpand', 'halfTrunc', 'halfEven'].map(function (m) { var f = new Intl.NumberFormat('en', {maximumFractionDigits: 1, roundingMode: m}); return m + ':' + [1.25, -1.25, 0.04, -0.04].map(function (x) { return f.format(x) }).join('/') + ':' + new Intl.NumberFormat('ja', {notation: 'compact', roundingMode: m}).format(51808) + ':' + new Intl.NumberFormat('en', {maximumSignificantDigits: 2, roundingMode: m}).format(-1234) + ':' + new Intl.NumberFormat('en', {notation: 'scientific', maximumFractionDigits: 1, roundingMode: m}).format(12100) }).join(' ') + ' ' + [[1.35, 1], [1.45, 1], [2.5, 0], [1.5, 0], [3.5, 0], [0.5, 0]].map(function (a) { return new Intl.NumberFormat('en', {maximumFractionDigits: a[1], roundingMode: 'halfEven'}).format(a[0]) }).join('/')"))
  (is-equal "'floor'" (js "new Intl.NumberFormat('en', {roundingMode: 'floor'}).resolvedOptions().roundingMode"))
  (is-equal "THROW RangeError: Value bogus out of range for Intl options property roundingMode" (js "new Intl.NumberFormat('en', {roundingMode: 'bogus'})"))
  (is-equal "'5 km|1 kilometer|5 kilometers|5 km/h|5L|5 days|1 day|50%|5 MB|20°C'"
            (js "var u = function (n, unit, display) { return new Intl.NumberFormat('en', {style: 'unit', unit: unit, unitDisplay: display || 'short'}).format(n) }; [u(5, 'kilometer'), u(1, 'kilometer', 'long'), u(5, 'kilometer', 'long'), u(5, 'kilometer-per-hour'), u(5, 'liter', 'narrow'), u(5, 'day'), u(1, 'day'), u(50, 'percent'), u(5, 'megabyte'), u(20, 'celsius')].join('|')"))
  (is-equal "THROW TypeError: Currency code is required with currency style." (js "new Intl.NumberFormat('en', {style: 'currency'})"))
  (is-equal "THROW RangeError: Value bogus out of range for Intl options property style" (js "new Intl.NumberFormat('en', {style: 'bogus'})"))
  (is-equal "THROW RangeError: maximumFractionDigits value is out of range." (js "new Intl.NumberFormat('en', {maximumFractionDigits: 101})")))

(def-jdi-test intl-number-format-object
  (is-equal "'[{\"type\":\"minusSign\",\"value\":\"-\"},{\"type\":\"integer\",\"value\":\"1\"},{\"type\":\"group\",\"value\":\",\"},{\"type\":\"integer\",\"value\":\"234\"},{\"type\":\"group\",\"value\":\",\"},{\"type\":\"integer\",\"value\":\"567\"},{\"type\":\"decimal\",\"value\":\".\"},{\"type\":\"fraction\",\"value\":\"891\"}]'"
            (js "JSON.stringify(new Intl.NumberFormat('en-US').formatToParts(-1234567.891))"))
  (is-equal "'[{\"type\":\"currency\",\"value\":\"$\"},{\"type\":\"integer\",\"value\":\"1\"},{\"type\":\"group\",\"value\":\",\"},{\"type\":\"integer\",\"value\":\"234\"},{\"type\":\"decimal\",\"value\":\".\"},{\"type\":\"fraction\",\"value\":\"50\"}]'"
            (js "JSON.stringify(new Intl.NumberFormat('en-US', {style: 'currency', currency: 'USD'}).formatToParts(1234.5))"))
  (is-equal "'{\"locale\":\"en-US\",\"numberingSystem\":\"latn\",\"style\":\"decimal\",\"minimumIntegerDigits\":1,\"minimumFractionDigits\":0,\"maximumFractionDigits\":3,\"useGrouping\":\"auto\",\"notation\":\"standard\",\"signDisplay\":\"auto\",\"roundingIncrement\":1,\"roundingMode\":\"halfExpand\",\"roundingPriority\":\"auto\",\"trailingZeroDisplay\":\"auto\"}'"
            (js "JSON.stringify(new Intl.NumberFormat('en-US').resolvedOptions())"))
  (is-equal "'JPY 0 0'"
            (js "var ro = new Intl.NumberFormat('ja-JP', {style: 'currency', currency: 'jpy'}).resolvedOptions(); ro.currency + ' ' + ro.minimumFractionDigits + ' ' + ro.maximumFractionDigits"))
  (is-equal "'1,234,567.891|1,234.5|$1,234.50|50%|12,345,678,901,234,567,890'"
            (js "[(1234567.891).toLocaleString(), (1234.5).toLocaleString('ja-JP'), (1234.5).toLocaleString('en-US', {style: 'currency', currency: 'USD'}), (0.5).toLocaleString(undefined, {style: 'percent'}), 12345678901234567890n.toLocaleString()].join('|')"))
  (is-equal "'1,234.5'" (js "var nfb = new Intl.NumberFormat('en-US').format; nfb(1234.5)")))

(def-jdi-test intl-collator
  (is-equal "'[\" \",\"_\",\"-\",\"1\",\"10\",\"2\",\"a\",\"A\",\"á\",\"ä\",\"a1\",\"a10\",\"a2\",\"b\",\"B\",\"resume\",\"Resume\",\"résumé\",\"z\",\"Z\",\"あ\",\"ア\",\"亜\"]'"
            (js "JSON.stringify(['a','b','A','B','á','ä','z','Z','1','10','2','_','-',' ','あ','ア','亜','a1','a10','a2','résumé','resume','Resume'].sort(new Intl.Collator('en').compare))"))
  (is-equal "'[\"a\",\"a1\",\"a2\",\"A3\",\"a10\",\"b\"]'"
            (js "JSON.stringify(['a1','a10','a2','A3','b','a'].sort(new Intl.Collator('en', {numeric: true}).compare))"))
  (is-equal "'[[0,0,-1,-1],[0,-1,0,-1],[-1,-1,-1,-1],[0,-1,1,-1],[0,0,0,0]]'"
            (js "JSON.stringify([['a','A'],['a','á'],['a','b'],['A','á'],['a','a']].map(function (p) { return ['base','accent','case','variant'].map(function (s) { return new Intl.Collator('en', {sensitivity: s}).compare(p[0], p[1]) }) }))"))
  (is-equal "'[-1,1,0,-1,1,-1,-1,1,0,-1,1]'"
            (js "JSON.stringify(['a'.localeCompare('b'), 'b'.localeCompare('a'), 'a'.localeCompare('a'), 'a'.localeCompare('A'), 'A'.localeCompare('a'), 'a'.localeCompare('á'), 'a'.localeCompare('B'), 'résumé'.localeCompare('resume'), 'a'.localeCompare('á', undefined, {sensitivity: 'base'}), '2'.localeCompare('10', undefined, {numeric: true}), '2'.localeCompare('10')])"))
  (is-equal "'{\"locale\":\"en\",\"usage\":\"sort\",\"sensitivity\":\"variant\",\"ignorePunctuation\":false,\"collation\":\"default\",\"numeric\":false,\"caseFirst\":\"false\"}'"
            (js "JSON.stringify(new Intl.Collator('en').resolvedOptions())"))
  (is-equal 0 (clairn/js/builtins-intl::locale-compare-strings "é" "é"))
  (is-equal -1 (clairn/js/builtins-intl::locale-compare-strings "file2" "file10" :numeric t))
  (is-equal 0 (clairn/js/builtins-intl::locale-compare-strings "ABC" "abc" :sensitivity :base)))

(def-jdi-test intl-plural-rules
  (is-equal "'other/other one/one other/two other/few other/other other/other other/other other/other other/one other/two other/few other/one other/other other/other'"
            (js "[0,1,2,3,4,11,12,13,21,22,23,101,111,1.5].map(function (n) { return new Intl.PluralRules('en-US').select(n) + '/' + new Intl.PluralRules('en-US', {type: 'ordinal'}).select(n) }).join(' ')"))
  (is-equal "'other other'" (js "new Intl.PluralRules('ja').select(1) + ' ' + new Intl.PluralRules('ja', {type: 'ordinal'}).select(2)"))
  (is-equal "'{\"locale\":\"en\",\"type\":\"cardinal\",\"minimumIntegerDigits\":1,\"minimumFractionDigits\":0,\"maximumFractionDigits\":3,\"pluralCategories\":[\"one\",\"other\"],\"roundingIncrement\":1,\"roundingMode\":\"halfExpand\",\"roundingPriority\":\"auto\",\"trailingZeroDisplay\":\"auto\"}'"
            (js "JSON.stringify(new Intl.PluralRules('en-US').resolvedOptions())"))
  (is-equal "THROW TypeError: Constructor Intl.PluralRules requires 'new'" (js "Intl.PluralRules()")))

(def-jdi-test intl-relative-time-format
  (flet ((rtf (locale n unit)
           (js (format nil "new Intl.RelativeTimeFormat('~A').format(~A, '~A') + '/' + new Intl.RelativeTimeFormat('~A', {numeric: 'auto'}).format(~A, '~A') + '/' + new Intl.RelativeTimeFormat('~A', {style: 'short'}).format(~A, '~A')"
                       locale n unit locale n unit locale n unit))))
    (is-equal "'1 day ago/yesterday/1 day ago'" (rtf "en" -1 "day"))
    (is-equal "'in 1 day/tomorrow/in 1 day'" (rtf "en" 1 "day"))
    (is-equal "'in 0 days/today/in 0 days'" (rtf "en" 0 "day"))
    (is-equal "'3 days ago/3 days ago/3 days ago'" (rtf "en" -3 "days"))
    (is-equal "'in 1 hour/in 1 hour/in 1 hr.'" (rtf "en" 1 "hour"))
    (is-equal "'2 hours ago/2 hours ago/2 hr. ago'" (rtf "en" -2 "hours"))
    (is-equal "'in 5 minutes/in 5 minutes/in 5 min.'" (rtf "en" 5 "minute"))
    (is-equal "'30 seconds ago/30 seconds ago/30 sec. ago'" (rtf "en" -30 "second"))
    (is-equal "'in 1 week/next week/in 1 wk.'" (rtf "en" 1 "week"))
    (is-equal "'1 month ago/last month/1 mo. ago'" (rtf "en" -1 "month"))
    (is-equal "'in 2 quarters/in 2 quarters/in 2 qtrs.'" (rtf "en" 2 "quarter"))
    (is-equal "'1 year ago/last year/1 yr. ago'" (rtf "en" -1 "year"))
    (is-equal "'in 1.5 days/in 1.5 days/in 1.5 days'" (rtf "en" 1.5 "day"))
    (is-equal "'1,000 days ago/1,000 days ago/1,000 days ago'" (rtf "en" -1000 "day"))
    (is-equal "'in 0 seconds/now/in 0 sec.'" (rtf "en" 0 "second"))
    (is-equal "'1 日前/昨日/1 日前'" (rtf "ja" -1 "day"))
    (is-equal "'3 日後/3 日後/3 日後'" (rtf "ja" 3 "day"))
    (is-equal "'2 時間前/2 時間前/2 時間前'" (rtf "ja" -2 "hour"))
    (is-equal "'1 か月前/先月/1 か月前'" (rtf "ja" -1 "month"))
    (is-equal "'2 日後/明後日/2 日後'" (rtf "ja" 2 "day")))
  (is-equal "'[{\"type\":\"integer\",\"value\":\"3\",\"unit\":\"day\"},{\"type\":\"literal\",\"value\":\" days ago\"}]'"
            (js "JSON.stringify(new Intl.RelativeTimeFormat('en').formatToParts(-3, 'day'))"))
  (is-equal "THROW RangeError: Invalid unit argument for format() 'eon'" (js "new Intl.RelativeTimeFormat().format(1, 'eon')")))

(def-jdi-test intl-list-format
  (flet ((lf (locale options)
           (js (format nil "var lfo = new Intl.ListFormat('~A', ~A); [lfo.format([]), lfo.format(['A']), lfo.format(['A','B']), lfo.format(['A','B','C'])].join('|')"
                       locale options))))
    (is-equal "'|A|A and B|A, B, and C'" (lf "en" "undefined"))
    (is-equal "'|A|A or B|A, B, or C'" (lf "en" "{type: 'disjunction'}"))
    (is-equal "'|A|A, B|A, B, C'" (lf "en" "{type: 'unit'}"))
    (is-equal "'|A|A & B|A, B, & C'" (lf "en" "{style: 'short'}"))
    (is-equal "'|A|A B|A B C'" (lf "en" "{style: 'narrow', type: 'unit'}"))
    (is-equal "'|A|A、B|A、B、C'" (lf "ja" "undefined"))
    (is-equal "'|A|AまたはB|A、B、またはC'" (lf "ja" "{type: 'disjunction'}")))
  (is-equal "'[{\"type\":\"element\",\"value\":\"A\"},{\"type\":\"literal\",\"value\":\", \"},{\"type\":\"element\",\"value\":\"B\"},{\"type\":\"literal\",\"value\":\", and \"},{\"type\":\"element\",\"value\":\"C\"}]'"
            (js "JSON.stringify(new Intl.ListFormat('en').formatToParts(['A','B','C']))"))
  (is-equal "THROW TypeError: Iterable yielded 1 which is not a string" (js "new Intl.ListFormat().format([1])")))

(def-jdi-test intl-segmenter
  ;; e + combining acute, a, an emoji, a family joined with ZWJ, two flags, x, CR LF, y, ka + dakuten, Hangul jamo
  (is-equal "'2@0,1@2,2@3,8@5,4@13,4@17,1@21,2@22,1@24,2@25,3@27'"
            (js "var gs = [], it = new Intl.Segmenter().segment('e\\u0301a\\ud83d\\ude00\\ud83d\\udc68\\u200d\\ud83d\\udc69\\u200d\\ud83d\\udc67\\ud83c\\uddef\\ud83c\\uddf5\\ud83c\\uddfa\\ud83c\\uddf8x\\r\\nyか\\u3099\\u1100\\u1161\\u11a8')[Symbol.iterator](); for (var st = it.next(); !st.done; st = it.next()) gs.push(st.value.segment.length + '@' + st.value.index); gs.join(',')"))
  (is-equal "'[\"Hello+\",\",-\",\" -\",\"world+\",\"!-\",\" -\",\"It's+\",\" -\",\"3.14+\",\" -\",\"o'clock+\",\".-\"]'"
            (js "JSON.stringify(Array.from(new Intl.Segmenter('en', {granularity: 'word'}).segment(\"Hello, world! It's 3.14 o'clock.\"), function (s) { return s.segment + (s.isWordLike ? '+' : '-') }))"))
  (is-equal "'[\"Hello world. \",\"How are you? \",\"Fine!  \",\"Thanks.\"]'"
            (js "JSON.stringify(Array.from(new Intl.Segmenter('en', {granularity: 'sentence'}).segment('Hello world. How are you? Fine!  Thanks.'), function (s) { return s.segment }))"))
  (is-equal "'{\"segment\":\"b\",\"index\":1,\"input\":\"abc\"} undefined'"
            (js "var sg = new Intl.Segmenter('en').segment('abc'); JSON.stringify(sg.containing(1)) + ' ' + sg.containing(5)"))
  (is-equal "'今日|は|東京|に|。'"
            (js "Array.from(new Intl.Segmenter('ja', {granularity: 'word'}).segment('今日は東京に。'), function (s) { return s.segment }).join('|')"))
  ;; truncating a text by graphemes
  (is-equal "'ab\\ud83d\\ude00'" (js "JSON.stringify(Array.from(new Intl.Segmenter().segment('ab\\ud83d\\ude00cd')).slice(0, 3).map(function (s) { return s.segment }).join('')).slice(1, -1).replace(/[\\ud800-\\udfff]/g, function (c) { return '\\\\u' + c.charCodeAt(0).toString(16) })")))

(def-jdi-test intl-display-names
  (is-equal "'Japanese|American English|Japan|United States|US Dollar|Latin|French'"
            (js "var dn = function (type, code) { return new Intl.DisplayNames('en', {type: type}).of(code) }; [dn('language', 'ja'), dn('language', 'en-US'), dn('region', 'JP'), dn('region', 'US'), dn('currency', 'USD'), dn('script', 'Latn'), dn('language', 'fr')].join('|')"))
  (is-equal "'日本語|日本|アメリカ合衆国|米ドル|日本円'"
            (js "var dj = function (type, code) { return new Intl.DisplayNames('ja', {type: type}).of(code) }; [dj('language', 'ja'), dj('region', 'JP'), dj('region', 'US'), dj('currency', 'USD'), dj('currency', 'JPY')].join('|')"))
  (is-equal "'xx undefined'" (js "new Intl.DisplayNames('en', {type: 'language'}).of('xx') + ' ' + new Intl.DisplayNames('en', {type: 'language', fallback: 'none'}).of('xx')"))
  (is-equal "THROW TypeError: Incorrect DisplayNames information provided" (js "new Intl.DisplayNames('en')")))

(def-jdi-test intl-locale
  (flet ((locale (tag)
           (js (format nil "var lo = new Intl.Locale('~A'); [lo.toString(), lo.baseName, lo.language, lo.script, lo.region, lo.calendar, lo.hourCycle, lo.numberingSystem, lo.maximize().toString(), lo.minimize().toString()].join('|')" tag))))
    (is-equal "'en|en|en||||||en-Latn-US|en'" (locale "en"))
    (is-equal "'en-US|en-US|en||US||||en-Latn-US|en'" (locale "en-us"))
    (is-equal "'en-Latn-US|en-Latn-US|en|Latn|US||||en-Latn-US|en'" (locale "EN-latn-us"))
    (is-equal "'ja-JP|ja-JP|ja||JP||||ja-Jpan-JP|ja'" (locale "ja-JP"))
    (is-equal "'zh-Hant-TW|zh-Hant-TW|zh|Hant|TW||||zh-Hant-TW|zh-TW'" (locale "zh-Hant-TW"))
    (is-equal "'en-US-u-ca-gregory-hc-h23|en-US|en||US|gregory|h23||en-Latn-US-u-ca-gregory-hc-h23|en-u-ca-gregory-hc-h23'"
              (locale "en-US-u-ca-gregory-hc-h23"))
    (is-equal "'ja-u-nu-latn|ja|ja|||||latn|ja-Jpan-JP-u-nu-latn|ja-u-nu-latn'" (locale "ja-u-nu-latn")))
  (is-equal "'en-GB-u-ca-gregory-hc-h12-kn|true'"
            (js "var lg = new Intl.Locale('en', {region: 'GB', hourCycle: 'h12', calendar: 'gregory', numeric: true}); lg.toString() + '|' + lg.numeric"))
  (is-equal "'1/5/2024'" (js "new Intl.DateTimeFormat(new Intl.Locale('en-US')).format(new Date(2024, 0, 5))"))
  (is-equal "THROW TypeError: First argument to Intl.Locale constructor can't be empty or missing" (js "new Intl.Locale()")))

(def-jdi-test intl-locales
  (is-equal "'[[\"en-US\"],[\"ja-JP\",\"en-US\"],[]]'"
            (js "JSON.stringify([Intl.getCanonicalLocales('EN-us'), Intl.getCanonicalLocales(['ja-jp', 'en-US', 'ja-JP']), Intl.getCanonicalLocales()])"))
  (is-equal "THROW RangeError: Incorrect locale information provided" (js "Intl.getCanonicalLocales('en_US')"))
  (is-equal "'[\"en-US\",\"ja\"] true true'"
            (js "JSON.stringify(Intl.DateTimeFormat.supportedLocalesOf(['en-US', 'ja', 'xx-YY'])) + ' ' + Intl.supportedValuesOf('calendar').includes('gregory') + ' ' + Intl.supportedValuesOf('currency').includes('JPY')"))
  (is-equal "THROW RangeError: Invalid key : x" (js "Intl.supportedValuesOf('x')"))
  ;; the default locale of the embedder
  (is-equal "'2024/1/5 ja-JP 1,234.5'"
            (let ((clairn/js/builtins-intl::*intl-default-locale* "ja-JP"))
              (js "new Date(2024, 0, 5).toLocaleDateString() + ' ' + new Intl.DateTimeFormat().resolvedOptions().locale + ' ' + (1234.5).toLocaleString()"))))
