;;;; The user-agent style sheet (after the "Rendering" section of the HTML
;;;; Standard and Chromium's html.css) and presentational hints.

(defpackage :clairn/css/ua
  (:use :cl :clairn/util)
  (:import-from :clairn/dom)
  (:import-from :clairn/css/syntax #:parse-css-float #:component-values-from-string #:split-on-ws)
  (:import-from :clairn/css/selector #:dir-attribute-state #:element-directionality)
  (:import-from :clairn/css/values #:make-dim #:make-pct #:color #:make-color #:keyword-of
                #:*named-colors* #:parse-hex-color #:resolve-css-url)
  (:import-from :clairn/css/properties #:prop-name #:find-prop #:p-font-family #:parse-longhand
                #:parse-property-value)
  (:export #:*ua-stylesheet-source* #:*noscript-source* #:*json-document-source*
           #:json-mime-type-p #:*quirks-stylesheet-source* #:presentational-hints))
(in-package :clairn/css/ua)

(defparameter *ua-stylesheet-source* "
@namespace url(http://www.w3.org/1999/xhtml);
@namespace svg url(http://www.w3.org/2000/svg);
@namespace math url(http://www.w3.org/1998/Math/MathML);
html, body, address, blockquote, center, dialog, div, figure, figcaption, footer, form,
header, hr, legend, listing, main, p, plaintext, pre, search, xmp, article, aside, h1, h2,
h3, h4, h5, h6, hgroup, nav, section, dir, dd, dl, dt, menu, ol, ul, fieldset, details,
summary, optgroup, option { display: block }
[hidden]:not([hidden=until-found i]), area, base, basefont, datalist, head, link, meta, noembed, noframes, param, rp,
script, style, template, title { display: none }
[hidden=until-found i] { content-visibility: hidden }
dialog:not([open]) { display: none }
input[type=hidden i] { display: none !important }
slot { display: contents }
body { margin: 8px }
address { font-style: italic }
blockquote, figure { margin-block: 1em; margin-inline: 40px }
center { text-align: -webkit-center }
hr { color: gray; border-style: inset; border-width: 1px; margin: 0.5em auto;
     overflow: hidden; box-sizing: content-box }
p, dl, listing, plaintext, pre, xmp, menu, dir, ol, ul { margin-block: 1em }
dl dl, dl ol, dl ul, ol dl, ol ol, ol ul, ul dl, ul ol, ul ul, dir dl, dir ol, dir ul, dir menu,
dir dir, dl dir, dl menu, ol dir, ol menu, ul dir, ul menu, menu dl, menu ol, menu ul, menu dir,
menu menu { margin-block: 0 }
listing, plaintext, pre, xmp { font-family: monospace; white-space: pre }
dd { margin-inline-start: 40px }
dir, menu, ol, ul { padding-inline-start: 40px }
ol { list-style-type: decimal }
dir, menu, ul { list-style-type: disc }
:is(dir, menu, ol, ul) :is(dir, menu, ul) { list-style-type: circle }
:is(dir, menu, ol, ul) :is(dir, menu, ol, ul) :is(dir, menu, ul) { list-style-type: square }
li { display: list-item; text-align: match-parent }
cite, dfn, em, i, var { font-style: italic }
b, strong { font-weight: bolder }
code, kbd, samp, tt { font-family: monospace }
big { font-size: larger }
small { font-size: smaller }
sub { vertical-align: sub; font-size: smaller }
sup { vertical-align: super; font-size: smaller }
ruby { display: ruby }
rt { display: ruby-text; font-size: 50%; text-align: start; line-height: normal;
     white-space: nowrap }
:link { color: -webkit-link; cursor: pointer }
:visited { color: -webkit-link }
:link, :visited { text-decoration: underline }
:link:active, :visited:active { color: -webkit-activelink }
:focus-visible { outline: auto 1px -webkit-focus-ring-color }
mark { background: yellow; color: black }
abbr[title], acronym[title] { text-decoration: dotted underline }
ins, u { text-decoration: underline }
del, s, strike { text-decoration: line-through }
q::before { content: open-quote }
q::after { content: close-quote }
br { display: inline }
nobr { white-space: nowrap }
wbr { display: inline }
bdi, output { unicode-bidi: isolate }
bdo { unicode-bidi: bidi-override }
h1 { margin-block: 0.67em; font-size: 2em; font-weight: bold }
h2 { margin-block: 0.83em; font-size: 1.5em; font-weight: bold }
h3 { margin-block: 1em; font-size: 1.17em; font-weight: bold }
h4 { margin-block: 1.33em; font-size: 1em; font-weight: bold }
h5 { margin-block: 1.67em; font-size: 0.83em; font-weight: bold }
h6 { margin-block: 2.33em; font-size: 0.67em; font-weight: bold }
table { display: table; box-sizing: border-box; border-spacing: 2px; border-collapse: separate;
        text-indent: initial; border-color: gray }
caption { display: table-caption; text-align: center }
colgroup, colgroup[hidden] { display: table-column-group }
col, col[hidden] { display: table-column }
thead, thead[hidden] { display: table-header-group; vertical-align: middle;
                       border-color: inherit }
tbody, tbody[hidden] { display: table-row-group; vertical-align: middle; border-color: inherit }
tfoot, tfoot[hidden] { display: table-footer-group; vertical-align: middle;
                       border-color: inherit }
tr, tr[hidden] { display: table-row; vertical-align: inherit; border-color: inherit }
td, th, td[hidden], th[hidden] { display: table-cell; vertical-align: inherit; padding: 1px }
th { font-weight: bold; text-align: -webkit-center }
thead[hidden], tbody[hidden], tfoot[hidden], tr[hidden], td[hidden], th[hidden],
colgroup[hidden], col[hidden] { visibility: collapse }
table[rules=none i], table[rules=groups i], table[rules=rows i], table[rules=cols i],
table[rules=all i] { border-collapse: collapse }
table[border] { border-style: outset }
table[frame=void i] { border-style: hidden }
table[border]:not([border='0']) > tr > td, table[border]:not([border='0']) > tr > th,
table[border]:not([border='0']) > thead > tr > td, table[border]:not([border='0']) > thead > tr > th,
table[border]:not([border='0']) > tbody > tr > td, table[border]:not([border='0']) > tbody > tr > th,
table[border]:not([border='0']) > tfoot > tr > td, table[border]:not([border='0']) > tfoot > tr > th {
  border-width: 1px; border-style: inset }
img, video, canvas, embed, object, iframe { overflow: clip }
iframe { border: 2px inset }
video { object-fit: contain }
audio:not([controls]) { display: none }
svg|svg:not(:root) { overflow: hidden }
input, select, button, textarea {
  display: inline-block; font-size: 13.3333px; font-family: Arial; font-weight: 400;
  font-style: normal; line-height: normal; color: fieldtext; letter-spacing: normal;
  word-spacing: normal; text-transform: none; text-indent: 0; text-shadow: none;
  text-align: start; margin: 0; cursor: text }
input, select, button, textarea, progress, meter { appearance: auto }
input, textarea { background-color: field; border: 2px inset light-dark(#767676, #858585);
                  padding-block: 1px; padding-inline: 2px }
input::placeholder, textarea::placeholder { color: #757575 }
input[type=search i] { box-sizing: border-box }
input:not([type]), input[type=text i], input[type=search i], input[type=email i],
input[type=url i], input[type=tel i], input[type=password i], input[type=number i] {
  white-space: pre; overflow: hidden }
textarea { font-family: monospace; white-space: pre-wrap; overflow-wrap: break-word;
           padding: 2px; border-width: 1px; border-style: solid;
           overflow: auto; resize: both }
select { background-color: buttonface; border: 1px solid light-dark(#767676, #858585);
         white-space: pre;
         cursor: default; border-radius: 0; padding-block: 1px; padding-inline: 4px 0;
         overflow: hidden;
         box-sizing: border-box }
button, input[type=button i], input[type=submit i], input[type=reset i],
input[type=file i]::file-selector-button {
  background-color: buttonface; color: buttontext; border: 2px outset buttonborder;
  padding-block: 1px; padding-inline: 6px; text-align: center; cursor: default;
  box-sizing: border-box }
/* (the label of an input button is kept as written; a <button> inherits white-space) */
input[type=button i], input[type=submit i], input[type=reset i] { white-space: pre }
input[type=checkbox i], input[type=radio i] {
  width: 13px; height: 13px; margin: 3px 3px 3px 4px; padding: 0; border: initial;
  background-color: initial; cursor: default; box-sizing: border-box }
input[type=radio i] { border-radius: 50%; margin: 3px 3px 0 5px }
input[type=range i] { margin: 2px; padding: 0 }
input[type=color i] { width: 50px; height: 27px; padding: 1px 2px; border: 1px solid buttonborder;
                      box-sizing: border-box; background-color: buttonface }
input[type=file i] { padding: 0; white-space: pre; overflow: hidden }
input[type=date i], input[type=time i], input[type=datetime-local i], input[type=month i],
input[type=week i] {
  font-family: monospace; padding: 0 0 0 1px; border-width: 2px; white-space: pre;
  overflow: hidden }
input[type=image i] { cursor: pointer; border: 0; padding: 0; background: none }
input[type=range i], input[type=file i] { border: 0; background: none }
input[type=file i]::file-selector-button { margin-inline-end: 4px; height: 100% }
select[multiple], select[size]:not([size='0']):not([size='1']) {
  padding: 0; overflow-x: hidden; overflow-y: auto; vertical-align: text-bottom;
  background-color: field }
progress { display: inline-block; box-sizing: border-box; width: 10em; height: 1em;
           vertical-align: -0.2em }
meter { display: inline-block; box-sizing: border-box; width: 5em; height: 1em;
        vertical-align: -0.2em }
option { white-space: nowrap; padding-block: 0 1px; padding-inline: 2px; min-block-size: 1.2em }
/* disabled controls (Chrome's colors) */
input:disabled, textarea:disabled {
  color: light-dark(#545454, #aaa);
  background-color: light-dark(rgba(239, 239, 239, 0.3), rgba(59, 59, 59, 0.3));
  border-color: rgba(118, 118, 118, 0.3) }
input[type=checkbox i]:disabled, input[type=radio i]:disabled { background-color: initial;
                                                                border-color: currentcolor }
input[type=range i]:disabled, input[type=file i]:disabled, input[type=image i]:disabled {
  background-color: transparent }
input[type=range i]:disabled { color: #c5c5c5 }
button:disabled, input[type=button i]:disabled, input[type=submit i]:disabled,
input[type=reset i]:disabled, input[type=color i]:disabled,
input[type=file i]:disabled::file-selector-button {
  color: light-dark(rgba(16, 16, 16, 0.3), rgba(255, 255, 255, 0.3));
  background-color: light-dark(rgba(239, 239, 239, 0.3), rgba(19, 1, 1, 0.3));
  border-color: light-dark(rgba(118, 118, 118, 0.3), rgba(195, 195, 195, 0.3)) }
select:disabled { color: light-dark(#808080, #aaa); border-color: rgba(118, 118, 118, 0.3);
                  opacity: 0.7 }
optgroup { font-weight: bolder }
fieldset { margin-inline: 2px; padding: 0.35em 0.75em 0.625em;
           border: 2px groove threedface; min-width: min-content }
legend { padding-inline: 2px }
label { cursor: default }
details > summary:first-of-type { display: list-item; list-style: disclosure-closed inside }
details[open] > summary:first-of-type { list-style-type: disclosure-open }
details::details-content { display: block }
dialog { position: absolute; left: 0; right: 0; width: fit-content; height: fit-content;
         margin: auto; border: solid; padding: 1em; background: canvas; color: canvastext }
dialog:modal { overflow: auto; position: fixed; top: 0; bottom: 0;
               max-width: calc(100% - 6px - 2em); max-height: calc(100% - 6px - 2em) }
dialog:modal::backdrop { display: block; position: fixed; top: 0; right: 0; bottom: 0; left: 0;
                   background: rgba(0, 0, 0, 0.1) }
:popover-open::backdrop { display: block; position: fixed; top: 0; right: 0; bottom: 0; left: 0;
                          pointer-events: none !important; background-color: transparent }
[popover] { position: fixed; top: 0; right: 0; bottom: 0; left: 0; width: fit-content;
            height: fit-content; margin: auto; border: solid; padding: 0.25em; overflow: auto;
            color: canvastext; background-color: canvas }
[popover]:not(:popover-open):not(dialog[open]) { display: none }
dialog:popover-open { display: block }
noscript { display: none }
img[align=left i] { float: left }
img[align=right i] { float: right }
table[align=left i] { float: left }
table[align=right i] { float: right }
textarea[dir=auto i], pre[dir=auto i] { unicode-bidi: plaintext }
frameset, frame { display: block }
marquee { display: inline-block; overflow: hidden }
math|math { display: inline-block }
")

(defparameter *noscript-source* "noscript { display: inline }"
  "Added when scripting is disabled.")

(defparameter *json-document-source* "
body { margin: 0 }
pre { white-space: pre-wrap; overflow-wrap: break-word; padding-top: 20px }
.json-formatter-container { position: fixed; top: 0; left: 0; right: 0; height: 19px;
  background-color: #f0f0f0; border-bottom: 1px solid #bbb; font-size: 13px }
"
  "Added for a document that shows a JSON response (as Chrome's JSON viewer:
its bar with the Pretty-print checkbox at the top, the text below).")

(defun json-mime-type-p (type)
  "True when the MIME type TYPE (lowercase, without parameters) is JSON, as
Chrome's: application/json, text/json, or one with the +json suffix."
  (and type
       (or (string= type "application/json") (string= type "text/json")
           (let ((n (length type)))
             (and (> n 5) (string= type "+json" :start1 (- n 5)))))))

(defparameter *quirks-stylesheet-source* "
table { font-weight: initial; font-style: initial; font-variant: initial; font-size: initial;
        line-height: initial; white-space: initial; text-align: initial }
img[align=absmiddle i] { vertical-align: middle }
")

;;; ---- presentational hints: attributes that map to declarations

(defun hint-length (text &optional (allow-percent t))
  "The specified length of a dimension attribute (\"100\", \"50%\"), or NIL."
  (let* ((text (strip-ascii-whitespace text))
         (end (or (position-if-not (lambda (c) (or (ascii-digit-p c) (char= c #\.))) text)
                  (length text))))
    (and (plusp end)
         (let ((number (handler-case
                        (parse-css-float (coerce text 'simple-string) 0 end) (error () nil))))
           (and number
                (if (and allow-percent (< end (length text)) (char= (char text end) #\%))
                    (make-pct number)
                    number))))))

(defun svg-length-hint (property text)
  "The specified value of an SVG geometry attribute (\"24\", \"1em\", \"50%\"):
a CSS length or percentage, where a bare number is in px.  NIL when invalid."
  (let* ((text (strip-ascii-whitespace text))
         (number (hint-length text nil)))
    (if (and number (= (length text) (or (position-if-not
                                           (lambda (c) (or (ascii-digit-p c) (char= c #\.)))
                                           text)
                                          (length text))))
        number
        (let ((value (handler-case
                         (parse-longhand property
                                         (split-on-ws (component-values-from-string text)))
                       (error () nil))))
          (and value (not (keywordp value)) value)))))

(defun hint-pixels (text)
  (let ((n (parse-integer text :junk-allowed t)))
    (and n (>= n 0) (coerce n 'double-float))))

(defun legacy-color (text)
  "The color of a legacy color attribute (bgcolor, text, <font color>)."
  (let* ((text (strip-ascii-whitespace text))
         (lower (ascii-downcase text)))
    (cond ((zerop (length text)) nil)
          ((string= lower "transparent") nil)
          ((gethash lower *named-colors*))
          ((and (= (length text) 4) (char= (char text 0) #\#)
                (every #'ascii-hex-digit-p (subseq text 1)))
           (parse-hex-color (subseq text 1)))
          (t
           ;; "rules for parsing a legacy color value"
           (let* ((s (map 'string (lambda (c) (if (> (char-code c) #xFFFF) #\0 c)) text))
                  (s (if (> (length s) 128) (subseq s 0 128) s))
                  (s (if (and (plusp (length s)) (char= (char s 0) #\#)) (subseq s 1) s))
                  (s (map 'string (lambda (c) (if (ascii-hex-digit-p c) c #\0)) s)))
             (loop while (or (zerop (length s)) (/= 0 (mod (length s) 3)))
                   do (setf s (concat s "0")))
             (let* ((n (/ (length s) 3))
                    (r (subseq s 0 n)) (g (subseq s n (* 2 n))) (b (subseq s (* 2 n))))
               (when (> n 8)
                 (setf r (subseq r (- n 8)) g (subseq g (- n 8)) b (subseq b (- n 8)) n 8))
               (loop while (and (> n 2) (char= (char r 0) #\0) (char= (char g 0) #\0)
                                (char= (char b 0) #\0))
                     do (setf r (subseq r 1) g (subseq g 1) b (subseq b 1))
                        (decf n))
               (when (> n 2)
                 (setf r (subseq r 0 2) g (subseq g 0 2) b (subseq b 0 2)))
               (make-color (parse-integer r :radix 16) (parse-integer g :radix 16)
                           (parse-integer b :radix 16))))))))

(defparameter *hint-attributes*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (name '("dir" "bgcolor" "background" "text" "marginheight" "topmargin" "bottommargin"
                    "marginwidth" "leftmargin" "rightmargin" "color" "face" "size" "width"
                    "height" "align" "valign" "nowrap" "border" "cellspacing" "bordercolor"
                    "hspace" "vspace" "frameborder" "noshade" "clear" "type" "wrap" "rows")
                  table)
      (setf (gethash name table) t)))
  "The attributes that PRESENTATIONAL-HINTS reads on an HTML element: one
without them (other than the elements below) has no hints.")

(defun presentational-hints (element)
  "A list of (PROP . specified-value) for the presentational attributes of
ELEMENT; ((:logical PROP) . specified-value) for PROP of horizontal-tb put
on the side of the element's writing mode."
  (unless (eq (clairn/dom:element-namespace element) :html)
    (return-from presentational-hints
      (let ((hints '()))
        (flet ((add (name value)
                 (when value (push (cons (find-prop name) value) hints)))
               (add-attribute (name text)
                 ;; (as a declaration: var() in it is substituted, as Chrome does)
                 (dolist (pair (parse-property-value name (component-values-from-string text)))
                   (push pair hints))))
          ;; SVG presentation attributes that matter to us
          (let ((fill (clairn/dom:get-attribute element "fill"))
                (stroke (clairn/dom:get-attribute element "stroke"))
                (opacity (clairn/dom:get-attribute element "opacity"))
                (width (clairn/dom:get-attribute element "width"))
                (height (clairn/dom:get-attribute element "height")))
            (when fill (add-attribute "fill" fill))
            (when stroke (add-attribute "stroke" stroke))
            ;; (the opacity of the box of an <svg> too)
            (when opacity (add-attribute "opacity" opacity))
            (when (string= (clairn/dom:element-local-name element) "svg")
              ;; (the document element of an SVG document fills the
              ;; viewport: its width and height default to 100%)
              (let ((root (clairn/dom:document-p (clairn/dom:node-parent element))))
                (when (or width root)
                  (add "width" (svg-length-hint "width" (or width "100%"))))
                (when (or height root)
                  (add "height" (svg-length-hint "height" (or height "100%"))))))))
        hints)))
  (let ((name (clairn/dom:element-local-name element))
        (hints '()))
    (unless (or (some (lambda (a) (gethash (clairn/dom:attr-name a) *hint-attributes*))
                      (clairn/dom:element-attributes element))
                ;; a cell takes the cellpadding of its table
                (string= name "td") (string= name "th")
                ;; takes its direction from its text
                (string= name "bdi")
                ;; text fields have a default size
                (string= name "input") (string= name "textarea"))
      (return-from presentational-hints
        (cond ((string= name "font") nil)
              (t nil))))
    (labels ((attr (n) (clairn/dom:get-attribute element n))
             (add (prop-name value)
               (when value (push (cons (find-prop prop-name) value) hints)))
             (is (&rest names) (member name names :test #'string=))
             (dimension (attribute property)
               (let ((v (attr attribute)))
                 (when v (add property (hint-length v)))))
             (align-hint (v)
               (let ((v (ascii-downcase v)))
                 (cond ((string= v "left") :-webkit-left)
                       ((string= v "right") :-webkit-right)
                       ((or (string= v "center") (string= v "middle")) :-webkit-center)
                       ((string= v "justify") :justify)
                       (t nil)))))
      ;; dir: the direction, and the content is isolated (as Chrome does)
      (let ((state (dir-attribute-state element)))
        (when (or state (is "bdi"))
          (add "direction" (element-directionality element))
          (when (and state (not (is "bdi" "bdo" "output")))
            (add "unicode-bidi" :isolate))))
      ;; background color and image
      (when (is "body" "table" "thead" "tbody" "tfoot" "tr" "td" "th" "marquee")
        (let ((bgcolor (attr "bgcolor")))
          (when bgcolor (add "background-color" (legacy-color bgcolor))))
        (let ((background (attr "background")))
          (when (and background (plusp (length (strip-ascii-whitespace background))))
            (add "background-image" (list (resolve-css-url (strip-ascii-whitespace background)))))))
      (when (is "body")
        (let ((text (attr "text")))
          (when text (add "color" (legacy-color text))))
        (dolist (pair '(("marginheight" "margin-top" "margin-bottom")
                        ("topmargin" "margin-top")
                        ("bottommargin" "margin-bottom")
                        ("marginwidth" "margin-left" "margin-right")
                        ("leftmargin" "margin-left")
                        ("rightmargin" "margin-right")))
          (let ((v (attr (first pair))))
            (when v
              (let ((px (hint-pixels v)))
                (dolist (p (rest pair)) (add p px)))))))
      (when (is "font")
        (let ((color (attr "color")) (face (attr "face")) (size (attr "size")))
          (when color (add "color" (legacy-color color)))
          (when face
            (add "font-family" (p-font-family (component-values-from-string face))))
          (when size
            (let* ((text (strip-ascii-whitespace size))
                   (relative (and (plusp (length text)) (find (char text 0) "+-")))
                   (n (parse-integer text :junk-allowed t)))
              (when n
                (let ((value (max 1 (min 7 (if relative (+ 3 n) n)))))
                  (add "font-size" (ecase value
                                     (1 :x-small) (2 :small) (3 :medium) (4 :large)
                                     (5 :x-large) (6 :xx-large) (7 :xxx-large)))))))))
      ;; dimensions (not a canvas's: they are the size of its bitmap, its
      ;; natural size, and its aspect ratio below)
      (when (is "table" "td" "th" "col" "colgroup" "img" "iframe" "embed" "object" "video"
                "input" "hr" "marquee" "source" "svg")
        (unless (and (is "td" "th" "col" "colgroup")
                     (equal (attr "width") "0"))
          (dimension "width" "width")))
      (when (is "table" "td" "th" "tr" "thead" "tbody" "tfoot" "img" "iframe" "embed" "object"
                "video" "input" "marquee" "source" "svg")
        (dimension "height" "height"))
      (when (is "img" "video" "canvas")
        ;; width and height give the aspect ratio before the image loads
        (let ((w (and (attr "width") (hint-pixels (attr "width"))))
              (h (and (attr "height") (hint-pixels (attr "height")))))
          (when (and w h (plusp w) (plusp h))
            (add "aspect-ratio" (list :auto (float w 1d0) (float h 1d0))))))
      ;; alignment
      (let ((align (attr "align")))
        (when align
          (let ((lower (ascii-downcase align)))
            (cond ((is "table" "hr")
                   (cond ((string= lower "center")
                          (add "margin-left" :auto) (add "margin-right" :auto))
                         ((and (is "hr") (string= lower "left"))
                          (add "margin-left" 0d0) (add "margin-right" :auto))
                         ((and (is "hr") (string= lower "right"))
                          (add "margin-left" :auto) (add "margin-right" 0d0))))
                  ((is "img" "iframe" "embed" "object" "input")
                   (cond ((member lower '("top" "texttop") :test #'string=)
                          (add "vertical-align" (if (string= lower "top") :top :text-top)))
                         ((member lower '("middle" "absmiddle" "abscenter") :test #'string=)
                          (add "vertical-align" :middle))
                         ((member lower '("bottom" "absbottom") :test #'string=)
                          (add "vertical-align" :baseline))))
                  ((is "caption")
                   (when (string= lower "bottom") (add "caption-side" :bottom)))
                  ;; (h1-h6 are as other elements in Chrome: center, not -webkit-center)
                  ((is "div" "p" "td" "th" "tr" "thead" "tbody"
                       "tfoot" "col" "colgroup" "center" "legend")
                   (add "text-align" (align-hint align))
                   ;; as Chrome, a legend's align moves the box itself
                   (when (is "legend")
                     (cond ((string= lower "left") (add "justify-self" :left))
                           ((string= lower "center") (add "justify-self" :center))
                           ((string= lower "right") (add "justify-self" :right)))))
                  ;; (the form controls and marquee do not take it)
                  ((is "button" "select" "textarea" "marquee"))
                  (t
                   ;; any other element (blockquote, section, li, span ...): the
                   ;; value is a text-align keyword, "middle" is center (as Chrome
                   ;; does; note.com's embedded tweets: <blockquote align=center>)
                   (add "text-align"
                        (if (string= lower "middle")
                            :center
                            (let ((k (find (strip-ascii-whitespace lower)
                                           '("start" "end" "left" "right" "center" "justify"
                                             "match-parent" "-webkit-center" "-webkit-left"
                                             "-webkit-right" "-webkit-match-parent")
                                           :test #'string=)))
                              (and k (keyword-of k))))))))))
      (when (is "td" "th" "tr" "thead" "tbody" "tfoot" "col" "colgroup")
        (let ((valign (attr "valign")))
          (when valign
            (let ((k (keyword-of valign)))
              (when (member k '(:top :middle :bottom :baseline))
                (add "vertical-align" k))))))
      (when (and (is "td" "th") (attr "nowrap"))
        (add "white-space" :nowrap)
        (add "text-wrap-mode" :nowrap))
      ;; tables
      (when (is "table")
        (let ((border (attr "border")))
          (when border
            (let ((px (or (hint-pixels border) 1d0)))
              (dolist (side '("top" "right" "bottom" "left"))
                (add (concat "border-" side "-width") px)))))
        (let ((spacing (attr "cellspacing")))
          (when spacing
            (let ((px (hint-pixels spacing)))
              (when px (add "border-spacing" (cons px px))))))
        (let ((color (attr "bordercolor")))
          (when color
            (let ((c (legacy-color color)))
              (when c
                (dolist (side '("top" "right" "bottom" "left"))
                  (add (concat "border-" side "-color") c)
                  (add (concat "border-" side "-style") :solid)))))))
      (when (is "td" "th")
        ;; cellpadding of the table
        (let ((table (do ((a (clairn/dom:node-parent element) (clairn/dom:node-parent a)))
                         ((not (clairn/dom:element-p a)) nil)
                       (when (string= (clairn/dom:element-local-name a) "table")
                         (return a)))))
          (when table
            (let ((padding (clairn/dom:get-attribute table "cellpadding")))
              (when padding
                (let ((px (hint-pixels padding)))
                  (when px
                    (dolist (side '("top" "right" "bottom" "left"))
                      (add (concat "padding-" side) px)))))))))
      ;; images and embedded content
      (when (is "img" "iframe" "embed" "object" "input")
        (let ((hspace (attr "hspace")) (vspace (attr "vspace")) (border (attr "border")))
          (when hspace
            (let ((px (hint-pixels hspace)))
              (add "margin-left" px) (add "margin-right" px)))
          (when vspace
            (let ((px (hint-pixels vspace)))
              (add "margin-top" px) (add "margin-bottom" px)))
          (when (and border (is "img" "object" "input"))
            (let ((px (hint-pixels border)))
              (when px
                (dolist (side '("top" "right" "bottom" "left"))
                  (add (concat "border-" side "-width") px)
                  (add (concat "border-" side "-style") :solid)))))))
      (when (is "iframe")
        (let ((frameborder (attr "frameborder")))
          (when (and frameborder (eql (parse-integer frameborder :junk-allowed t) 0))
            (dolist (side '("top" "right" "bottom" "left"))
              (add (concat "border-" side "-width") 0d0)))))
      (when (is "hr")
        (let ((color (attr "color")) (size (attr "size")) (noshade (attr "noshade")))
          (when color
            (add "color" (legacy-color color))
            (dolist (side '("top" "right" "bottom" "left"))
              (add (concat "border-" side "-style") :solid)))
          (when noshade
            (dolist (side '("top" "right" "bottom" "left"))
              (add (concat "border-" side "-style") :solid)))
          (when size
            (let ((px (hint-pixels size)))
              (when (and px (> px 1)) (add "height" (- px 2)))))))
      (when (is "br")
        (let ((clear (attr "clear")))
          (when clear
            (let ((k (keyword-of clear)))
              (add "clear" (case k ((:left :right) k) ((:all :both) :both) (t nil)))))))
      (when (is "ol" "ul" "li")
        (let ((type (attr "type")))
          (when type
            (add "list-style-type"
                 (cond ((string= type "1") :decimal)
                       ((string= type "a") :lower-alpha)
                       ((string= type "A") :upper-alpha)
                       ((string= type "i") :lower-roman)
                       ((string= type "I") :upper-roman)
                       (t (let ((k (keyword-of type)))
                            (and (member k '(:disc :circle :square :none)) k))))))))
      (when (is "pre")
        (when (attr "wrap") (add "white-space" :pre-wrap) (add "text-wrap-mode" :wrap)))
      (when (is "textarea")
        ;; rows give the block size: lines (the inline size of cols
        ;; characters is an intrinsic width, in the layout)
        (let ((rows (or (and (attr "rows") (parse-integer (attr "rows") :junk-allowed t)) 2)))
          (push (cons (list :logical (find-prop "height")) (make-dim (max 1 rows) :lh)) hints)))
      ;; (the width of a text input comes from its size attribute and its
      ;; font: an intrinsic width, in the layout)
      )
    hints))
