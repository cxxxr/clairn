(defpackage :clairn-tests/css/syntax
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/css #:*media-height* #:*media-width* #:+rotate+ #:+scale+ #:+state-focus+
                           #:+state-focus-visible+ #:+state-hover+ #:at-rule-name #:at-rule-prelude
                           #:at-rule-rules #:color #:component-values-from-string
                           #:container-condition-matches-p #:container-query-axes
                           #:container-query-name #:container-query-scroll-state-p
                           #:csel-specificity #:decl-important #:decl-name #:decl-value #:gradient
                           #:individual-transform-functions #:make-specificity #:make-style-engine
                           #:media-matches-p #:parse-container-prelude #:parse-stylesheet
                           #:property-value-string #:query-selector-all #:restyle-containers
                           #:rule-selectors #:selector-list-from-string
                           #:serialize-component-values #:style-document #:style-rule-children
                           #:style-rule-declarations #:style-rule-p #:stylesheet-rules #:tokenize
                           #:update-container-scroll-states #:update-container-sizes)
  (:import-from :clairn/css/cascade)
  (:import-from :clairn/css/properties)
  (:import-from :clairn/css/selector)
  (:import-from :clairn/css/syntax)
  (:import-from :clairn/css/values)
  (:import-from :clairn/css/vars)
  (:import-from :clairn/dom)
  (:import-from :clairn/html))

(in-package :clairn-tests/css/syntax)

(defun tok (string) (coerce (tokenize string) 'list))

(deftest css-tokens
  (is-equal '((:ident . "a") :ws (:number . 1) :ws (:dimension 2.5d0 . "px") :ws
              (:percentage . 50) :ws (:hash . "0f0") :ws (:id . "id") :ws
              (:string . "s\"x") :ws (:url . "a.png") :ws (:function . "rgb")
              (:number . 1) #\))
            (tok "a 1 2.5px 50% #0f0 #id 's\"x' url( a.png ) rgb(1)"))
  (is-equal '((:at . "media") :ws (:ident . "screen") #\{ #\}) (tok "@media screen{}"))
  (is-equal '((:ident . "a") (:ident . "b")) (tok "a/* c */b"))
  (is-equal '((:dimension -1.5d0 . "em") :ws (:number . 1000d0) :ws (:ident . "-x")
              :ws (:ident . "--y"))
            (tok "-1.5em 1e3 -x --y"))
  (is-equal '((:ident . "aé") :ws (:ident . "a b")) (tok "a\\e9  a\\ b"))
  (is-equal '(:cdo :cdc) (tok "<!---->")))

(defun rules (css) (stylesheet-rules (parse-stylesheet css)))

(deftest css-rules
  (let* ((rs (rules "a, b > c { color: red; margin: 0 auto !important } @media (min-width: 10px) { p { x: y } } @import url(x.css) screen;"))
         (r (first rs)))
    (is-equal 3 (length rs))
    (is (style-rule-p r))
    (is-equal 2 (length (rule-selectors r)))
    (let ((ds (style-rule-declarations r)))
      (is-equal '("color" "margin") (mapcar #'decl-name ds))
      (is-equal '(nil t) (mapcar #'decl-important ds))
      (is-equal "0 auto" (serialize-component-values (decl-value (second ds)))))
    (is-equal "media" (at-rule-name (second rs)))
    (is-equal 1 (length (at-rule-rules (second rs))))
    (is-equal "import" (at-rule-name (third rs)))))

(deftest css-nesting
  (let* ((rs (rules ".a { color: red; &:hover { color: blue } .b { x: y } @media print { color: black } }"))
         (r (first rs)))
    (is-equal 1 (length (style-rule-declarations r)))
    (is-equal 3 (length (style-rule-children r)))))

(defun doc (html) (clairn/html:parse-html html))

(defun ids (elements)
  (mapcar (lambda (e) (or (clairn/dom:element-id e) (clairn/dom:element-local-name e)))
          elements))

(deftest selector-matching
  (let ((d (doc "<div id=a class='x y'><p id=b>1</p><p id=c class=y lang=en>2<span id=d></span></p><a id=e href=#>l</a><input id=f disabled></div><div id=g></div>")))
    (flet ((q (s) (ids (query-selector-all d s))))
      (is-equal '("b" "c") (q "p"))
      (is-equal '("a" "c") (q ".y"))
      (is-equal '("a") (q "div.x.y"))
      (is-equal '("d") (q "#a > p span"))
      (is-equal '("c") (q "p + p"))
      (is-equal '("c" "e" "f") (q "#b ~ *"))
      (is-equal '("b") (q "p:first-child"))
      (is-equal '("f") (q "#a > :last-child"))
      (is-equal '("c") (q "p:nth-child(2)"))
      (is-equal '("b" "e") (q "#a > :nth-child(odd)"))
      (is-equal '("b" "e" "f") (q "#a > :not(.y)"))
      (is-equal '("b" "c") (q ":is(p, h1)"))
      (is-equal '("a" "c") (q ":has(> span, > p)"))
      (is-equal '("e") (q "a:link"))
      (is-equal '("e") (q "[href]"))
      (is-equal '("c") (q "[lang|=en]"))
      (is-equal '("a") (q "[class~=x]"))
      (is-equal '("f") (q ":disabled"))
      (is-equal '("g") (q "div:empty"))
      (is-equal '("html") (q ":root")))))

(deftest selector-specificity
  (flet ((spec (s) (csel-specificity (first (selector-list-from-string s)))))
    (is-equal (make-specificity 0 0 1) (spec "p"))
    (is-equal (make-specificity 1 1 1) (spec "p#a.b"))
    (is-equal (make-specificity 0 2 1) (spec "a:hover[href]"))
    (is-equal (make-specificity 1 0 0) (spec ":is(p, #a)"))
    (is-equal (make-specificity 0 0 0) (spec ":where(p, #a)"))
    (is-equal (make-specificity 0 0 2) (spec "p::before"))
    (is-equal :invalid (selector-list-from-string "p >"))
    (is-equal :invalid (selector-list-from-string "p:unknown"))))

(deftest selectors-after-pseudo-elements
  ;; (what Chrome accepts after a pseudo-element)
  (flet ((valid (s) (not (eq (selector-list-from-string s) :invalid))))
    (is (not (valid "div::before:hover")))
    (is (not (valid "::placeholder:hover")))
    (is (not (valid "div::before span")))
    (is (valid "::-webkit-scrollbar:hover"))
    (is (valid "::file-selector-button:hover"))
    (is (valid "#h::part(a):hover"))
    (is (valid "#h::part(a)::before"))
    (is (not (valid "#h::part(a)::part(b)")))
    (is (not (valid "#h::part(a)::slotted(b)")))
    (is (not (valid "#h::part(a)::before::after")))
    (is (valid "::slotted(b)::before"))
    (is (not (valid "::slotted(b):hover")))
    (is (not (valid "::slotted(b)::part(a)")))
    (is (not (valid "::slotted(b) span")))))

(deftest selectors-vendor-pseudo-elements
  ;; (as Chrome: a style sheet takes any ::-webkit-x without arguments,
  ;; selector() of @supports only the ones Chrome knows; ::-moz-x and
  ;; ::-ms-x are invalid)
  (flet ((valid (s) (not (eq (selector-list-from-string s) :invalid)))
         (supports (s)
           (clairn/css:supports-condition-p
            (clairn/css:component-values-from-string (concatenate (quote string) "selector(" s ")")))))
    (dolist (s '("::-webkit-x" "p::-webkit-search-cancel-button" "::-webkit-x:hover"))
      (is-equal (list s t) (list s (valid s))))
    (dolist (s '("::-moz-x" "a, b::-moz-selection" "::-ms-clear" "::-webkit-x(a)"
                 "::-o-x" "::-webkit-x::before"))
      (is-equal (list s nil) (list s (valid s))))
    (dolist (s '("::-webkit-scrollbar" "::-webkit-input-placeholder"
                 "::-webkit-scrollbar:hover" "::before"))
      (is-equal (list s t) (list s (supports s))))
    (dolist (s '("::-webkit-x" "::-webkit-clear-button" "::-moz-x"))
      (is-equal (list s nil) (list s (supports s))))))

(deftest selectors-chained-pseudo-elements
  ;; (Chrome's rules: ::before::marker, ::column::scroll-marker, the
  ;; pseudo-classes of the scroll bar, ::view-transition-*(), ...)
  (flet ((valid (s) (not (eq (selector-list-from-string s) :invalid))))
    (dolist (s '("::before::marker" "div::after::marker" "::column::scroll-marker"
                 "::details-content::after" "::picker(select)::before"
                 "::part(x)::before::marker" "::slotted(p)::before::marker"
                 "::view-transition-group(a)" "::view-transition-old(a):only-child"
                 "::view-transition-new(*)" "::view-transition-group(a.b.c)"
                 "::view-transition-group(.b)" "::view-transition-group-children(a)"
                 "::search-text" "::search-text:current" "::search-text:not(:current)"
                 "::-webkit-scrollbar-thumb:horizontal" "::-webkit-scrollbar:not(:hover)"
                 "::-webkit-scrollbar-button:decrement:window-inactive"
                 "::selection:window-inactive" ":window-inactive" "div:horizontal"
                 "::scroll-button(*)" "::scroll-button(inline-end):disabled"
                 "::scroll-marker:target-current" ":target-current"
                 "::details-content:popover-open" "::picker(select):checked"))
      (is-equal (list s t) (list s (valid s))))
    (dolist (s '("::marker::before" "::before::before" "::before::marker::marker"
                 "::column::before" "::view-transition-group(a)::marker"
                 "::view-transition:only-child" "::view-transition-old(a):hover"
                 "::view-transition-group(*.*)" "::view-transition-group(a.1)"
                 "::view-transition-group(initial)" "::view-transition-group()"
                 "::search-text:past" "::search-text:hover"
                 "::-webkit-scrollbar:focus" "::-webkit-scrollbar:not(:focus)"
                 "::selection:hover" "::scroll-button(prev)" "::picker(foo)"
                 "::picker(select)::part(a)" "::details-content:only-child"
                 "::part(x):horizontal" "::scroll-marker:checked" ":current(p)"
                 "::before(x)" "::highlight"))
      (is-equal (list s nil) (list s (valid s))))))

;;; ---- the cascade

(defun styled (html &key (css "") (width 1280))
  "Parse HTML, apply the style sheet CSS, and return the document."
  (let* ((d (doc html))
         (engine (make-style-engine d :author-sheets (list (parse-stylesheet css))
                                      :width width)))
    (style-document engine)
    d))

(defun cv (document id property)
  (property-value-string
   (clairn/dom:element-style (clairn/dom:get-element-by-id document id))
   property))

(deftest cascade-index-keys
  ;; rules indexed by :root, the selectors of :is() / :where() / &, and attributes
  (let ((d (styled "<!doctype html><html id=r><body><p id=a class='x y'>a</p><p id=b data-k=1>b</p><p id=c>c</p></body></html>"
                   :css ":root { color: red } :is(.x, .y) { margin-left: 3px }
                         :where(.x, .y):is(.y, .x) { margin-left: 4px }
                         .x { & { padding-left: 2px } } [data-k] { padding-top: 5px }
                         :is(#a, p, [data-k]):where(.y) { padding-bottom: 6px }")))
    (is-equal "rgb(255, 0, 0)" (cv d "r" "color"))
    (is-equal "4px" (cv d "a" "margin-left"))
    (is-equal "0px" (cv d "c" "margin-left"))
    (is-equal "2px" (cv d "a" "padding-left"))
    (is-equal "5px" (cv d "b" "padding-top"))
    (is-equal "0px" (cv d "c" "padding-top"))
    (is-equal "6px" (cv d "a" "padding-bottom"))
    (is-equal "0px" (cv d "b" "padding-bottom"))))

(deftest cascade-basics
  (let ((d (styled "<!doctype html><body><div id=a class=x style='margin-left: 2em'><p id=b>t <b id=c>b</b></p><span id=h hidden></span></div>"
                   :css "div { color: red; font-size: 20px } .x { color: blue } #a { padding: 10% }
                         p { color: inherit; border: 1px solid; width: calc(100% - 20px) }
                         b { font-size: 150%; color: rgb(0 128 0 / 50%) } div { color: green !important }")))
    (is-equal "block" (cv d "a" "display"))
    (is-equal "rgb(0, 128, 0)" (cv d "a" "color"))
    (is-equal "20px" (cv d "a" "font-size"))
    (is-equal "40px" (cv d "a" "margin-left"))
    (is-equal "10%" (cv d "a" "padding-top"))
    (is-equal "rgb(0, 128, 0)" (cv d "b" "color"))
    (is-equal "1px" (cv d "b" "border-top-width"))
    (is-equal "solid" (cv d "b" "border-left-style"))
    (is-equal "rgb(0, 128, 0)" (cv d "b" "border-top-color"))
    (is-equal "20px" (cv d "b" "margin-top"))
    (is-equal "30px" (cv d "c" "font-size"))
    (is-equal "700" (cv d "c" "font-weight"))
    (is-equal "rgba(0, 128, 0, 0.5)" (cv d "c" "color"))
    (is-equal "none" (cv d "h" "display"))))

(deftest cascade-ancestor-filter
  ;; the ancestor filter rejects only selectors that cannot match: the
  ;; compounds left of > and descendant are ancestors, those only left of
  ;; + and ~ are siblings; foreign elements match ignoring case
  (let ((d (styled "<!doctype html><body><main id=m class='k l'><section><p id=a>a</p><i></i><p id=b>b</p></section></main>
                    <div><p id=c>c</p></div><svg><foreignObject><p id=f>f</p></foreignObject></svg>"
                   :css "#m .nothing p, nav p { color: red }
                         main.k.l > section > p { font-size: 30px }
                         #m p ~ p { color: blue }
                         .k p + i + p { width: 7px }
                         div p { color: green }
                         p + p + p { color: red }
                         foreignobject p { width: 9px }")))
    (is-equal "rgb(0, 0, 0)" (cv d "a" "color"))
    (is-equal "30px" (cv d "a" "font-size"))
    (is-equal "30px" (cv d "b" "font-size"))
    (is-equal "rgb(0, 0, 255)" (cv d "b" "color"))
    (is-equal "7px" (cv d "b" "width"))
    (is-equal "rgb(0, 128, 0)" (cv d "c" "color"))
    (is-equal "16px" (cv d "c" "font-size"))
    (is-equal "9px" (cv d "f" "width"))))

(deftest cascade-ancestor-filter-siblings-of-ancestors
  ;; what is left of + or ~ is a sibling, of an ancestor here: not an
  ;; ancestor that the filter must have (as #menu:checked ~ .page .nav)
  (let ((d (styled "<!doctype html><body><header id=h><input id=i class=k><b></b><nav class=n><p id=a>a</p></nav></header>"
                   :css "#i.k ~ .n p { color: red }
                         .k + b + .n > p { font-size: 30px }
                         header .k ~ nav p { width: 7px }
                         #missing ~ .n p, .missing .k ~ .n p { height: 9px }")))
    (is-equal "rgb(255, 0, 0)" (cv d "a" "color"))
    (is-equal "30px" (cv d "a" "font-size"))
    (is-equal "7px" (cv d "a" "width"))
    (is-equal "auto" (cv d "a" "height"))))

(deftest cascade-letter-spacing-normal
  ;; Chrome prints a zero letter-spacing as normal; word-spacing stays 0px
  (let ((d (styled "<!doctype html><p id=a>a</p><p id=b>b</p><p id=c>c</p><p id=d>d</p>"
                   :css "#b { letter-spacing: 0 } #c { letter-spacing: 1em; word-spacing: normal }
                         #d { letter-spacing: 10% }")))
    (is-equal "normal" (cv d "a" "letter-spacing"))
    (is-equal "normal" (cv d "b" "letter-spacing"))
    (is-equal "16px" (cv d "c" "letter-spacing"))
    (is-equal "0px" (cv d "c" "word-spacing"))
    (is-equal "10%" (cv d "d" "letter-spacing"))))

(deftest cascade-variables
  (let ((d (styled "<!doctype html><div id=a><p id=b>x</p></div>"
                   :css ":root { --gap: 8px; --c: #336699; --pad: var(--gap) calc(var(--gap) * 2) }
                         #a { margin: var(--pad); color: var(--c); width: var(--none, 50%) }
                         #b { --gap: 1px; padding-left: var(--gap); height: var(--missing) }")))
    (is-equal "8px" (cv d "a" "margin-top"))
    (is-equal "16px" (cv d "a" "margin-right"))
    (is-equal "rgb(51, 102, 153)" (cv d "a" "color"))
    (is-equal "50%" (cv d "a" "width"))
    (is-equal "1px" (cv d "b" "padding-left"))
    (is-equal "auto" (cv d "b" "height"))))

(deftest svg-presentation-attributes-take-variables
  ;; fill="var(--a)": as a declaration, var() substituted (as Chrome does);
  ;; an unknown variable makes it invalid at computed-value time
  (let ((d (styled "<!doctype html><svg><rect id=r fill='var(--a)' opacity='0.25'/>
                    <circle id=c stroke='var(--b, #00ff00)' fill='var(--none)'/><rect id=p fill='red'/></svg>"
                   :css ":root { --a: #b4532a }")))
    (is-equal "rgb(180, 83, 42)" (cv d "r" "fill"))
    (is-equal "0.25" (cv d "r" "opacity"))
    (is-equal "rgb(0, 255, 0)" (cv d "c" "stroke"))
    (is-equal "rgb(0, 0, 0)" (cv d "c" "fill"))
    (is-equal "rgb(255, 0, 0)" (cv d "p" "fill"))))

;; env(): Chrome on a desktop defines the safe area insets as 0px (so the
;; fallback is not used); an unknown name takes the fallback, or is invalid.
(deftest cascade-env-variables
  (let ((d (styled "<!doctype html><div id=a></div><div id=b></div>"
                   :css "#a { padding: env(safe-area-inset-top, 20px) env(safe-area-inset-right, 20px);
                              margin-left: env(keyboard-inset-height); width: env(titlebar-area-width, 30px) }
                         #b { width: 7px; width: env(no-such-variable); margin-left: calc(env(safe-area-inset-left, 9px) + 3px) }")))
    (is-equal "0px" (cv d "a" "padding-top"))
    (is-equal "0px" (cv d "a" "padding-right"))
    (is-equal "0px" (cv d "a" "margin-left"))
    (is-equal "30px" (cv d "a" "width"))
    (is-equal "auto" (cv d "b" "width"))
    (is-equal "3px" (cv d "b" "margin-left"))))

(deftest cascade-media-and-layers
  (let ((d (styled "<!doctype html><div id=a></div>"
                   :css "@media (min-width: 600px) { #a { width: 10px } }
                         @media (max-width: 599px) { #a { width: 20px } }
                         @media screen and (width >= 2000px) { #a { width: 30px } }
                         @layer base { #a#a { height: 1px } } #a { height: 2px }
                         @supports (display: grid) { #a { display: grid } }
                         @supports (display: nope) { #a { display: flex } }"
                   :width 800)))
    (is-equal "10px" (cv d "a" "width"))
    (is-equal "2px" (cv d "a" "height"))
    (is-equal "grid" (cv d "a" "display"))))

;; Chrome's defaults: no preference for reduced motion; inverted-colors is unknown.
(deftest media-user-preferences
  (let ((d (styled "<!doctype html><div id=a></div><div id=b></div><div id=c></div>"
                   :css "#a, #b, #c { width: 1px }
                         @media (prefers-reduced-motion: reduce) { #a { width: 2px } }
                         @media (prefers-reduced-motion: no-preference) { #b { width: 3px } }
                         @media (inverted-colors: none) { #c { width: 4px } }
                         @media (inverted-colors) { #c { width: 5px } }"
                   :width 800)))
    (is-equal "1px" (cv d "a" "width"))
    (is-equal "3px" (cv d "b" "width"))
    (is-equal "1px" (cv d "c" "width"))))

;; Unknown features and values are unknown (not false): not keeps them unknown,
;; and an unknown query does not match.  The expected values are Chrome's.
(deftest media-unknown-three-valued
  (let ((*media-width* 800d0) (*media-height* 600d0))
    (flet ((m (text) (media-matches-p (component-values-from-string text))))
      (loop for (text expected)
              in '(("not (inverted-colors: none)" nil) ("(inverted-colors: none)" nil)
                   ("not (foo)" nil) ("not all and (foo)" nil) ("not screen and (foo: 1)" nil)
                   ("(foo) or (width > 0)" t) ("not ((foo) and (width < 0))" t)
                   ("not ((foo) or (width > 0))" nil) ("not (foo > 3px)" nil)
                   ("not (min-foo: 3px)" nil) ("not (width: bogus)" nil) ("not func(x)" nil)
                   ("(width > 0) or func(x)" t) ("(width > 0) and func(x)" nil)
                   ("not ((width > 0) and func(x))" nil) ("not ((width < 0) and (foo))" t)
                   ("not (width < 0)" t) ("not (hover: none)" t)
                   ;; a known keyword feature with a value it does not allow
                   ("not (hover: bogus)" nil) ("(hover: bogus)" nil)
                   ("not (pointer: 1)" nil) ("not (orientation: hover)" nil)
                   ("not (min-hover: hover)" nil) ("not (prefers-color-scheme: DARK)" t)
                   ("(orientation: LANDSCAPE)" t) ("not (display-mode: borderless)" nil))
            do (is-equal (list text expected) (list text (m text)))))))

;;; ---- container queries

(defun prelude-query (text)
  (parse-container-prelude (at-rule-prelude (first (stylesheet-rules
                                                    (parse-stylesheet
                                                     (concat "@container " text " {}")))))))

(deftest container-query-parsing
  (let ((q (prelude-query "card (width > 400px)")))
    (is-equal "card" (container-query-name q))
    (is-equal '(:width) (container-query-axes q)))
  (let ((q (prelude-query "(400px <= inline-size <= 800px) and (orientation: portrait)")))
    (is (null (container-query-name q)))
    (is (null (container-query-scroll-state-p q)))
    (is (and (member :inline (container-query-axes q)) (member :width (container-query-axes q))
             (member :height (container-query-axes q)))))
  ;; style() and scroll-state() have no size features
  (let ((q (prelude-query "style(--width: 1) and scroll-state(stuck: top)")))
    (is (null (container-query-axes q)))
    (is (container-query-scroll-state-p q)))
  (is (null (prelude-query "none (width > 1px)")))
  (is (null (prelude-query "")))
  (is (null (prelude-query "a b (width > 1px)")))
  (flet ((holds (text w h &optional (type :size))
           (container-condition-matches-p (prelude-query text) (cons w h) type 16d0)))
    (is (holds "(width > 400px)" 500d0 100d0))
    (is (not (holds "(width > 400px)" 400d0 100d0)))
    (is (holds "(400px <= width <= 800px)" 400d0 100d0))
    (is (not (holds "(400px <= width <= 800px)" 801d0 100d0)))
    (is (holds "(min-width: 30em)" 480d0 100d0))
    (is (holds "(width < 34rem)" 500d0 0d0 :inline-size))
    (is (holds "not (width < 300px)" 300d0 0d0))
    (is (holds "(width > 1000px) or (height > 50px)" 300d0 60d0))
    (is (not (holds "(width > 100px) and (height > 50px)" 300d0 40d0)))
    (is (holds "(orientation: landscape) and (aspect-ratio > 1.5)" 300d0 100d0))
    (is (not (holds "(aspect-ratio > 3/1)" 300d0 100d0)))
    ;; the height of an inline-size container is not known
    (is (not (holds "(height > 1px)" 300d0 100d0 :inline-size)))
    (is (not (container-condition-matches-p (prelude-query "(width > 1px)") nil :size 16d0)))))

(deftest container-properties-and-rules
  (let* ((d (doc "<!doctype html><div id=a><p id=b><span id=c>x</span></p></div><div id=n><i id=m></i></div>"))
         (engine (make-style-engine
                  d :author-sheets
                  (list (parse-stylesheet
                         "#a { container: card main / inline-size } #b { container-type: size }
                          #n { container-name: other }
                          @container card (width > 500px) { #b { color: red } #c { color: blue } }
                          @container (width > 100px) { #c { width: 50cqw; height: 10cqh } }
                          @container (width > 1px) { #m { color: red } }
                          @container card { @container (height > 10px) { #c { margin-left: 5cqmin } } }")))))
    (style-document engine)
    (is-equal "card main" (cv d "a" "container-name"))
    (is-equal "inline-size" (cv d "a" "container-type"))
    (is-equal "size" (cv d "b" "container-type"))
    (is-equal "none" (cv d "b" "container-name"))
    (is-equal "normal" (cv d "n" "container-type"))
    ;; not laid out yet: no size, nothing matches
    (is-equal "rgb(0, 0, 0)" (cv d "b" "color"))
    (is-equal "auto" (cv d "c" "width"))
    (flet ((size-of (element)
             (cond ((eq element (clairn/dom:get-element-by-id d "a")) (cons 600d0 300d0))
                   ((eq element (clairn/dom:get-element-by-id d "b")) (cons 200d0 40d0))
                   (t nil))))
      (let ((changed (update-container-sizes engine #'size-of)))
        (is (member (clairn/dom:get-element-by-id d "a") changed))
        (is (restyle-containers engine changed)))
      (is-equal "rgb(255, 0, 0)" (cv d "b" "color"))
      ;; #c: the unnamed query finds #b (200px), the named one #a
      (is-equal "rgb(0, 0, 255)" (cv d "c" "color"))
      (is-equal "100px" (cv d "c" "width"))
      (is-equal "4px" (cv d "c" "height"))
      (is-equal "2px" (cv d "c" "margin-left"))
      ;; #n is not a container (container-type: normal)
      (is-equal "rgb(0, 0, 0)" (cv d "m" "color"))
      ;; the same sizes again: nothing to do
      (is (null (update-container-sizes engine #'size-of))))))

(deftest container-style-queries
  ;; the values of Chrome (any element is a container for style(); only
  ;; custom properties can be queried)
  (let* ((d (doc "<!doctype html><div id=a><i id=t1></i><i id=t2></i><i id=t3></i><i id=t4></i><i id=t5></i><i id=t6></i><i id=t7></i><i id=t8></i><i id=t9></i><i id=t10></i><i id=t11></i><i id=t12></i><i id=t13></i><i id=t14></i><i id=t15></i><i id=t16></i><i id=t17></i><i id=self></i><div id=t18><i id=t18i></i></div></div><div id=n><p><i id=n1></i><i id=n2></i><i id=n3></i></p></div>"))
         (engine (make-style-engine
                  d :author-sheets
                  (list (parse-stylesheet
                         ":root { --one: 1 }
                          #a { --x: 1; --y: foo bar; --z: calc(1px + 2px) }
                          #n { container-name: card; --w: 5 }
                          #self { --s: 1 }
                          @container style(--x: 1) { #t1 { color: red } }
                          @container style(--x:   1  ) { #t2 { color: red } }
                          @container style(--x: 2) { #t3 { color: red } }
                          @container style(--x) { #t4 { color: red } }
                          @container style(--nope) { #t5 { color: red } }
                          @container not style(--nope) { #t6 { color: red } }
                          @container style((--x: 1) and (--y: foo bar)) { #t7 { color: red } }
                          @container style((--x: 2) or (--y: foo bar)) { #t8 { color: red } }
                          @container style(not (--x: 2)) { #t9 { color: red } }
                          @container style(color: red) { #t10 { color: red } }
                          @container not style(color: red) { #t11 { color: red } }
                          @container style(--x: var(--one)) { #t12 { color: red } }
                          @container style(--z: calc(1px + 2px)) { #t13 { color: red } }
                          @container style(--x: 1) and (width > 0px) { #t14 { color: red } }
                          @container style(--x: initial) { #t15 { color: red } }
                          @container style(--nope: initial) { #t16 { color: red } }
                          @container style(--x: 1 !important) { #t17 { color: red } }
                          @container style(--s: 1) { #self { color: red } }
                          @container style(--x: 1) { #a > #t18 { --x: 2 } #t18i { color: red } }
                          @container card style(--w: 5) { #n1 { color: red } }
                          @container card { #n2 { color: red } }
                          @container other { #n3 { color: red } }")))))
    (style-document engine)
    (dolist (case '(("t1" t) ("t2" t) ("t3" nil) ("t4" t) ("t5" nil) ("t6" t) ("t7" t) ("t8" t)
                    ("t9" t) ("t10" nil) ("t11" nil) ("t12" t) ("t13" t) ("t14" nil) ("t15" nil)
                    ("t16" t) ("t17" t) ("self" nil) ("t18i" nil) ("n1" t) ("n2" t) ("n3" nil)))
      (is-equal (list (first case) (if (second case) "rgb(255, 0, 0)" "rgb(0, 0, 0)"))
                (list (first case) (cv d (first case) "color"))))))

(deftest container-style-queries-as-text
  ;; Chrome compares the values as written (trimmed), after var() is
  ;; replaced by the text of the variable
  (let* ((cases '(("foo bar" "foo  bar" nil) ("foo  bar" "foo  bar" t) ("1" "01" nil)
                  ("1" "+1" nil) ("1" "1.0" nil) ("foo bar" "foo/**/ bar" nil)
                  ("foo/**/bar" "foo/**/bar" t) ("'a'" "\"a\"" nil) ("x" "x  " t)
                  ("var(--y)" "foo  bar" t) ("var(--y)" "foo bar" nil)
                  ("var(--z)" "var(--y)" nil) ("foo bar" "var(--z)" t)
                  ("a  var(--z)" "a  foo bar" t) ("var(--q, b  c )" "b  c" t)
                  ("1" "1 !important" t)))
         (sheet (with-output-to-string (s)
                  (format s "#a { --y: foo  bar; --z: foo bar }~%")
                  (loop for (declared query) in cases
                        for i from 0
                        do (format s "#c~D { --x: ~A } @container style(--x: ~A) { #t~D { color: red } }~%"
                                   i declared query i))
                  (format s "#c99 { --x: a b } @container style(not (--x: a  b)) { #t99 { color: red } }")))
         (d (doc (with-output-to-string (s)
                   (format s "<!doctype html><div id=a>")
                   (loop for i from 0 below (length cases)
                         do (format s "<div id=c~D><i id=t~D></i></div>" i i))
                   (format s "<div id=c99><i id=t99></i></div></div>"))))
         (engine (make-style-engine d :author-sheets (list (parse-stylesheet sheet)))))
    (style-document engine)
    (loop for (declared query expected) in (append cases '((nil nil t)))
          for i in (append (loop for i from 0 below (length cases) collect i) '(99))
          do (is-equal (list declared query (if expected "rgb(255, 0, 0)" "rgb(0, 0, 0)"))
                       (list declared query (cv d (format nil "t~D" i) "color"))))))

(deftest container-scroll-state-queries
  (let* ((d (doc "<!doctype html><div id=s><i id=a></i><i id=b></i><i id=c></i><i id=e></i><i id=f></i><i id=g></i><i id=h></i></div><div id=z><i id=y></i></div>"))
         (engine (make-style-engine
                  d :author-sheets
                  (list (parse-stylesheet
                         "#s { container-type: scroll-state }
                          #z { container-type: inline-size scroll-state }
                          @container scroll-state(scrollable: top) { #a { color: red } }
                          @container scroll-state(scrollable: y) { #b { color: red } }
                          @container scroll-state(scrollable: none) { #c { color: red } }
                          @container scroll-state(stuck: block-start) { #e { color: red } }
                          @container scroll-state(snapped: none) { #f { color: red } }
                          @container scroll-state((scrollable: inline-end) or (stuck: x)) { #g { color: red } }
                          @container not scroll-state(scrollable) { #h { color: red } }
                          @container scroll-state(scrollable: bottom) { #y { color: red } }")))))
    (style-document engine)
    (is-equal "scroll-state" (cv d "s" "container-type"))
    (is-equal "inline-size scroll-state" (cv d "z" "container-type"))
    ;; no state recorded: it cannot be scrolled and is not stuck
    (is-equal "rgb(0, 0, 0)" (cv d "a" "color"))
    (is-equal "rgb(255, 0, 0)" (cv d "c" "color"))
    (is-equal "rgb(255, 0, 0)" (cv d "f" "color"))
    (is-equal "rgb(255, 0, 0)" (cv d "h" "color"))
    (flet ((state-of (element)
             (cond ((eq element (clairn/dom:get-element-by-id d "s"))
                    (list :scrollable '(:top :right) :stuck '(:top)))
                   ((eq element (clairn/dom:get-element-by-id d "z"))
                    (list :scrollable '(:bottom)))
                   (t nil))))
      (let ((changed (update-container-scroll-states engine #'state-of)))
        (is (member (clairn/dom:get-element-by-id d "s") changed))
        (is (restyle-containers engine changed)))
      (dolist (case '(("a" t) ("b" t) ("c" nil) ("e" t) ("f" t) ("g" t) ("h" nil) ("y" t)))
        (is-equal (list (first case) (if (second case) "rgb(255, 0, 0)" "rgb(0, 0, 0)"))
                  (list (first case) (cv d (first case) "color"))))
      (is (null (update-container-scroll-states engine #'state-of))))))

(deftest container-writing-mode
  ;; the inline axis of a vertical container is its height
  (let* ((d (doc "<!doctype html><div id=v><i id=a></i></div><div id=h><i id=b></i></div>"))
         (engine (make-style-engine
                  d :author-sheets
                  (list (parse-stylesheet
                         "#v { container-type: inline-size; writing-mode: vertical-rl }
                          #h { container-type: inline-size }
                          @container (inline-size > 200px) { i { color: red } }
                          @container (width > 50px) { i { background-color: blue } }
                          i { margin-left: 10cqi }")))))
    (style-document engine)
    (flet ((size-of (element)
             (declare (ignore element))
             (cons 100d0 300d0)))
      (restyle-containers engine (update-container-sizes engine #'size-of)))
    (is-equal "rgb(255, 0, 0)" (cv d "a" "color"))
    (is-equal "rgba(0, 0, 0, 0)" (cv d "a" "background-color"))
    (is-equal "30px" (cv d "a" "margin-left"))
    (is-equal "rgb(0, 0, 0)" (cv d "b" "color"))
    (is-equal "rgb(0, 0, 255)" (cv d "b" "background-color"))
    (is-equal "10px" (cv d "b" "margin-left"))))

(deftest text-wrap-shorthand
  ;; text-wrap sets text-wrap-mode and text-wrap-style, in any order; the
  ;; style is inherited; an invalid value is dropped
  (let ((d (styled "<!doctype html><div id=a><p id=b>x</p></div><p id=c>c</p><p id=d>d</p><p id=e>e</p>"
                   :css "#a { text-wrap: balance } #c { text-wrap: nowrap } #d { text-wrap: pretty wrap } #e { text-wrap: nowrap; text-wrap: balance pretty }")))
    (is-equal "wrap" (cv d "a" "text-wrap-mode"))
    (is-equal "balance" (cv d "a" "text-wrap-style"))
    (is-equal "balance" (cv d "b" "text-wrap-style"))
    (is-equal "nowrap" (cv d "c" "text-wrap-mode"))
    (is-equal "auto" (cv d "c" "text-wrap-style"))
    (is-equal "pretty" (cv d "d" "text-wrap-style"))
    (is-equal "nowrap" (cv d "e" "text-wrap-mode"))
    (is-equal "auto" (cv d "e" "text-wrap-style"))))

(deftest ua-defaults
  (let ((d (styled "<!doctype html><body id=body><h1 id=h>t</h1><pre id=pre>x</pre><a id=a href=x>l</a><table id=t><tr><td id=td>c</td></table><ul id=ul><li id=li>i</ul><font id=f color=red size=5>f</font>")))
    (is-equal "8px" (cv d "body" "margin-top"))
    (is-equal "32px" (cv d "h" "font-size"))
    (is-equal "21.44px" (cv d "h" "margin-top"))
    (is-equal "13px" (cv d "pre" "font-size"))
    (is-equal "pre" (cv d "pre" "white-space"))
    (is-equal "rgb(0, 0, 238)" (cv d "a" "color"))
    (is-equal "underline" (cv d "a" "text-decoration-line"))
    (is-equal "table" (cv d "t" "display"))
    (is-equal "table-cell" (cv d "td" "display"))
    (is-equal "1px" (cv d "td" "padding-left"))
    (is-equal "40px" (cv d "ul" "padding-left"))
    (is-equal "list-item" (cv d "li" "display"))
    (is-equal "rgb(255, 0, 0)" (cv d "f" "color"))
    (is-equal "24px" (cv d "f" "font-size"))))

(deftest table-resets-webkit-text-align
  ;; <center> gives -webkit-center; tables reset it to start (Chrome's StyleAdjuster)
  (let ((d (styled "<!doctype html><center id=c><table id=t><tr><td id=td>x<table id=t2><tr><td id=td2>y</table></table><p id=p>p</p></center>
<div style='text-align: center'><table id=t3><tr><td>z</table></div>")))
    (is-equal "-webkit-center" (cv d "c" "text-align"))
    (is-equal "start" (cv d "t" "text-align"))
    (is-equal "start" (cv d "td" "text-align"))
    (is-equal "start" (cv d "td2" "text-align"))
    (is-equal "-webkit-center" (cv d "p" "text-align"))
    ;; plain center is kept
    (is-equal "center" (cv d "t3" "text-align"))))

(deftest clip-property
  (let ((d (styled "<!doctype html><div id=a></div><div id=b></div><div id=c></div><div id=d></div><div id=e></div>"
                   :css "#a { clip: rect(1px, 1px, 1px, 1px) } #b { clip: rect(0 0 0 0) }
                         #c { clip: rect(1em auto 2px auto) } #d { clip: rect(1px, 2px, 3px) }
                         #e { clip: rect(1px, 2px, 3%, 4px) }")))
    (is-equal "rect(1px, 1px, 1px, 1px)" (cv d "a" "clip"))
    (is-equal "rect(0px, 0px, 0px, 0px)" (cv d "b" "clip"))
    (is-equal "rect(16px, auto, 2px, auto)" (cv d "c" "clip"))
    (is-equal "auto" (cv d "d" "clip"))
    (is-equal "auto" (cv d "e" "clip"))))

(deftest color-scheme-and-light-dark
  ;; light-dark() takes the dark color where color-scheme has dark (and not
  ;; light); system colors follow the scheme, and a dark root is white text
  (let ((d (styled "<!doctype html><html id=r><body><p id=l>a</p><div id=d><p id=dp>b</p><select id=s></select></div><p id=b>c</p></body></html>"
                   :css "p { color: light-dark(rgb(1, 2, 3), rgb(4, 5, 6)); background-color: canvas;
                             border-color: graytext }
                         #d { color-scheme: only dark } #b { color-scheme: light dark }")))
    (is-equal "rgb(1, 2, 3)" (cv d "l" "color"))
    (is-equal "rgb(255, 255, 255)" (cv d "l" "background-color"))
    (is-equal "rgb(128, 128, 128)" (cv d "l" "border-top-color"))
    (is-equal "only dark" (cv d "d" "color-scheme"))
    (is-equal "normal" (cv d "l" "color-scheme"))
    (is-equal "rgb(4, 5, 6)" (cv d "dp" "color"))
    (is-equal "rgb(18, 18, 18)" (cv d "dp" "background-color"))
    (is-equal "rgb(107, 107, 107)" (cv d "s" "background-color"))
    (is-equal "rgb(133, 133, 133)" (cv d "s" "border-top-color"))
    (is-equal "rgb(1, 2, 3)" (cv d "b" "color")))
  (let ((d (styled "<!doctype html><html id=r><body id=b>x</body></html>"
                   :css ":root { color-scheme: dark }")))
    (is-equal "rgb(255, 255, 255)" (cv d "b" "color"))))

(deftest disabled-controls-are-faded
  ;; the user agent's colors for disabled controls, as Chrome's (a textarea
  ;; is not here: its monospace font needs the canvas on clysm)
  (let ((d (styled "<!doctype html><input id=a disabled><input id=b><button id=d disabled>b</button><select id=e disabled></select><input id=f type=checkbox disabled><div style='color-scheme: dark'><input id=g disabled><input type=submit id=h disabled></div>")))
    (is-equal "rgba(239, 239, 239, 0.3)" (cv d "a" "background-color"))
    (is-equal "rgb(84, 84, 84)" (cv d "a" "color"))
    (is-equal "rgba(118, 118, 118, 0.3)" (cv d "a" "border-top-color"))
    (is-equal "rgb(255, 255, 255)" (cv d "b" "background-color"))
    (is-equal "rgba(16, 16, 16, 0.3)" (cv d "d" "color"))
    (is-equal "rgba(239, 239, 239, 0.3)" (cv d "d" "background-color"))
    (is-equal "rgb(128, 128, 128)" (cv d "e" "color"))
    (is-equal "0.7" (cv d "e" "opacity"))
    (is-equal "rgba(0, 0, 0, 0)" (cv d "f" "background-color"))
    (is-equal "rgba(59, 59, 59, 0.3)" (cv d "g" "background-color"))
    (is-equal "rgb(170, 170, 170)" (cv d "g" "color"))
    (is-equal "rgba(19, 1, 1, 0.3)" (cv d "h" "background-color"))))

(deftest gradient-hints-and-color-spaces
  (flet ((text (css)
           (let ((g (clairn/css:parse-image
                     (first (clairn/css/syntax::parse-component-values (clairn/css/syntax::tokenize css))))))
             (and (clairn/css:gradient-p g) (clairn/css/values::gradient-string g)))))
    (is-equal "linear-gradient(to right in oklch, rgb(255, 0, 0), rgb(0, 0, 255))"
              (text "linear-gradient(to right in oklch, red, blue)"))
    (is-equal "linear-gradient(in hsl longer hue, rgb(255, 0, 0), 30%, rgb(0, 0, 255))"
              (text "linear-gradient(in hsl longer hue, red, 30%, blue)"))
    (is-equal "radial-gradient(circle in oklab, rgb(255, 255, 255), 30%, rgb(0, 0, 0))"
              (text "radial-gradient(circle in oklab, white, 30%, black)"))
    ;; invalid: two hints in a row, a hint first, an unknown space, three
    ;; positions, an angle position, a length as the direction
    (is (null (text "linear-gradient(red, 10%, 20%, blue)")))
    (is (null (text "linear-gradient(red, blue, 10%)")))
    (is (null (text "linear-gradient(in foo, red, blue)")))
    (is (null (text "linear-gradient(red 10% 20% 30%, blue)")))
    (is (null (text "linear-gradient(red 30deg, blue)")))
    (is (null (text "linear-gradient(10%, red, blue)")))))

(deftest gradient-angles-and-prefixes
  ;; as Chrome's getComputedStyle (#195): the angles of a conic gradient's
  ;; stops in degrees, -webkit- gradients with their prefix, a
  ;; -webkit-linear-gradient() takes a color space (which is not printed),
  ;; a -webkit-radial-gradient() does not
  (flet ((text (css)
           (let ((g (clairn/css:parse-image
                     (first (clairn/css/syntax::parse-component-values (clairn/css/syntax::tokenize css))))))
             (and (clairn/css:gradient-p g) (clairn/css/values::gradient-string g)))))
    (is-equal "conic-gradient(rgb(255, 0, 0) 10deg, rgb(0, 0, 255) 180deg)"
              (text "conic-gradient(red 10deg, blue 0.5turn)"))
    (is-equal "conic-gradient(from 360deg, rgb(255, 0, 0) 0deg, 25%, rgb(0, 0, 255) 1.8deg)"
              (text "conic-gradient(from 1turn, red 0, 25%, blue 2grad)"))
    (is-equal "linear-gradient(360deg, rgb(255, 0, 0), rgb(0, 0, 255))"
              (text "linear-gradient(1turn, red, blue)"))
    (is-equal "-webkit-linear-gradient(top, rgb(255, 0, 0), rgb(0, 0, 255))"
              (text "-webkit-linear-gradient(in oklch, red, blue)"))
    (is-equal '(:oklch . :shorter)
              (clairn/css/values::gradient-interpolation
               (clairn/css:parse-image
                (first (clairn/css/syntax::parse-component-values
                        (clairn/css/syntax::tokenize "-webkit-linear-gradient(left in oklch, red, blue)"))))))
    (is-equal "-webkit-linear-gradient(left, rgb(255, 0, 0), rgb(0, 0, 255))"
              (text "-webkit-linear-gradient(left in oklch, red, blue)"))
    (is-equal "-webkit-repeating-linear-gradient(0deg, rgb(255, 0, 0), rgb(0, 0, 255) 20px)"
              (text "-webkit-repeating-linear-gradient(0, red, blue 20px)"))
    (is-equal "-webkit-radial-gradient(center, rgb(255, 0, 0), rgb(0, 0, 255))"
              (text "-webkit-radial-gradient(red, blue)"))
    (is (null (text "-webkit-radial-gradient(in oklch, red, blue)")))
    (is (null (text "-webkit-linear-gradient(in foo, red, blue)")))
    (is (null (text "-webkit-linear-gradient(to right, red, blue)")))
    (is (null (text "-webkit-conic-gradient(red, blue)")))))

(deftest legacy-webkit-gradients
  ;; as Chrome (#215): the angle of -webkit-linear-gradient() goes
  ;; counterclockwise from the right; -webkit-radial-gradient() takes a
  ;; position and a shape and size separated by commas
  (flet ((gradient (css)
           (clairn/css:parse-image
            (first (clairn/css/syntax::parse-component-values (clairn/css/syntax::tokenize css))))))
    (flet ((text (css)
             (let ((g (gradient css)))
               (and (clairn/css:gradient-p g) (clairn/css/values::gradient-string g)))))
      (is-equal 90d0 (clairn/css:gradient-args (gradient "-webkit-linear-gradient(0deg, red, blue)")))
      (is-equal 45d0 (clairn/css:gradient-args (gradient "-webkit-linear-gradient(45deg, red, blue)")))
      (is-equal 180d0 (clairn/css:gradient-args (gradient "-webkit-linear-gradient(-90deg, red, blue)")))
      (is-equal "-webkit-radial-gradient(50% 50%, circle cover, rgb(255, 0, 0), rgb(0, 0, 255))"
                (text "-webkit-radial-gradient(center, circle cover, red, blue)"))
      (is-equal "-webkit-radial-gradient(center, circle cover, rgb(255, 0, 0), rgb(0, 0, 255))"
                (text "-webkit-radial-gradient(circle, red, blue)"))
      (is-equal "-webkit-radial-gradient(10px 20px, rgb(255, 0, 0), rgb(0, 0, 255))"
                (text "-webkit-radial-gradient(10px 20px, red, blue)"))
      (is-equal "-webkit-radial-gradient(0% 50%, 20px 30px, rgb(255, 0, 0), rgb(0, 0, 255))"
                (text "-webkit-radial-gradient(left, 20px 30px, red, blue)"))
      (is-equal "-webkit-radial-gradient(10px 50%, ellipse contain, rgb(255, 0, 0), rgb(0, 0, 255))"
                (text "-webkit-radial-gradient(10px, contain, red, blue)"))
      (let ((args (clairn/css:gradient-args
                   (gradient "-webkit-radial-gradient(10px 20px, circle contain, red, blue)"))))
        (is-equal '(:circle :closest-side) (subseq args 0 2))
        (is-equal 10d0 (car (third args)))
        (is-equal 20d0 (cdr (third args))))
      (is-equal '(:ellipse :farthest-corner)
                (subseq (clairn/css:gradient-args
                         (gradient "-webkit-radial-gradient(10px 20px, red, blue)"))
                        0 2))
      (is (null (text "-webkit-radial-gradient(circle at 10px 10px, red, blue)")))
      (is (null (text "-webkit-radial-gradient(right 10px top, circle, red, blue)")))
      (is (null (text "-webkit-radial-gradient(top left, 10px, red, blue)"))))))

(deftest computed-value-shapes
  (let ((d (styled "<!doctype html><div id=a>a</div><div id=b>b</div><input id=c type=checkbox>"
                   :css "#a { --x: #000; --y:  1.50  .5em ; box-shadow: inset 1px 2px 3px 4px red, 0 0 1px blue;
                              text-shadow: 1px 1px 2px red; display: grid; grid-template-areas: \"a b\" \"c d\";
                              font-feature-settings: \"liga\" 0, \"kern\"; counter-reset: foo 2 bar;
                              mask-image: linear-gradient(red, blue); mask-repeat: no-repeat;
                              tab-size: 4; font-stretch: condensed }")))
    (is-equal "#000" (cv d "a" "--x"))
    (is-equal "1.50  .5em" (cv d "a" "--y"))
    (is-equal "rgb(255, 0, 0) 1px 2px 3px 4px inset, rgb(0, 0, 255) 0px 0px 1px 0px"
              (cv d "a" "box-shadow"))
    (is-equal "rgb(255, 0, 0) 1px 1px 2px" (cv d "a" "text-shadow"))
    (is-equal "\"a b\" \"c d\"" (cv d "a" "grid-template-areas"))
    (is-equal "\"kern\", \"liga\" 0" (cv d "a" "font-feature-settings"))
    (is-equal "foo 2 bar 0" (cv d "a" "counter-reset"))
    (is-equal "linear-gradient(rgb(255, 0, 0), rgb(0, 0, 255))" (cv d "a" "mask-image"))
    (is-equal "no-repeat" (cv d "a" "mask-repeat"))
    (is-equal "auto" (cv d "a" "mask-size"))
    (is-equal "4" (cv d "a" "tab-size"))
    (is-equal "75%" (cv d "a" "font-stretch"))
    (is-equal "100%" (cv d "b" "font-stretch"))
    (is-equal "none" (cv d "b" "box-shadow"))
    (is-equal "rgba(0, 0, 0, 0)" (cv d "c" "background-color"))
    (is-equal "0px" (cv d "c" "border-top-width"))))

(deftest align-attribute-hints
  (let ((d (styled "<!doctype html><blockquote id=a align=center>x</blockquote><li id=b align=middle>x</li>
<section id=c align=right>x</section><x-y id=d align=bogus>x</x-y><div id=e align=center>x</div>
<h2 id=f align=center>x</h2><button id=g align=right>x</button>")))
    (is-equal "center" (cv d "a" "text-align"))
    (is-equal "center" (cv d "b" "text-align"))
    (is-equal "right" (cv d "c" "text-align"))
    (is-equal "start" (cv d "d" "text-align"))
    (is-equal "-webkit-center" (cv d "e" "text-align"))
    (is-equal "center" (cv d "f" "text-align"))
    (is-equal "center" (cv d "g" "text-align"))))

(deftest contents-children-blockified
  (let ((d (styled "<!doctype html><div style='display:flex'><div style='display:contents'><div style='display:contents'><span id=a>x</span></div></div><span id=b>y</span></div><div style='display:contents'><span id=c>z</span></div>")))
    (is-equal "block" (cv d "a" "display"))
    (is-equal "block" (cv d "b" "display"))
    (is-equal "inline" (cv d "c" "display"))))

(deftest legend-display-blockified
  ;; as Chrome, a legend is block-level wherever it is (not display: contents)
  (let ((d (styled "<!doctype html><legend id=a style='display:inline'>x</legend><legend id=b style='display:inline-flex'>x</legend><legend id=c style='display:inline-table'>x</legend><fieldset><legend id=d style='display:inline-block'>x</legend></fieldset><legend id=e style='display:contents'>x</legend><legend id=f style='display:none'>x</legend>")))
    (is-equal "block" (cv d "a" "display"))
    (is-equal "flex" (cv d "b" "display"))
    (is-equal "table" (cv d "c" "display"))
    (is-equal "block" (cv d "d" "display"))
    (is-equal "contents" (cv d "e" "display"))
    (is-equal "none" (cv d "f" "display"))))

(deftest cascade-details-content-inheritance
  (let ((d (styled "<!doctype html><details id=d open><summary id=s>s</summary><p id=p>x</p><summary id=s2>t</summary></details>"
                   :css "details { color: red; font-size: 10px }
                         details::details-content { color: blue; font-size: 20px }")))
    ;; the first summary is not in the slot
    (is-equal "rgb(255, 0, 0)" (cv d "s" "color"))
    (is-equal "10px" (cv d "s" "font-size"))
    ;; the rest inherit from ::details-content
    (is-equal "rgb(0, 0, 255)" (cv d "p" "color"))
    (is-equal "20px" (cv d "p" "font-size"))
    (is-equal "rgb(0, 0, 255)" (cv d "s2" "color"))))

(deftest individual-transform-properties
  ;; rotate and scale (kept as written) as transform functions, the
  ;; rotation first; translate takes a z
  (let ((d (styled "<!doctype html><div id=a style='rotate:30deg;scale:50% 2'></div><div id=b style='rotate:y 0.25turn'></div><div id=c style='rotate:1 1 0 45deg;scale:2 1 3;translate:1px 2px 3px'></div><div id=d style='rotate:bogus 1deg'></div>")))
    (flet ((fns (id)
             (let ((style (clairn/dom:element-style (clairn/dom:get-element-by-id d id))))
               (individual-transform-functions (clairn/css/properties::style-ref style +rotate+)
                                               (clairn/css/properties::style-ref style +scale+)))))
      (is-equal '((:rotate3d 0 0 1 (:deg . 30d0)) (:scale3d 0.5d0 2d0 1d0)) (fns "a"))
      (is-equal '((:rotate3d 0 1 0 (:deg . 90d0))) (fns "b"))
      (is-equal '((:rotate3d 1d0 1d0 0d0 (:deg . 45d0)) (:scale3d 2d0 1d0 3d0)) (fns "c"))
      (is-equal nil (fns "d"))
      (is-equal "1px 2px 3px" (cv d "c" "translate")))))

(deftest format-px-six-significant-digits
  ;; as Chrome writes the computed values: 6 significant digits
  (is-equal "0.123457" (clairn/css:format-px 0.123456789d0))
  (is-equal "1234.57" (clairn/css:format-px 1234.5678d0))
  (is-equal "10" (clairn/css:format-px 10.0000001d0))
  (is-equal "-2.5" (clairn/css:format-px -2.5d0)))

;;; SAME-STYLE-P answers as EQUALP, with the custom properties made again
;;; for each style (cascade.lisp).
(deftest same-style-as-equalp
  (flet ((vars (parent &rest pairs)
           (let ((table (make-hash-table :test 'equal)))
             (loop for (k v) on pairs by #'cddr do (setf (gethash k table) v))
             (clairn/css/vars::make-vars table parent nil)))
         (style (vars color)
           (let ((style (make-array 3 :initial-element nil)))
             (setf (svref style 0) color (svref style 1) vars)
             style)))
    (let* ((root-a (vars nil "--a" '((:ident . "red"))))
           (root-b (vars nil "--a" '((:ident . "red"))))
           (root-c (vars nil "--a" '((:ident . "blue"))))
           (pairs (list (cons (style (vars root-a "--b" '(1)) :red)
                              (style (vars root-b "--b" '(1)) :red))
                        (cons (style (vars root-a "--b" '(1)) :red)
                              (style (vars root-c "--b" '(1)) :red))
                        (cons (style root-a :red) (style root-b :blue))
                        (cons (style root-a :red) (style nil :red))
                        (cons (style (vars root-a) :red) (style root-b :red))
                        (cons nil (style root-a :red)))))
      (dotimes (twice 2)
        (dolist (pair pairs)
          (is-equal (equalp (car pair) (cdr pair))
                    (clairn/css/vars::same-style-p (car pair) (cdr pair))))))))

;;; ---- namespaces and XML documents (#272)

(defun styled-xml (xml &key (css ""))
  (let* ((d (clairn/html:parse-xml xml))
         (engine (make-style-engine d :author-sheets (list (parse-stylesheet css)))))
    (style-document engine)
    d))

(deftest ua-sheet-is-for-html-elements-only
  ;; the HTML rules of the user-agent sheet do not apply to elements in no
  ;; namespace, and type selectors keep their case in XML documents
  (let ((d (styled-xml "<r><title id='t'>x</title><p id='p'>y</p><Body id='b'>z</Body><x id='h' hidden=''/><B id='u'/></r>"
                       :css "B { color: red } body { color: blue }")))
    (is-equal "inline" (cv d "t" "display"))
    (is-equal "inline" (cv d "p" "display"))
    (is-equal "0px" (cv d "b" "margin-left"))
    (is-equal "rgb(0, 0, 0)" (cv d "b" "color"))
    (is-equal "inline" (cv d "h" "display"))
    (is-equal "rgb(255, 0, 0)" (cv d "u" "color")))
  ;; XHTML: the HTML rules apply; an uppercase selector does not match
  (let ((d (styled-xml "<html xmlns='http://www.w3.org/1999/xhtml'><body><p id='p'>y</p><title id='t'/></body></html>"
                       :css "P { color: red }")))
    (is-equal "block" (cv d "p" "display"))
    (is-equal "none" (cv d "t" "display"))
    (is-equal "rgb(0, 0, 0)" (cv d "p" "color")))
  ;; HTML documents: type selectors ignore case
  (let ((d (styled "<p id=p>x</p>" :css "P { color: red }")))
    (is-equal "rgb(255, 0, 0)" (cv d "p" "color"))))

(deftest css-namespace-rule
  (let ((d (styled-xml "<r xmlns:s='http://www.w3.org/2000/svg'><a id='a'/><s:a id='s'/></r>"
                       :css "@namespace s url(http://www.w3.org/2000/svg);
                             @namespace url(http://www.w3.org/1999/xhtml);
                             s|a { color: red } |a { color: blue } a { color: green }
                             .q, [id] { font-size: 20px } *|*[id=s] { margin-left: 3px }")))
    (is-equal "rgb(0, 0, 255)" (cv d "a" "color"))
    (is-equal "rgb(255, 0, 0)" (cv d "s" "color"))
    ;; the default namespace applies to compounds without a type selector
    (is-equal "16px" (cv d "a" "font-size"))
    (is-equal "3px" (cv d "s" "margin-left")))
  ;; an undeclared prefix makes the selector invalid
  (is-equal :invalid (selector-list-from-string "q|a")))

;;; ---- writing modes (#125)

(deftest logical-properties-follow-the-writing-mode
  (let ((d (styled "<div id=a></div><div id=b></div><div id=c></div><div id=d></div>"
                   :css "div { margin-block-start: 5px; inline-size: 100px; padding-inline-end: 3px;
                               border-block-end: 2px solid; max-block-size: 50px }
                         #a { writing-mode: vertical-rl } #b { writing-mode: vertical-lr }
                         #c { writing-mode: vertical-rl; direction: rtl } #d { writing-mode: tb-rl }")))
    (is-equal '("5px" "100px" "3px" "2px" "50px" "0px")
              (mapcar (lambda (p) (cv d "a" p))
                      '("margin-right" "height" "padding-bottom" "border-left-width" "max-width"
                        "margin-top")))
    (is-equal '("5px" "3px" "2px") (mapcar (lambda (p) (cv d "b" p))
                                           '("margin-left" "padding-bottom" "border-right-width")))
    (is-equal "3px" (cv d "c" "padding-top"))
    (is-equal "vertical-rl" (cv d "d" "writing-mode"))
    (is-equal "5px" (cv d "d" "margin-right"))
    ;; the logical names read the side of the writing mode
    (is-equal "100px" (cv d "a" "inline-size"))
    (is-equal "5px" (cv d "a" "margin-block-start"))))

(deftest text-combine-upright-takes-a-count-of-numerals
  ;; digits alone stands for digits 2; the count is 2 to 4 (else the
  ;; declaration is dropped)
  (let ((d (styled "<p id=a></p><p id=b></p><p id=c></p><p id=e></p>"
                   :css "p { text-combine-upright: all } #a { text-combine-upright: digits }
                         #b { text-combine-upright: digits 4 } #c { text-combine-upright: digits 5 }
                         #e { text-combine-upright: digits 3 3 }")))
    (is-equal '("digits 2" "digits 4" "all" "all")
              (mapcar (lambda (id) (cv d id "text-combine-upright")) '("a" "b" "c" "e")))))

;;; ---- sharing the matched rules between siblings (CLAIRN/CSS/CASCADE)

(defun styled-with (html css setup)
  "Like STYLED, calling SETUP with the elements .c of the document before styling it."
  (let ((d (doc html)))
    (funcall setup (clairn/css/selector::query-selector-all d ".c"))
    (style-document (make-style-engine d :author-sheets (list (parse-stylesheet css))))
    d))

(defun cvs (document property)
  "The values of PROPERTY of the elements .c of DOCUMENT, in order."
  (mapcar (lambda (e) (property-value-string (clairn/dom:element-style e) property))
          (clairn/css/selector::query-selector-all document ".c")))

(deftest cascade-sibling-sharing-structure
  ;; siblings with the same name and attributes do not share what depends on
  ;; their position, their siblings or their children
  (let ((d (styled "<!doctype html><ul id=u><li class=c></li><li class=c></li><li class=c><b></b></li><li class=c></li><li class=c></li></ul>"
                   :css ".c { margin-left: 1px }
                         .c:nth-child(2) { margin-left: 2px }
                         .c:first-child { padding-left: 3px }
                         .c:last-child { padding-left: 4px }
                         .c:has(b) { margin-top: 5px }
                         .c:empty { padding-top: 6px }
                         .c:nth-child(2) + .c { margin-right: 7px }
                         .c:has(b) ~ .c { padding-right: 8px }
                         .c:is(:nth-child(4)) { margin-bottom: 9px }
                         .c:not(:nth-child(odd)) { padding-bottom: 10px }
                         #u > .c:nth-last-child(2) { border-left: 1px solid }")))
    (is-equal '("1px" "2px" "1px" "1px" "1px") (cvs d "margin-left"))
    (is-equal '("3px" "0px" "0px" "0px" "4px") (cvs d "padding-left"))
    (is-equal '("0px" "0px" "5px" "0px" "0px") (cvs d "margin-top"))
    (is-equal '("6px" "6px" "0px" "6px" "6px") (cvs d "padding-top"))
    (is-equal '("0px" "0px" "7px" "0px" "0px") (cvs d "margin-right"))
    (is-equal '("0px" "0px" "0px" "8px" "8px") (cvs d "padding-right"))
    (is-equal '("0px" "0px" "0px" "9px" "0px") (cvs d "margin-bottom"))
    (is-equal '("0px" "10px" "0px" "10px" "0px") (cvs d "padding-bottom"))
    (is-equal '("0px" "0px" "0px" "1px" "0px") (cvs d "border-left-width"))))

(deftest cascade-sibling-sharing-attributes-and-state
  ;; siblings that differ in an attribute, the inline style, the state bits or
  ;; the popover mark do not share
  (let ((d (styled-with
            "<!doctype html><div><i class=c></i><i class=c data-k=1></i><i class=c style='padding-top: 3px'></i><i class=c></i><i class=c></i><i class=c></i><i class=c id=g></i><i class=c></i></div>"
            ".c { margin-left: 1px } [data-k] { margin-left: 2px }
             .c:hover { margin-top: 4px } :focus-visible { margin-right: 5px }
             .c:popover-open { margin-bottom: 6px } #g { padding-left: 7px }"
            (lambda (cs)
              (setf (clairn/dom:element-state (nth 3 cs)) +state-hover+)
              (setf (clairn/dom:element-state (nth 4 cs))
                    (logior +state-focus+ +state-focus-visible+))
              (setf (getf (clairn/dom:node-plist (nth 5 cs)) :popover-open) t)))))
    (is-equal '("1px" "2px" "1px" "1px" "1px" "1px" "1px" "1px") (cvs d "margin-left"))
    (is-equal '("0px" "0px" "3px" "0px" "0px" "0px" "0px" "0px") (cvs d "padding-top"))
    (is-equal '("0px" "0px" "0px" "4px" "0px" "0px" "0px" "0px") (cvs d "margin-top"))
    (is-equal '("0px" "0px" "0px" "0px" "5px" "0px" "0px" "0px") (cvs d "margin-right"))
    (is-equal '("0px" "0px" "0px" "0px" "0px" "6px" "0px" "0px") (cvs d "margin-bottom"))
    (is-equal '("0px" "0px" "0px" "0px" "0px" "0px" "7px" "0px") (cvs d "padding-left"))))

(deftest cascade-sibling-sharing-reuses
  ;; siblings alike share the list of matched rules; a pure selector stays pure
  ;; and one that looks at the siblings does not
  (flet ((pure (s) (clairn/css/selector:csel-subject-pure-p
                    (first (clairn/css/selector::selector-list-from-string s)))))
    (is (pure ".a .b:hover[x=y]:is(.c, :focus)"))
    (is (pure ".a:nth-child(2) > .b"))
    (is (not (pure ".b:nth-child(2)")))
    (is (not (pure ".a + .b")))
    (is (not (pure ".a ~ .b")))
    (is (not (pure ".b:has(i)")))
    (is (not (pure ".b:empty")))
    (is (not (pure ":is(.b, :first-child)")))
    (is (not (pure ".b:not(:last-child)"))))
  (let* ((d (doc "<!doctype html><ul><li class=c></li><li class=c></li><li class=d></li></ul>"))
         (engine (make-style-engine d :author-sheets (list (parse-stylesheet ".c { color: red }"))))
         (index (clairn/css/cascade::ensure-index engine))
         (lis (clairn/css/selector::query-selector-all d "li"))
         (clairn/css/cascade:*sibling-matches* (list '())))
    (let ((a (clairn/css/cascade:shared-matching-entries index (first lis)))
          (b (clairn/css/cascade:shared-matching-entries index (second lis)))
          (c (clairn/css/cascade:shared-matching-entries index (third lis))))
      (is a)
      (is (eq a b))
      (is (not (eq a c))))))
