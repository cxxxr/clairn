;;;; Smoke tests of the JavaScript engine with real libraries: loads the
;;;; production builds from a node_modules directory and checks a result.
;;;; See scripts/js-smoke.

(defpackage :clairn.js.smoke
  (:use :cl)
  (:export #:main #:run))

(in-package :clairn.js.smoke)

(defvar *modules-directory* "node_modules/")

(defun read-js (path)
  (clairn.js:utf16-to-lisp-string
   (clairn/js/unicode::utf8-decode-to-utf16-lenient (clairn.platform:read-file-octets path))))

(defparameter *cases*
  '(("lodash" ("lodash/lodash.min.js")
     "JSON.stringify([_.chunk([1,2,3,4,5],2), _.sortBy([{a:3},{a:1},{a:2}],'a'), _.camelCase('foo bar-baz'), _.uniq([1,1,2]), _.merge({a:{b:1}},{a:{c:2}}), _.template('hi <%= x %>')({x:5})])"
     "[[[1,2],[3,4],[5]],[{\"a\":1},{\"a\":2},{\"a\":3}],\"fooBarBaz\",[1,2],{\"a\":{\"b\":1,\"c\":2}},\"hi 5\"]")
    ("underscore" ("underscore/underscore-umd-min.js")
     "JSON.stringify(_.map([1,2,3], function(x){return x*2}))" "[2,4,6]")
    ("react + react-dom/server (production)"
     ("react/umd/react.production.min.js"
      "react-dom/umd/react-dom-server-legacy.browser.production.min.js")
     "var e = React.createElement; function App(p){ var s = React.useState(3); return e('div', {className:'a', style:{color:'red'}}, e('h1', null, 'Hello ', p.name), e('ul', null, [1,2,3].map(function(i){return e('li',{key:i}, 'item ' + i * s[0])}))) } ReactDOMServer.renderToString(e(App, {name:'World & <co>'}))"
     "<div class=\"a\" style=\"color:red\"><h1>Hello <!-- -->World &amp; &lt;co&gt;</h1><ul><li>item 3</li><li>item 6</li><li>item 9</li></ul></div>")
    ("react + react-dom/server (development)"
     ("react/umd/react.development.js"
      "react-dom/umd/react-dom-server-legacy.browser.development.js")
     "var e = React.createElement; class C extends React.Component { render() { return e('p', {id: this.props.id}, this.props.children) } } ReactDOMServer.renderToString(e('section', null, e(C, {id: 'x'}, 'a', 'b'), e(React.Fragment, null, [1,2].map(i => e('i', {key: i}, i)))))"
     "<section><p id=\"x\">a<!-- -->b</p><i>1</i><i>2</i></section>")
    ("moment" ("moment/min/moment.min.js")
     "moment('2024-01-05T10:20:30Z').utc().format('YYYY-MM-DD HH:mm:ss dddd') + ' ' + moment.duration(3, 'hours').humanize()"
     "2024-01-05 10:20:30 Friday 3 hours")
    ("handlebars" ("handlebars/dist/handlebars.min.js")
     "Handlebars.compile('Hello {{name}}! {{#each xs}}<{{this}}>{{/each}}')({name:'W', xs:[1,2,3]})"
     "Hello W! <1><2><3>")
    ("immutable" ("immutable/dist/immutable.min.js")
     "Immutable.Map({a:1}).set('b',2).toJS().b + Immutable.List([1,2,3]).map(function(x){return x*x}).toArray().join()"
     "21,4,9")
    ("marked" ("marked/lib/marked.umd.js")
     "marked.parse('# Hi\\n\\n*a* **b** `c`\\n\\n- x\\n- y').replace(/\\n/g, '')"
     "<h1>Hi</h1><p><em>a</em> <strong>b</strong> <code>c</code></p><ul><li>x</li><li>y</li></ul>")
    ("vue (loads)" ("vue/dist/vue.global.prod.js")
     "typeof Vue.createApp + ' ' + typeof Vue.reactive + ' ' + Vue.computed(function(){ return Vue.ref(20).value * 2 + 2 }).value"
     "function function 42")
    ("rxjs" ("rxjs/dist/bundles/rxjs.umd.min.js")
     "var out=[]; rxjs.of(1,2,3).pipe(rxjs.map(function(x){return x*10}), rxjs.filter(function(x){return x>10})).subscribe(function(v){out.push(v)}); out.join()"
     "20,30")))

(defun now-ms ()
  (round (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun run-case (name files expression expected)
  (let ((realm (clairn.js:make-realm))
        (start (now-ms)))
    (handler-case
        (clairn.js:with-realm (realm)
          (clairn.js:evaluate "var self = globalThis, window = globalThis, global = globalThis; var process = {env: {NODE_ENV: 'production'}};")
          (dolist (f files)
            (clairn.js:evaluate (read-js (concatenate 'string *modules-directory* f)) :name f))
          (let ((result (clairn.js:lisp-string (clairn.js:evaluate expression))))
            (clairn.js:run-jobs)
            (cond ((string= result expected)
                   (format t "ok    ~A (~D ms)~%" name (- (now-ms) start))
                   t)
                  (t (format t "FAIL  ~A~%  expected ~A~%  got      ~A~%" name expected result)
                     nil))))
      (clairn.js:js-condition (c)
        (format t "FAIL  ~A: ~A~%~A~%" name (clairn.js:js-condition-message c)
                (clairn.js:js-condition-stack c))
        nil)
      (error (c) (format t "FAIL  ~A: Lisp error ~A~%" name c) nil))))

(defun run (modules)
  (let ((*modules-directory* (if (char= (char modules (1- (length modules))) #\/)
                       modules
                       (concatenate 'string modules "/")))
        (failures 0))
    (dolist (c *cases*)
      (unless (apply #'run-case c) (incf failures)))
    (format t "~D of ~D passed~%" (- (length *cases*) failures) (length *cases*))
    (finish-output)
    (zerop failures)))

(defun main ()
  (clairn.platform:exit
   (if (run (first (last (clairn.platform:command-line-arguments)))) 0 1)))
