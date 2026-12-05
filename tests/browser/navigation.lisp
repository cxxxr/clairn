;;;; Tests of the Navigation API (window.navigation): its entries, the
;;;; navigate event and the promises of its methods, in a browser without a
;;;; window.  The pages come from FAKE-SITE-TRANSPORT (window.lisp): the API
;;;; is off in documents of an opaque origin (data: URLs).

(defpackage :clairn-tests/browser/navigation
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:+view-top+ #:browser-js #:with-fake-sites)
  (:import-from :clairn/browser)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/navigation)

(defmacro with-navigation-browser ((browser routes) &body body)
  "Run BODY with BROWSER at the first URL of ROUTES (see WITH-FAKE-SITES)."
  (let ((routes-var (gensym)))
    `(let ((,routes-var ,routes))
       (with-navigation-browser-1 (,browser ,routes-var) ,@body))))

(defmacro with-navigation-browser-1 ((browser routes) &body body)
  (let ((log (gensym)))
    `(with-fake-sites (,log ,routes)
       (let ((,browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                    :scripting t)))
         (clairn/browser:browser-navigate ,browser (first (first ,routes)))
         (clairn/browser::browser-run-loop ,browser)
         ,@body))))

(defparameter *navigation-log-script*
  "<script>
window.log = [];
const name = (u) => u.slice(u.lastIndexOf('/') + 1);
navigation.addEventListener('navigate', e => {
  log.push('navigate ' + e.navigationType + ' ' + name(e.destination.url) + ' ' + e.hashChange);
  if (e.destination.url.includes('#i')) e.intercept({handler() { log.push('handler') }});
  if (e.destination.url.includes('#no')) e.preventDefault();
});
navigation.addEventListener('currententrychange', e => log.push('change ' + e.navigationType + ' ' + name(e.from.url)));
navigation.addEventListener('navigatesuccess', () => log.push('success'));
navigation.addEventListener('navigateerror', e => log.push('error ' + e.error.name));
addEventListener('popstate', () => log.push('popstate'));
</script>"
  "A script that logs the events of the Navigation API in window.log.")

(defun navigation-log (browser)
  (prog1 (browser-js browser "log.join(', ')")
    (browser-js browser "log = []; 1")))

#-(and clysm (not clysm-native))
(deftest navigation-api-entries-follow-the-history
  ;; the entries of the document: one at first, one more for a new
  ;; fragment and for pushState (whose state the entry does not keep);
  ;; each has a key, and the events come in the order of HTML (a
  ;; navigation aborts the one before it that has not finished)
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" ,*navigation-log-script*)))
    (is-equal "1 0 true false false"
              (browser-js browser "[navigation.entries().length, navigation.currentEntry.index, navigation.currentEntry.key.length > 0, navigation.canGoBack, navigation.canGoForward].join(' ')"))
    (browser-js browser "location.hash = 'a'; history.pushState(1, '', '?q'); history.replaceState(2, ''); 1")
    (is-equal "navigate push p.html#a true, change push p.html, popstate, error AbortError, navigate push p.html?q false, change push p.html#a, error AbortError, navigate replace p.html?q false, change replace p.html?q, success"
              (navigation-log browser))
    (is-equal "p.html,p.html#a,p.html?q 2 true false"
              (browser-js browser "[navigation.entries().map(e => name(e.url)).join(), navigation.currentEntry.index, navigation.canGoBack, navigation.canGoForward].join(' ')"))
    ;; a canceled navigate event: nothing changes
    (browser-js browser "location.hash = 'no'; 1")
    (is (clairn/util:string-suffix-p "p.html?q" (clairn/browser:browser-url browser)))
    (is-equal "3" (browser-js browser "navigation.entries().length"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-navigate-intercept-and-traverse
  ;; navigate() with intercept(): the entry changes with its state, the
  ;; handler runs, committed and finished fulfill with the entry; back()
  ;; and the browser's back go to the entry before, forward() returns
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" ,*navigation-log-script*)))
    (browser-js browser "const r = navigation.navigate('#i', {state: {n: 5}}); r.committed.then(e => log.push('committed ' + e.getState().n)); r.finished.then(e => log.push('finished ' + e.index)); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "navigate push p.html#i true, change push p.html, handler, success, committed 5, finished 1"
              (navigation-log browser))
    (is-equal "5" (browser-js browser "navigation.currentEntry.getState().n"))
    (browser-js browser "navigation.back().finished.then(e => log.push('back ' + e.index)); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "navigate traverse p.html true, change traverse p.html#i, popstate, success, back 0"
              (navigation-log browser))
    (is-equal "0 true" (browser-js browser "[navigation.currentEntry.index, navigation.canGoForward].join(' ')"))
    (clairn/browser:browser-forward browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "1 p.html#i"
              (browser-js browser "[navigation.currentEntry.index, name(location.href)].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-popstate-of-an-intercepted-traversal-is-a-task
  ;; as Chrome (WPT intercept-popstate-no-handler): popstate of a traversal
  ;; that a navigate listener intercepted comes from a task, after its
  ;; finished promise fulfills; without intercept() at once
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" ,*navigation-log-script*)))
    (browser-js browser "navigation.addEventListener('navigate', e => { if (e.navigationType === 'traverse' && e.destination.getState() === 'i') e.intercept({handler() { log.push('h') }}); }); navigation.navigate('#a', {state: 'i'}); history.pushState(null, '', '#b'); 1")
    (clairn/browser::browser-run-loop browser)
    (navigation-log browser)
    (browser-js browser "navigation.back().finished.then(() => log.push('finished')); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "navigate traverse p.html#a true, change traverse p.html#b, h"
              (navigation-log browser))
    (clairn/browser::browser-run-loop browser)
    (clairn/browser::browser-run-loop browser)
    (is (clairn/util:string-prefix-p "popstate" (navigation-log browser)))
    (browser-js browser "navigation.forward().finished.then(() => log.push('finished')); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "navigate traverse p.html#b true, change traverse p.html#a, popstate, success, finished"
              (navigation-log browser))))

#-(and clysm (not clysm-native))
(deftest navigation-api-a-web-document-does-not-load-a-file
  ;; as Chrome (WPT navigate-file-url): a document of the web does not go
  ;; to a file: URL; the promises of navigate() reject with AbortError
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" "<p>p</p>")))
    (browser-js browser "window.log = []; const r = navigation.navigate('file:///etc/hosts'); r.committed.catch(e => log.push('c ' + e.name)); r.finished.catch(e => log.push('f ' + e.name)); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "c AbortError,f AbortError" (browser-js browser "log.join()"))
    (is-equal "https://a.test/p.html" (clairn/browser:browser-url browser))))

#-(and clysm (not clysm-native))
(deftest navigation-api-entries-of-other-documents
  ;; a new document of the same origin keeps the entries before it; its
  ;; activation tells how it came; one of another origin starts again
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" "<p>p</p>")
                                      ("https://a.test/q.html" "text/html" "<p>q</p>")
                                      ("https://b.test/r.html" "text/html" "<p>r</p>")))
    (browser-js browser "history.pushState(null, '', '#x'); 1")
    (clairn/browser:browser-navigate browser "https://a.test/q.html")
    (clairn/browser::browser-run-loop browser)
    (is-equal "p.html,p.html#x,q.html push p.html#x true false"
              (browser-js browser "const n = (u) => u.slice(u.lastIndexOf('/') + 1); [navigation.entries().map(e => n(e.url)).join(), navigation.activation.navigationType, n(navigation.activation.from.url), navigation.currentEntry.sameDocument, navigation.entries()[1].sameDocument].join(' ')"))
    (clairn/browser:browser-reload browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "reload 3" (browser-js browser "navigation.activation.navigationType + ' ' + navigation.entries().length"))
    (clairn/browser:browser-navigate browser "https://b.test/r.html")
    (clairn/browser::browser-run-loop browser)
    (is-equal "1 0" (browser-js browser "navigation.entries().length + ' ' + navigation.currentEntry.index"))
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "q.html 2 traverse"
              (browser-js browser "location.pathname.slice(1) + ' ' + navigation.currentEntry.index + ' ' + navigation.activation.navigationType"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-errors-of-the-methods
  ;; the promises of a method that cannot navigate are rejected at once;
  ;; updateCurrentEntry changes the state and fires currententrychange
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" ,*navigation-log-script*)))
    (browser-js browser "window.errs = []; const add = (p) => p.committed.catch(e => errs.push(e.name)); add(navigation.navigate('http://[bad')); add(navigation.navigate('javascript:1')); add(navigation.back()); add(navigation.traverseTo('nokey')); add(navigation.navigate('#a', {state: () => 1})); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "SyntaxError,NotSupportedError,InvalidStateError,InvalidStateError,DataCloneError"
              (browser-js browser "errs.join()"))
    (browser-js browser "navigation.updateCurrentEntry({state: 7}); 1")
    (is-equal "change null p.html" (navigation-log browser))
    (is-equal "7 null" (browser-js browser "navigation.currentEntry.getState() + ' ' + history.state"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-precommit-handler-and-redirect
  ;; intercept() with precommitHandler: the commit waits for it; redirect()
  ;; changes where the navigation goes; a traversal waits too, and a
  ;; rejected one stays where it was
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html" ,*navigation-log-script*)))
    (browser-js browser "navigation.onnavigate = e => { if (e.navigationType !== 'traverse') e.intercept({precommitHandler: c => { log.push('pre ' + name(location.href)); c.redirect('#r', {state: 3}); }}); }; navigation.navigate('#i').committed.then(e => log.push('committed ' + name(e.url) + ' ' + e.getState())); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "navigate push p.html#i true, pre p.html, change push p.html, handler, committed p.html#r 3, success"
              (navigation-log browser))
    (browser-js browser "navigation.onnavigate = e => e.intercept({precommitHandler: () => Promise.reject(new Error('x'))}); navigation.back().finished.catch(e => log.push('rejected ' + e.message)); 1")
    ;; (the traversal, then the task that runs the precommit handler's promise)
    (clairn/browser::browser-run-loop browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "navigate traverse p.html true, error Error, rejected x" (navigation-log browser))
    (is-equal "1 p.html#r" (browser-js browser "[navigation.currentEntry.index, name(location.href)].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-navigate-event-of-forms-and-links
  ;; a form submitted fires navigate with the submitter (or the form) as
  ;; sourceElement and, for a POST, its formData; a link, the link.  A form
  ;; navigates from a task, and a second submission of the form replaces
  ;; the first: the link goes first
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html"
                                       ,(concatenate 'string *navigation-log-script*
                                                "<form id=f method=post action=q.html><input name=n value=v><button id=b>b</button></form><a id=l href=#x>l</a>"))))
    (browser-js browser "navigation.onnavigate = e => { e.preventDefault(); log.push([e.navigationType, name(e.destination.url), e.sourceElement && e.sourceElement.id, e.formData && e.formData.get('n')].join(' ')); }; f.requestSubmit(b); f.method = 'get'; f.requestSubmit(); l.click(); 1")
    (clairn/browser::browser-run-loop browser)
    (browser-js browser "f.method = 'post'; f.requestSubmit(b); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal (concatenate 'string "navigate push p.html#x true, push p.html#x l , error AbortError, "
                           "navigate push q.html?n=v false, push q.html?n=v f , error AbortError, "
                           "navigate push q.html false, push q.html b v, error AbortError")
              (browser-js browser "log.join(', ')"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-frame-window-reused-and-detached
  ;; the Window of the initial about:blank of a frame stays for the
  ;; document of its origin that the frame loads (a listener set on it
  ;; then still hears); once the frame is removed, the window that a
  ;; script keeps is still there, and its navigations are aborted
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html"
                                       "<iframe id=i src=f.html></iframe><script>window.w0 = i.contentWindow; w0.navigation.onnavigate = e => window.heard = e.destination.url.split('/').pop(); window.o0 = w0.Object;</script>")
                                      ("https://a.test/f.html" "text/html" "<p>f</p>")))
    (is-equal "true true"
              (browser-js browser "[w0.Object === o0, i.contentWindow.Object === o0].join(' ')"))
    (browser-js browser "i.contentWindow.location.hash = 'x'; 1")
    (is-equal "f.html#x" (browser-js browser "heard"))
    (browser-js browser "window.errs = []; const w = i.contentWindow; w.navigation.onnavigate = () => i.remove(); const r = w.navigation.navigate('#y'); r.committed.catch(e => errs.push(e.name)); r.finished.catch(e => errs.push(e.name)); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "AbortError,AbortError" (browser-js browser "errs.join()"))
    (is-equal "true object true 0"
              (browser-js browser "[typeof w0.DOMException === 'function', typeof w0.navigation, w0.parent === null, w0.length].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest navigation-api-beforeunload-and-unload-counter
  ;; a navigation to another document fires beforeunload first; while it
  ;; and pagehide are dispatched, the methods of navigation reject with
  ;; InvalidStateError and window.open gives null
  (with-navigation-browser (browser `(("https://a.test/p.html" "text/html"
                                       "<iframe id=i src=f.html></iframe><script>window.out = [];</script>")
                                      ("https://a.test/f.html" "text/html"
                                       "<script>const add = (k) => { navigation.navigate('#z').committed.catch(e => parent.out.push(k + ' ' + e.name)); parent.out.push(k + ' ' + open('q.html')); }; onbeforeunload = () => add('beforeunload'); onpagehide = () => add('pagehide');</script>")
                                      ("https://a.test/q.html" "text/html" "<p>q</p>")))
    (browser-js browser "i.contentWindow.location.href = 'q.html'; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "beforeunload InvalidStateError,beforeunload null,pagehide InvalidStateError,pagehide null"
              (browser-js browser "out.sort().join()"))
    ;; navigation.reload() fires beforeunload too
    (browser-js browser "out = []; i.contentWindow.location.href = 'f.html'; 1")
    (clairn/browser::browser-run-loop browser)
    (browser-js browser "out = []; i.contentWindow.navigation.reload(); 1")
    (clairn/browser::browser-run-loop browser)
    (is (search "beforeunload" (browser-js browser "out.join()")))))
