;;;; Tests of content-visibility: auto (CLAIRN/LAYOUT's content-visibility.lisp):
;;;; which elements are relevant to the user, after a scroll and a focus,
;;;; and contain-intrinsic-size: auto.  Laying out needs fonts: SBCL and
;;;; the native program only.

(defpackage :clairn-tests/browser/content-visibility
  (:use :cl :clairn/test)
  (:import-from :clairn/browser)
  (:import-from :clairn/dom)
  (:import-from :clairn/script))

(in-package :clairn-tests/browser/content-visibility)

(defun cv-browser (html)
  "A browser of 1280x720 showing HTML (no \"#\" in it), its scripts run."
  (let ((browser (clairn/browser:make-browser :width 1280 :height 720 :scripting t))
        (clairn/script:*console-to-stderr* nil))
    (clairn/browser:browser-navigate browser (concatenate 'string "data:text/html," html))
    (clairn/browser::browser-run-loop browser)
    browser))

(defun cv-js (browser source)
  (prog1 (clairn/browser:page-eval (clairn/browser:browser-page browser) source)
    (clairn/browser::browser-run-loop browser)))

(defun cv-laid-out-p (browser id)
  "True when the element of id ID has a box (its contents were not skipped)."
  (let ((element (clairn/dom:get-element-by-id
                  (clairn/browser:page-document (clairn/browser:browser-page browser)) id)))
    (and element (clairn/dom:element-box element) t)))

(defparameter *cv-items*
  ;; 200 items of 30px (10px while skipped) in a scroller of 200px, each
  ;; logging its contentvisibilityautostatechange
  "<body style='margin:0'><style>.i{content-visibility:auto;contain-intrinsic-size:auto 10px}.i div{height:30px}</style><div id=s style='height:200px;overflow:auto'></div><script>var log=[];for(let k=0;k<200;k++){const d=document.createElement('div');d.className='i';d.id='i'+k;d.innerHTML='<div id=c'+k+'><button id=b'+k+'>b</button></div>';d.addEventListener('contentvisibilityautostatechange',e=>log.push(k+(e.skipped?'S':'R')));s.appendChild(d)}</script>")

#-(and clysm (not clysm-native))
(deftest content-visibility-follows-a-scroll
  ;; the items near the scrollport are laid out with their contents (the
  ;; first 128: judged first at 10px each, and kept once laid out); those
  ;; further are skipped until the scroller is scrolled near them (the
  ;; values are Chrome's: 150% of the viewport around)
  (let ((browser (cv-browser *cv-items*)))
    (is (cv-laid-out-p browser "c127"))
    (is (not (cv-laid-out-p browser "c128")))
    (is-equal "4560" (cv-js browser "String(s.scrollHeight)"))
    (cv-js browser "log.length = 0; s.scrollTop = 1500")
    (is (cv-laid-out-p browser "c100"))
    (is (not (cv-laid-out-p browser "c180")))
    (is-equal "0S 13S 43R 92R"
              (cv-js browser "[log[0], log[log.indexOf('43R') - 1], log.find(x => x.endsWith('R')), log[log.length - 1]].join(' ')"))
    ;; (the items laid out once keep their size: nothing above moved)
    (is-equal "4560 0" (cv-js browser "s.scrollHeight + ' ' + i50.getBoundingClientRect().top"))))

#-(and clysm (not clysm-native))
(deftest content-visibility-follows-the-focus
  ;; focus() on a button in a skipped item: the item is relevant (its
  ;; contents are laid out) while the focus is in it
  (let ((browser (cv-browser *cv-items*)))
    (is (not (cv-laid-out-p browser "c150")))
    (is-equal "b150 21"
              (cv-js browser "log.length = 0; b150.focus({preventScroll: true}); document.activeElement.id + ' ' + b150.getBoundingClientRect().height"))
    (is (cv-laid-out-p browser "c150"))
    (is-equal "150R 0" (cv-js browser "log.join() + ' ' + s.scrollTop"))
    (cv-js browser "b150.blur()")
    (is-equal "150R,150S" (cv-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest content-visibility-forced-layout-of-skipped-contents
  ;; getBoundingClientRect of an element in skipped contents lays them out
  ;; for it (the item stays skipped)
  (let ((browser (cv-browser *cv-items*)))
    (is-equal "4060 30 10"
              (cv-js browser "[c150.getBoundingClientRect().top, c150.getBoundingClientRect().height, i150.getBoundingClientRect().height].join(' ')"))
    (is (not (cv-laid-out-p browser "c150")))))

#-(and clysm (not clysm-native))
(deftest contain-intrinsic-size-auto-remembers-the-size
  ;; an element with contain-intrinsic-size: auto laid out with its
  ;; contents (60px) keeps that size when they are skipped later, far below
  ;; the viewport: not the 10px of contain-intrinsic-size
  (let ((browser (cv-browser "<body style='margin:0'><style>.c{contain-intrinsic-size:auto 10px}.c div{height:60px}.auto{content-visibility:auto}</style><div style='height:5000px'></div><div class=c id=b><div id=bc>b</div></div><div class='c auto' id=n><div>n</div></div>")))
    (is-equal "60 10" (cv-js browser "b.getBoundingClientRect().height + ' ' + n.getBoundingClientRect().height"))
    (cv-js browser "b.classList.add('auto')")
    (is (not (cv-laid-out-p browser "bc")))
    (is-equal "60 5070" (cv-js browser "b.getBoundingClientRect().height + ' ' + document.body.scrollHeight"))))
