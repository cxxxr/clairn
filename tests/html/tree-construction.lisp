;;;; Tree construction against html5lib-tests/tree-construction/*.dat.

(defpackage :clairn-tests/html/tree-construction
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/html/tokenizer #:read-test-file)
  (:import-from :clairn/dom #:document #:document-body #:document-fragment-host
                           #:document-fragment-p #:document-head #:document-mode #:document-title
                           #:dump-tree #:element #:element-named-p #:find-element
                           #:get-element-by-id #:inner-html #:intern-name #:make-document
                           #:make-element #:node-first-child #:node-plist #:text #:text-content
                           #:text-data)
  (:import-from :clairn/html #:insert-input #:parse-html #:parse-html-fragment #:parser))

(in-package :clairn-tests/html/tree-construction)

(defparameter *tree-construction-test-files*
  '("adoption01" "adoption02" "blocks" "comments01" "doctype01" "domjs-unsafe"
    "entities01" "entities02" "foreign-fragment" "html5test-com" "inbody01" "isindex"
    "main-element" "math" "menuitem-element" "namespace-sensitivity" "noscript01"
    "pending-spec-changes-plain-text-unsafe" "pending-spec-changes" "plain-text-unsafe"
    "quirks01" "ruby" "scriptdata01" "search-element" "svg" "tables01" "template"
    "tests1" "tests10" "tests11" "tests12" "tests14" "tests15" "tests16" "tests17"
    "tests18" "tests19" "tests2" "tests20" "tests21" "tests22" "tests23" "tests24"
    "tests25" "tests26" "tests3" "tests4" "tests5" "tests6" "tests7" "tests8" "tests9"
    "tests_innerHTML_1" "tricky01" "void-in-phrasing" "webkit01" "webkit02"))

(defstruct tree-test data context (scripting nil) expected)

(defun join-lines (lines)
  (join-strings lines (string #\Newline)))

(defun parse-tree-tests (text)
  "The tests of a .dat file."
  (let ((tests '()) (section nil) (previous "")
        (data '()) (document '()) (context nil) (scripting nil))
    (flet ((finish ()
             (when section
               (loop while (and document (string= (car document) ""))
                     do (pop document))
               (push (make-tree-test :data (join-lines (nreverse data))
                                     :context context :scripting scripting
                                     :expected (join-lines (nreverse document)))
                     tests))
             (setf data '() document '() context nil scripting nil)))
      (dolist (line (split-string text #\Newline))
        (cond ((and (string= line "#data") (or (null section) (string= previous "")))
               (finish)
               (setf section :data))
              ((and (string= line "#errors") (eq section :data)) (setf section :errors))
              ((and (string= line "#new-errors") (eq section :errors)))
              ((and (string= line "#document-fragment") (eq section :errors))
               (setf section :fragment))
              ((and (string= line "#script-on") (member section '(:errors :fragment)))
               (setf scripting :on))
              ((and (string= line "#script-off") (member section '(:errors :fragment)))
               (setf scripting :off))
              ((and (string= line "#document") (member section '(:errors :fragment)))
               (setf section :document))
              (t (ecase section
                   (:data (push line data))
                   (:errors)
                   (:fragment (setf context line))
                   (:document (push line document))
                   ((nil)))))
        (setf previous line))
      (finish))
    (nreverse tests)))

(defun make-context-element (document spec)
  (let ((space (position #\Space spec)))
    (if space
        (make-element document (subseq spec (1+ space))
                      :namespace (if (string= (subseq spec 0 space) "svg") :svg :mathml))
        (make-element document spec))))

(defun run-tree-test (test)
  "The dump of the tree that the parser builds for TEST."
  (let* ((context (tree-test-context test))
         (root (if context
                   (parse-html-fragment (tree-test-data test)
                                        (make-context-element (make-document) context))
                   (parse-html (tree-test-data test))))
         (dump (with-output-to-string (out) (dump-tree root out))))
    (string-right-trim '(#\Newline) dump)))

(defun run-tree-test-file (name)
  (let ((tests (parse-tree-tests (read-test-file (concat "tree-construction/" name ".dat"))))
        (runs 0) (failures 0))
    (dolist (test tests)
      (unless (eq (tree-test-scripting test) :on)
        (incf runs)
        (let ((actual (handler-case (run-tree-test test)
                        (error (e) (format nil "ERROR: ~A" e)))))
          (unless (string= actual (tree-test-expected test))
            (incf failures)
            (when (<= failures 3)
              (format t "~&  ~A: ~S~@[ (in ~A)~]~%expected:~%~A~%got:~%~A~%"
                      name (tree-test-data test) (tree-test-context test)
                      (tree-test-expected test) actual))))))
    (format t "~&  tree-construction/~A: ~D/~D~%" name (- runs failures) runs)
    (values runs failures)))

(deftest html5lib-tree-construction
  (let ((total 0) (failed 0))
    (dolist (name *tree-construction-test-files*)
      (multiple-value-bind (runs failures) (run-tree-test-file name)
        (incf total runs)
        (incf failed failures)
        (is-equal 0 failures)))
    (format t "~&tree construction: ~D of ~D passed~%" (- total failed) total)))

(deftest html-parser-api
  (let ((document (parse-html "<!DOCTYPE html><title>T</title><p id=a>x<b>y</b><script>1<2</script>")))
    (is-equal :no-quirks (document-mode document))
    (is-equal "T" (document-title document))
    (is-equal "x" (text-data (node-first-child (get-element-by-id document "a"))))
    (is-equal "1<2" (text-content (find-element document
                                                (lambda (e) (element-named-p e (intern-name "script")))))))
  (is-equal :quirks (document-mode (parse-html "<p>x")))
  (is-equal :limited-quirks
            (document-mode (parse-html "<!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.0 Transitional//EN\" \"http://www.w3.org/TR/xhtml1/DTD/xhtml1-transitional.dtd\"><p>")))
  ;; noscript is raw text when scripting is enabled
  (is-equal "<p>x"
            (text-content (document-head (parse-html "<noscript><p>x</noscript>" :scripting t))))
  (is-equal ""
            (text-content (document-head (parse-html "<noscript><p>x</noscript>"))))
  ;; CR LF and CR become LF
  (is-equal (format nil "a~%b~%c")
            (text-content (document-body (parse-html (format nil "a~C~Cb~Cc" #\Return #\Newline #\Return)))))
  ;; the script hook, and input inserted at the current position
  (let* ((seen '())
         (document (parse-html "<body><script>a</script>c"
                               :script-hook (lambda (element parser)
                                              (push (text-content element) seen)
                                              (when (null (cdr seen))
                                                (insert-input parser "<b>w</b><script>n</script>"))))))
    (is-equal '("n" "a") seen)
    (is-equal "<script>a</script><b>w</b><script>n</script>c"
              (inner-html (document-body document))))
  ;; the writes of one script go in in order (each after the one before)
  (let ((document (parse-html "<body><script>a</script>c"
                              :script-hook (lambda (element parser)
                                             (declare (ignore element))
                                             (dotimes (i 3)
                                               (insert-input parser (format nil "<i>~D</i>" i)))))))
    (is-equal "<script>a</script><i>0</i><i>1</i><i>2</i>c"
              (inner-html (document-body document))))
  (let ((div (make-element (make-document) "div")))
    (is-equal "<p>a</p><p>b</p>"
              (inner-html (parse-html-fragment "<p>a<p>b" div)))))

(deftest declarative-shadow-roots
  (flet ((shadow-of (element) (getf (node-plist element) :shadow-root)))
    (let* ((document (parse-html "<div id=h><template shadowrootmode=open><p>in</p><slot></slot></template><b>light</b></div><span id=c><template shadowrootmode=CLOSED>x</template></span><div id=n><template shadowrootmode=bad>t</template></div>"))
           (host (get-element-by-id document "h"))
           (root (shadow-of host)))
      ;; the template is not inserted; its contents are the shadow root
      (is-equal "<b>light</b>" (inner-html host))
      (is (document-fragment-p root))
      (is (eq host (document-fragment-host root)))
      (is-equal "open" (getf (node-plist root) :shadow-mode))
      (is-equal "<p>in</p><slot></slot>" (inner-html root))
      (is-equal "closed" (getf (node-plist (shadow-of (get-element-by-id document "c"))) :shadow-mode))
      ;; an invalid mode makes an ordinary template
      (let ((n (get-element-by-id document "n")))
        (is (null (shadow-of n)))
        (is-equal "<template shadowrootmode=\"bad\">t</template>" (inner-html n))))
    ;; a second declarative shadow root, and elements that cannot be hosts,
    ;; make ordinary templates
    (let* ((document (parse-html "<div id=h><template shadowrootmode=open>a</template><template shadowrootmode=open>b</template></div><a id=a><template shadowrootmode=open>c</template></a>"))
           (host (get-element-by-id document "h")))
      (is-equal "a" (text-content (shadow-of host)))
      (is-equal "<template shadowrootmode=\"open\">b</template>" (inner-html host))
      (is (null (shadow-of (get-element-by-id document "a")))))
    ;; custom elements can be hosts; nested shadow roots
    (let* ((document (parse-html "<x-a id=x><template shadowrootmode=open><x-b id=y><template shadowrootmode=open><i>deep</i></template></x-b></template></x-a>"))
           (outer (shadow-of (get-element-by-id document "x")))
           (inner-host (node-first-child outer)))
      (is-equal "" (inner-html inner-host))
      (is-equal "<i>deep</i>" (inner-html (shadow-of inner-host))))
    ;; fragment parsing (innerHTML) and documents with SHADOW-ROOTS nil do
    ;; not make shadow roots
    (let ((div (make-element (make-document) "div")))
      (is-equal "<div><template shadowrootmode=\"open\">x</template></div>"
                (inner-html (parse-html-fragment "<div><template shadowrootmode=open>x</template></div>" div))))
    (is (null (shadow-of (node-first-child
                       (document-body (parse-html "<div><template shadowrootmode=open>x</template></div>"
                                                  :shadow-roots nil))))))))
