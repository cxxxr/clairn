;;;; Pages whose scripts run: the host interface that clairn/script asks
;;;; (layout, navigation, the network), and keeping style, layout and paint
;;;; up to date when scripts change the document.
;;;;
;;;; Scripts only mark the page dirty (PAGE-SHEETS-DIRTY, -STYLE-DIRTY,
;;;; -LAYOUT-DIRTY).  PAGE-FLUSH brings it up to date: before a
;;;; layout-dependent API answers, and before painting.

(defpackage :clairn/browser/scripting
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:*base-url-cache* #:*document-referrer* #:*image-cache*
                #:*log-fetches* #:*page-context* #:*svg-css-engine* #:*trace-partial-layout*
                #:cached-image #:collect-stylesheets #:controlled-response #:cors-request-mode
                #:document-base-url
                #:document-site-for-cookies #:download-response #:download-response-filename
                #:download-response-response #:element-image-url #:ensure-animation-hook
                #:no-content-response
                #:fetch-image #:fetch-resource #:finish-page #:frame-page-laid-out #:layout-page
                #:load-images #:load-page #:load-page-with-scripts #:load-static-frames #:make-page
                #:note-client-window #:note-scroll-anchor #:note-scroll-timelines #:page-boxes
                #:page-data #:page-document #:page-engine #:page-flush #:page-flushing #:page-height
                #:page-hooks #:page-image #:page-layout-dirty #:page-loop #:page-paint-dirty
                #:page-scroll-x #:page-scroll-y #:page-sheets-dirty #:page-style-dirty #:page-url
                #:page-width #:page-window #:resolve-url #:response-document-text
                #:response-mime-type #:restore-scriptless-form-state #:restyle-page
                #:schedule-animation-tick #:timeline-progress #:with-cv-selection
                #:xml-response-text)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/layout)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/window)
  (:import-from :clairn/stages)
  (:import-from :clairn/url)
  (:export #:*frame-restore* #:*initial-about-blank* #:*load-history-position* #:*restore-form-state* #:animation-tick-due-p
           #:attach-scriptless-window #:frame-page #:load-page-settled
           #:note-content-visibility-change #:note-layout-dirty #:note-time #:page-dirty-p
           #:page-element-rect #:page-errors #:page-eval #:page-invalidate #:page-timings
           #:request-redraw #:reveal-element #:run-page-loop #:scroll-frame-page #:tick-animations)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; svg-geometry.lisp (which import them from here).
  (:export #:svg-element-bbox #:svg-root-content-size))
(in-package :clairn/browser/scripting)

(defvar *script-log* t "When true, alerts are written to *ERROR-OUTPUT*.")

(defun page-hook (page name)
  (getf (page-hooks page) name))

(defun request-redraw (page)
  (let ((hook (page-hook page :redraw)))
    (when hook (funcall hook))))

(defun page-dirty-p (page)
  (or (page-sheets-dirty page) (page-style-dirty page) (page-layout-dirty page)
      (page-paint-dirty page) (getf (page-data page) :restyle-roots)))

;;; ---- which styles to compute again
;;;
;;; A change of the tree, of an attribute or of a state makes only a
;;; subtree dirty (its root is kept under :RESTYLE-ROOTS); PAGE-STYLE-DIRTY
;;; means the whole document.

(defvar *incremental-restyle* t
  "When true, only the subtrees that changed get their styles computed again.")

(defparameter *restyle-roots-limit* 400
  "With more subtrees to restyle than this, the whole document is restyled.")

(defvar *verify-incremental-restyle* nil
  "Debugging: after an incremental restyle, do the full one too and report differences.")

;;; ---- :has()
;;;
;;; A selector with :has() makes the style of an element (its anchor)
;;; depend on the elements after it (its descendants, or its later
;;; siblings).  Each :has() of the sheets is kept as a HAS-USE: what its
;;; argument looks at, and the simple selectors of the compound it is in.
;;; A change that no argument looks at changes no :has(); after another,
;;; the ancestors (and the siblings before them) that may be an anchor of
;;; the :has() get their styles computed again.  When the anchors cannot be
;;; told (a :has() inside another pseudo-class, or in a compound without a
;;; name), it is the whole document.

(defstruct (has-use (:constructor make-has-use ()))
  ;; the names that the argument looks at
  (classes '()) (ids '()) (attributes '()) (tags '())
  ;; the argument has a compound without a name (e.g. :not(:empty)), or
  ;; looks at the position among the siblings (:empty, :nth-child(), + or ~)
  (anywhere nil) (structural nil)
  ;; it looks at states (:hover, :checked...), at attributes through pseudo-classes
  (state nil) (attribute-state nil)
  ;; it starts with + or ~: the anchor is a sibling before
  (sibling nil)
  ;; the anchor's compound: (tag classes id attributes), or :UNKNOWN
  (anchor :unknown))

(defparameter *structural-pseudo-classes*
  '("empty" "first-child" "last-child" "only-child" "nth-child" "nth-last-child"
    "first-of-type" "last-of-type" "only-of-type" "nth-of-type" "nth-last-of-type"))

(defparameter *logical-pseudo-classes* '("not" "is" "where" "matches" "any" "-webkit-any"))

(defparameter *pure-state-pseudo-classes*
  '("hover" "focus" "focus-visible" "focus-within" "active")
  "The pseudo-classes that look at no attribute.")

(defun has-note-pseudo-class (use name)
  (cond ((member name *structural-pseudo-classes* :test #'string=)
         (setf (has-use-structural use) t))
        ((member name *logical-pseudo-classes* :test #'string=))
        ((member name *pure-state-pseudo-classes* :test #'string=)
         (setf (has-use-state use) t))
        (t (setf (has-use-state use) t (has-use-attribute-state use) t))))

(defun has-opener-p (token)
  (or (eql token #\() (and (consp token) (eq (car token) :function))))

(defun has-ident (token)
  (and (consp token) (eq (car token) :ident) (cdr token)))

(defun has-hash-p (token)
  (and (consp token) (member (car token) '(:hash :id))))

(defun has-compound-end-p (token)
  (or (eq token :ws) (member token '(#\> #\+ #\~ #\, #\{ #\} #\;))))

(defun has-attribute-name (tokens i)
  "The name of the attribute selector whose [ is at I in TOKENS, or NIL."
  (let ((k (1+ i)) (n (length tokens)))
    (when (and (< k n) (eq (svref tokens k) :ws)) (incf k))
    (let ((name (and (< k n) (has-ident (svref tokens k)))))
      (and name (ascii-downcase name)))))

(defun parse-has-argument (use tokens start)
  "Note in USE what the argument of the :has( before START looks at.  The
index after its ), or NIL when it is not closed."
  (let ((n (length tokens)) (depth 1) (bracket nil)
        (relative-start t) (compound-empty t) (compound-key nil))
    (flet ((end-compound ()
             (when (and (not compound-empty) (not compound-key))
               (setf (has-use-anywhere use) t))
             (setf compound-empty t compound-key nil))
           (part (key)
             (when (= depth 1)
               (setf compound-empty nil)
               (when key (setf compound-key t)))))
      (loop for j from start below n
            do (let ((token (svref tokens j))
                     (previous (svref tokens (1- j))))
                 (cond
                   (bracket (when (eql token #\]) (setf bracket nil)))
                   ((has-opener-p token)
                    (when (and (consp token) (eql previous #\:))
                      (has-note-pseudo-class use (ascii-downcase (cdr token))))
                    (part nil)
                    (incf depth))
                   ((eql token #\))
                    (decf depth)
                    (when (zerop depth)
                      (end-compound)
                      (return-from parse-has-argument (1+ j))))
                   ((eql token #\[)
                    (let ((name (has-attribute-name tokens j)))
                      (when name (push name (has-use-attributes use))))
                    (part t)
                    (setf bracket t))
                   ((has-hash-p token)
                    (push (cdr token) (has-use-ids use))
                    (part t))
                   ((has-ident token)
                    (cond ((eql previous #\.)
                           (push (cdr token) (has-use-classes use))
                           (part t))
                          ((eql previous #\:)
                           (has-note-pseudo-class use (ascii-downcase (cdr token)))
                           (part nil))
                          (t
                           ;; a type selector (or a word in :nth-child(): one more name)
                           (push (ascii-downcase (cdr token)) (has-use-tags use))
                           (part t))))
                   ((/= depth 1))
                   ((or (eql token #\+) (eql token #\~))
                    (end-compound)
                    (if relative-start
                        (setf (has-use-sibling use) t)
                        (setf (has-use-structural use) t)))
                   ((eql token #\>) (end-compound))
                   ((eq token :ws) (unless compound-empty (end-compound)))
                   ((eql token #\,) (end-compound) (setf relative-start t))
                   ((member token '(#\: #\.)))
                   (t (part nil)))
                 (unless (or (eq token :ws) (eql token #\,) (/= depth 1))
                   (setf relative-start nil))))
      nil)))

(defun has-close (tokens i)
  "The index of the ) that closes the opener at I in TOKENS, or NIL."
  (let ((depth 0))
    (loop for k from i below (length tokens)
          do (let ((token (svref tokens k)))
               (cond ((has-opener-p token) (incf depth))
                     ((eql token #\))
                      (decf depth)
                      (when (zerop depth) (return k))))))))

(defun has-compound-start (tokens start end)
  "The start of the last compound of TOKENS from START below END."
  (let ((depth 0))
    (loop for k downfrom (1- end) to start
          do (let ((token (svref tokens k)))
               (cond ((eql token #\)) (incf depth))
                     ((has-opener-p token) (decf depth))
                     ((and (zerop depth) (has-compound-end-p token))
                      (return-from has-compound-start (1+ k))))))
    start))

(defun parse-has-anchor (tokens start end)
  "The (tag classes id attributes) of the compound of TOKENS from START
below END, or :UNKNOWN when it has none of them.  (Those in :is() and
:where() of one selector count: those of its last compound.)"
  (let ((tag nil) (classes '()) (id nil) (attributes '()) (i start))
    (loop while (< i end)
          do (let ((token (svref tokens i))
                   (previous (and (> i start) (svref tokens (1- i)))))
               (cond ((has-opener-p token)
                      (let ((close (or (has-close tokens i) end)))
                        (when (and (consp token) (eql previous #\:)
                                   (member (ascii-downcase (cdr token))
                                           '("is" "where" "matches" "any" "-webkit-any")
                                           :test #'string=)
                                   (not (find #\, tokens :start (1+ i) :end close)))
                          (let ((inner (parse-has-anchor
                                        tokens (has-compound-start tokens (1+ i) close) close)))
                            (unless (eq inner :unknown)
                              (destructuring-bind (tag-1 classes-1 id-1 attributes-1) inner
                                (setf tag (or tag tag-1) id (or id id-1)
                                      classes (append classes-1 classes)
                                      attributes (append attributes-1 attributes))))))
                        (setf i close)))
                     ((eql token #\[)
                      (let ((name (has-attribute-name tokens i)))
                        (when name (push name attributes)))
                      (setf i (or (position #\] tokens :start i :end end) end)))
                     ((has-hash-p token) (setf id (cdr token)))
                     ((has-ident token)
                      (cond ((eql previous #\.) (push (cdr token) classes))
                            ((= i start) (setf tag (ascii-downcase (cdr token))))))))
             (incf i))
    (if (or tag classes id attributes)
        (list tag classes id attributes)
        :unknown)))

(defun pseudo-class-anchor (tokens i)
  "The (tag classes id attributes) of the compound around the pseudo-class
at I in TOKENS (as the anchor of a :has()), or :UNKNOWN."
  (let ((from i) (to (1+ i)) (n (length tokens)) (depth 0))
    (loop for k downfrom (1- i) to 0
          do (let ((token (svref tokens k)))
               (cond ((eql token #\)) (incf depth))
                     ((has-opener-p token)
                      (when (zerop depth) (return))
                      (decf depth))
                     ((and (zerop depth) (has-compound-end-p token)) (return))))
             (setf from k))
    (setf depth 0)
    (loop while (< to n)
          do (let ((token (svref tokens to)))
               (cond ((has-opener-p token) (incf depth))
                     ((eql token #\)) (when (zerop depth) (return)) (decf depth))
                     ((and (zerop depth) (has-compound-end-p token)) (return))))
             (incf to))
    (parse-has-anchor tokens from to)))

(defun state-pseudo-class-anchors (tokens i)
  "The compounds (as anchors: see PARSE-HAS-ANCHOR) that an element must
match for the pseudo-class at I in TOKENS, in a compound above the subject
of a selector, to count: a list of them (an :is() or :where() of several
selectors that is all the rest of the compound gives one per selector), or
:UNKNOWN."
  (let ((from i) (to (1+ i)) (n (length tokens)) (depth 0))
    (loop for k downfrom (1- i) to 0
          do (let ((token (svref tokens k)))
               (cond ((eql token #\)) (incf depth))
                     ((has-opener-p token)
                      (when (zerop depth) (return))
                      (decf depth))
                     ((and (zerop depth) (has-compound-end-p token)) (return))))
             (setf from k))
    (setf depth 0)
    (loop while (< to n)
          do (let ((token (svref tokens to)))
               (cond ((has-opener-p token) (incf depth))
                     ((eql token #\)) (when (zerop depth) (return)) (decf depth))
                     ((and (zerop depth) (has-compound-end-p token)) (return))))
             (incf to))
    (let ((open (position #\[ tokens :start from :end to))
          (close (position #\] tokens :start from :end to)))
      ;; (white space in an attribute selector cut the compound)
      (when (and close (or (null open) (< close open)))
        (return-from state-pseudo-class-anchors :unknown)))
    (let ((anchor (parse-has-anchor tokens from to)))
      (unless (eq anchor :unknown)
        (return-from state-pseudo-class-anchors (list anchor))))
    ;; :is(a, b):hover: one of a and b
    (let ((k from) (found nil))
      (loop while (< k to)
            do (let ((token (svref tokens k)))
                 (cond ((and (has-opener-p token) (consp token)
                             (> k from) (eql (svref tokens (1- k)) #\:)
                             (member (ascii-downcase (cdr token))
                                     '("is" "where" "matches" "any" "-webkit-any")
                                     :test #'string=))
                        (when found (return-from state-pseudo-class-anchors :unknown))
                        (let ((close (or (has-close tokens k) to))
                              (start (1+ k)))
                          (setf found '())
                          (loop
                            (let ((comma (let ((d 0))
                                           (loop for j from start below close
                                                 do (let ((x (svref tokens j)))
                                                      (cond ((has-opener-p x) (incf d))
                                                            ((eql x #\)) (decf d))
                                                            ((and (zerop d) (eql x #\,))
                                                             (return j))))))))
                              (let ((anchor (parse-has-anchor
                                             tokens
                                             (has-compound-start tokens start (or comma close))
                                             (or comma close))))
                                (when (eq anchor :unknown)
                                  (return-from state-pseudo-class-anchors :unknown))
                                (push anchor found))
                              (if comma (setf start (1+ comma)) (return))))
                          (setf k close)))
                       ((has-opener-p token) (setf k (or (has-close tokens k) to)))))
               (incf k))
      (or found :unknown))))

(defun parse-has-use (tokens i)
  "The HAS-USE of the :has( at I in TOKENS; NIL when it is not in a
selector (selector() of @supports) or is not closed."
  (let* ((use (make-has-use))
         (end (parse-has-argument use tokens (1+ i)))
         (n (length tokens)))
    (when end
      ;; the anchor: the compound around ":has(...)"; or, when that has no
      ;; name and is all the argument of :not(), :is() or :where(), the one
      ;; around that
      (let ((at i))
        (loop
          (let ((from at) (to end) (opener nil))
            (let ((depth 0))
              (loop for k downfrom (1- at) to 0
                    do (let ((token (svref tokens k)))
                         (cond ((eql token #\)) (incf depth))
                               ((has-opener-p token)
                                (when (zerop depth) (setf opener k) (return))
                                (decf depth))
                               ((and (zerop depth) (has-compound-end-p token)) (return))))
                       (setf from k)))
            (let ((depth 0))
              (loop while (< to n)
                    do (let ((token (svref tokens to)))
                         (cond ((has-opener-p token) (incf depth))
                               ((eql token #\)) (when (zerop depth) (return)) (decf depth))
                               ((and (zerop depth) (has-compound-end-p token)) (return))))
                       (incf to)))
            ;; (the ":" before "has(" ends nothing: it is in the range)
            (let ((anchor (parse-has-anchor tokens from to))
                  (function (and opener (consp (svref tokens opener))
                                 (ascii-downcase (cdr (svref tokens opener))))))
              (cond ((not (eq anchor :unknown))
                     (setf (has-use-anchor use) anchor)
                     (return))
                    ((equal function "selector") ; (@supports selector(:has(...)))
                     (return-from parse-has-use nil))
                    ((and (member function '("not" "is" "where" "matches") :test #'equal)
                          (= from (1+ opener)) (< to n) (eql (svref tokens to) #\)))
                     (setf at opener end (1+ to)))
                    (t (return)))))))
      use)))

(defun has-index (uses)
  "The HAS-USEs whose argument looks at a name, by the name: a vector of
four EQUAL hash tables (classes, ids, attributes, tags)."
  (let ((index (vector (make-hash-table :test 'equal) (make-hash-table :test 'equal)
                       (make-hash-table :test 'equal) (make-hash-table :test 'equal))))
    (dolist (use uses)
      (loop for names in (list (has-use-classes use) (has-use-ids use)
                               (has-use-attributes use) (has-use-tags use))
            for table across index
            do (dolist (name names) (pushnew use (gethash name table)))))
    index))

(defun sheet-cached (sheet key compute)
  "What COMPUTE (a function of the tokens of SHEET) returns, kept in SHEET
under KEY while its tokens are the same (a sheet that comes again, as most
do when one of the page's sheets changes, is not looked at again)."
  (let ((tokens (clairn/css:stylesheet-tokens sheet))
        (entry (getf (clairn/css:stylesheet-data sheet) key)))
    (if (and entry (eq (car entry) tokens))
        (cdr entry)
        (let ((value (funcall compute tokens)))
          (setf (getf (clairn/css:stylesheet-data sheet) key) (cons tokens value))
          value))))

(defun tokens-features (tokens)
  "What the selectors of the sheet TOKENS use: (uses siblings focus-within),
USES and the anchors of FOCUS-WITHIN (or T) last first (see SHEET-FEATURES)."
  (let ((uses '()) (siblings nil) (focus-within nil)
        ;; the functions and parentheses open: a + or ~ in one that
        ;; takes no selectors (calc(), ...) is not a combinator
        (open '()))
    (loop for i from 0 below (length tokens)
          do (let ((token (svref tokens i)))
               (cond ((eql token #\() (push nil open))
                     ((eql token #\)) (pop open))
                     ((and (consp token) (eq (car token) :function))
                      (push (member (ascii-downcase (cdr token))
                                    '("is" "where" "not" "has" "matches" "any"
                                      "-webkit-any" "host" "host-context" "slotted"
                                      "nth-child" "nth-last-child")
                                    :test #'string=)
                            open)))
               (cond ((and (or (eql token #\+) (eql token #\~))
                           (or (null open) (first open)))
                      (setf siblings t))
                     ((consp token)
                      (cond ((and (eq (car token) :function) (equal (cdr token) "has"))
                             (let ((use (parse-has-use tokens i)))
                               (when use (push use uses))))
                            ((and (eq (car token) :ident)
                                  (equal (cdr token) "focus-within"))
                             ;; (the compound it is in: the elements
                             ;; whose state counts)
                             (unless (eq focus-within t)
                               (let ((anchor (pseudo-class-anchor tokens i)))
                                 (if (eq anchor :unknown)
                                     (setf focus-within t)
                                     (push anchor focus-within))))))))))
    (list uses siblings focus-within)))

(defun sheet-features (page)
  "What the selectors of PAGE's sheets use, as a plist: :has (the HAS-USEs
and their index: (uses . index)), :siblings, :focus-within."
  (or (getf (page-data page) :sheet-features)
      (let ((uses '()) (siblings nil) (focus-within nil))
        (dolist (sheet (clairn/css:engine-all-sheets (page-engine page)))
          (destructuring-bind (sheet-uses sheet-siblings sheet-focus-within)
              (sheet-cached sheet :features #'tokens-features)
            (setf uses (append sheet-uses uses))
            (when sheet-siblings (setf siblings t))
            (setf focus-within (if (or (eq focus-within t) (eq sheet-focus-within t))
                                   t
                                   (append sheet-focus-within focus-within)))))
        (setf (getf (page-data page) :sheet-features)
              (list :known t :has (and uses (cons uses (has-index uses)))
                    :siblings siblings :focus-within focus-within)))))

;;; ---- what the selectors look at above their subject
;;;
;;; A change of an element (a class, an attribute, a state) can change the
;;; rules that its descendants match only if a selector looks at it in a
;;; compound that is not the last one (.open .item, [aria-expanded] > ul),
;;; or in a selector inside :is() ... of the last one (.item:is(.open *)).
;;; CONTEXT-FEATURES collects the classes, ids, attributes and pseudo-classes
;;; of those places, from the tokens of the sheets (conservatively: all of
;;; the preludes of nested rules and of the rules around them).

(defstruct (context-features (:conc-name cf-))
  (classes (make-hash-table :test 'equal))
  (ids (make-hash-table :test 'equal))
  (attributes (make-hash-table :test 'equal))
  (pseudos (make-hash-table :test 'equal))
  ;; pseudo-class -> the anchors of the compounds it is in (see
  ;; STATE-PSEUDO-CLASS-ANCHORS), or :UNKNOWN
  (state-anchors (make-hash-table :test 'equal)))

(defun forget-sheet-features (page)
  "The style sheets of PAGE (or their rules) changed: what was read from
their selectors is read again."
  (remf (page-data page) :selector-attributes)
  (remf (page-data page) :sheet-features)
  (remf (page-data page) :context-features))

(defun context-features (page)
  "The CONTEXT-FEATURES of the sheets of PAGE (made when first needed after
the sheets changed)."
  (or (getf (page-data page) :context-features)
      (setf (getf (page-data page) :context-features)
            (let ((cf (make-context-features)))
              (dolist (sheet (clairn/css:engine-all-sheets (page-engine page)))
                (context-features-of-tokens cf (clairn/css:stylesheet-tokens sheet)))
              cf))))

(defun cf-add-range (cf tokens start end)
  "Add the classes, ids, attributes and pseudo-classes of the tokens START
to END to CF."
  (loop for i from start below end
        do (let ((token (svref tokens i))
                 (next (and (< (1+ i) end) (svref tokens (1+ i)))))
             (cond ((and (eql token #\.) (consp next) (eq (car next) :ident))
                    (setf (gethash (cdr next) (cf-classes cf)) t
                          (gethash (ascii-downcase (cdr next)) (cf-classes cf)) t))
                   ((and (consp token) (member (car token) '(:id :hash)) (stringp (cdr token)))
                    (setf (gethash (cdr token) (cf-ids cf)) t
                          (gethash (ascii-downcase (cdr token)) (cf-ids cf)) t))
                   ((eql token #\[)
                    (when (eq next :ws)
                      (setf next (and (< (+ i 2) end) (svref tokens (+ i 2)))))
                    (when (and (consp next) (eq (car next) :ident))
                      (setf (gethash (ascii-downcase (cdr next)) (cf-attributes cf)) t)))
                   ((and (eql token #\:) (consp next) (member (car next) '(:ident :function))
                         (stringp (cdr next)))
                    (let ((name (ascii-downcase (cdr next))))
                      (setf (gethash name (cf-pseudos cf)) t)
                      (when (eq (car next) :ident)
                        (let ((anchors (state-pseudo-class-anchors tokens (1+ i)))
                              (old (gethash name (cf-state-anchors cf) '())))
                          (setf (gethash name (cf-state-anchors cf))
                                (if (or (eq anchors :unknown) (eq old :unknown))
                                    :unknown
                                    (append anchors old)))))))))))

(defun open-token-p (token)
  (or (eql token #\() (eql token #\[) (and (consp token) (eq (car token) :function))))

(defun close-token-p (token)
  (or (eql token #\)) (eql token #\])))

(defun combinator-token-p (token)
  (member token '(#\> #\+ #\~)))

(defun cf-add-selector (cf tokens start end)
  "Add to CF what the complex selector in the tokens START to END looks at
above its subject."
  ;; the compounds: split at the combinators and white space at depth 0
  (let ((last-start start) (depth 0) (pending nil))
    (flet ((new-compound (i)
             ;; the compound before is above the subject
             (cf-add-range cf tokens last-start i)
             (setf last-start i pending nil)))
      (loop for i from start below end
            do (let ((token (svref tokens i)))
                 (cond ((open-token-p token) (incf depth)
                        (when pending (new-compound i)))
                       ((close-token-p token) (decf depth))
                       ((and (zerop depth) (or (eq token :ws) (combinator-token-p token)))
                        (setf pending t))
                       ((and (zerop depth) pending)
                        (new-compound i))))))
    ;; the last compound: the selectors in its pseudo-classes that have
    ;; combinators (or :has()) look above (or below) it
    (let ((i last-start))
      (loop while (< i end)
            do (let ((token (svref tokens i)))
                 (if (and (consp token) (eq (car token) :function))
                     (let ((close (let ((d 1) (j (1+ i)))
                                    (loop while (and (< j end) (plusp d))
                                          do (let ((x (svref tokens j)))
                                               (cond ((open-token-p x) (incf d))
                                                     ((close-token-p x) (decf d))))
                                             (incf j))
                                    j)))
                       (when (or (equal (cdr token) "has")
                                 (loop for j from (1+ i) below close
                                       thereis (let ((x (svref tokens j)))
                                                 (or (combinator-token-p x)
                                                     (and (eq x :ws)
                                                          (< (1+ j) close)
                                                          (not (member (svref tokens (1+ j))
                                                                       '(#\, #\))))
                                                          (> j (1+ i))
                                                          (not (eql (svref tokens (1- j)) #\,)))))))
                         (cf-add-range cf tokens (1+ i) close))
                       (setf i close))
                     (incf i)))))))

(defun context-features-of-tokens (cf tokens)
  (let ((prelude-start 0)
        (stack '()))                    ; (kind start . end) of the blocks around
    (loop for i from 0 below (length tokens)
          do (let ((token (svref tokens i)))
               (cond ((eql token #\{)
                      (let* ((first (loop for j from prelude-start below i
                                          for x = (svref tokens j)
                                          unless (eq x :ws) return x))
                             (at (and (consp first) (eq (car first) :at))))
                        (unless at
                          (if (find :style stack :key #'car)
                              ;; a nested rule: all of it, and of the rules around
                              (progn
                                (cf-add-range cf tokens prelude-start i)
                                (dolist (b stack)
                                  (when (eq (car b) :style)
                                    (cf-add-range cf tokens (cadr b) (cddr b)))))
                              ;; the selectors, at the commas
                              (let ((part-start prelude-start) (depth 0))
                                (loop for j from prelude-start to i
                                      do (let ((x (if (< j i) (svref tokens j) #\,)))
                                           (cond ((open-token-p x) (incf depth))
                                                 ((close-token-p x) (decf depth))
                                                 ((and (zerop depth) (eql x #\,))
                                                  (cf-add-selector cf tokens part-start j)
                                                  (setf part-start (1+ j)))))))))
                        (push (list* (if at :at :style) prelude-start i) stack)
                        (setf prelude-start (1+ i))))
                     ((eql token #\})
                      (pop stack)
                      (setf prelude-start (1+ i)))
                     ((eql token #\;)
                      (setf prelude-start (1+ i))))))))

(defparameter *inherited-attribute-names* '("lang" "dir" "disabled" "slot" "xml:lang")
  "Attributes that the matching of the descendants looks at whatever the
selectors (:lang(), :dir(), :disabled, the slots).")

(defparameter *context-elements*
  '("html" "body" "table" "thead" "tbody" "tfoot" "tr" "col" "colgroup" "ol" "ul" "menu"
    "dir" "details" "select" "optgroup" "fieldset" "frameset" "map")
  "Elements whose attributes may count for their descendants beyond the
selectors (presentational hints of cells, list items, link colors ...).")

(defun state-detail-pseudo-classes (detail)
  "The pseudo-classes that the change of a state told by DETAIL (the third
argument of PAGE-INVALIDATE with :STATE) may make an element match or not;
NIL when DETAIL does not tell (any state)."
  (case detail
    (:hover '("hover"))
    (:active '("active"))
    (:focus '("focus" "focus-visible"))
    (:focus-within '("focus-within"))
    (:defined '("defined"))
    (t nil)))

(defparameter *non-state-pseudo-classes*
  '("first-child" "last-child" "only-child" "nth-child" "nth-last-child" "first-of-type"
    "last-of-type" "only-of-type" "nth-of-type" "nth-last-of-type" "empty" "root" "not"
    "is" "where" "matches" "-webkit-any" "-moz-any" "lang" "dir" "host" "scope"
    "before" "after" "marker" "placeholder" "selection" "first-line" "first-letter"
    "backdrop" "part" "slotted")
  "Pseudo-classes (and pseudo-elements) that no change of a state makes match.")

(defun context-change-p (page kind node detail old)
  "True when the change KIND of NODE (see PAGE-INVALIDATE) may change the
rules that descendants of NODE match (see CONTEXT-FEATURES)."
  (or (not (clairn/dom:element-p node))
      (not (eq (clairn/dom:element-namespace node) :html))
      ;; (their presentational hints do not look at the states that
      ;; STATE-DETAIL-PSEUDO-CLASSES tells)
      (and (member (clairn/dom:element-local-name node) *context-elements* :test #'string=)
           (not (and (eq kind :state) (state-detail-pseudo-classes detail))))
      (let ((cf (context-features page)))
        (ecase kind
          (:style (gethash "style" (cf-attributes cf)))
          (:state (let ((names (state-detail-pseudo-classes detail)))
                    (if names
                        ;; (the states that changed are known: only the
                        ;; pseudo-classes that match them, in compounds
                        ;; that NODE may match)
                        (some (lambda (name)
                                (let ((anchors (gethash name (cf-state-anchors cf) '())))
                                  (or (eq anchors :unknown)
                                      (some (lambda (anchor) (has-anchor-p anchor node))
                                            anchors))))
                              names)
                        (loop for name being the hash-keys of (cf-pseudos cf)
                              thereis (not (member name *non-state-pseudo-classes*
                                                   :test #'string=))))))
          (:attribute
           (let ((name (ascii-downcase detail)))
             (or (member name *inherited-attribute-names* :test #'string=)
                 (gethash name (cf-attributes cf))
                 (and (string= name "class")
                      (let ((new (clairn/dom:element-class-list node))
                            (old (and old (split-ascii-whitespace old))))
                        (or (some (lambda (c) (and (not (member c old :test #'string=))
                                                   (gethash c (cf-classes cf))))
                                  new)
                            (some (lambda (c) (and (not (member c new :test #'string=))
                                                   (gethash c (cf-classes cf))))
                                  old))))
                 (and (string= name "id")
                      (or (and old (gethash old (cf-ids cf)))
                          (let ((id (clairn/dom:element-id node)))
                            (and id (gethash id (cf-ids cf)))))))))))))

(defun has-lower (name)
  (declare (string name))
  (if (dotimes (i (length name) nil)
        (when (char<= #\A (char name i) #\Z) (return t)))
      (ascii-downcase name)
      name))

(defun has-subtree-uses (index root)
  "The HAS-USEs whose argument looks at a name of an element of the subtree of ROOT."
  (let ((found '())
        ;; (a table without entries is not looked in; a name or a list of
        ;; classes equal to that of the element before gives nothing new)
        (last-name nil) (last-classes :none))
    (flet ((add (name table)
             (dolist (use (gethash name (svref index table)))
               (pushnew use found)))
           (used (table) (plusp (hash-table-count (svref index table)))))
      (let ((names (used 3)) (classes (used 0)) (ids (used 1)) (attributes (used 2)))
        (flet ((element (e)
                 (when names
                   (let ((name (clairn/dom:element-local-name e)))
                     (unless (eq name last-name)
                       (setf last-name name)
                       (add (has-lower name) 3))))
                 (when classes
                   (let ((list (clairn/dom:element-class-list e)))
                     (unless (equal list last-classes)
                       (setf last-classes list)
                       (dolist (class list) (add class 0)))))
                 (when ids
                   (let ((id (clairn/dom:element-id e))) (when id (add id 1))))
                 (when attributes
                   (dolist (a (clairn/dom:element-attributes e))
                     (add (has-lower (clairn/dom:attr-name a)) 2)))))
          (when (clairn/dom:element-p root) (element root))
          (clairn/dom:do-descendants (d root)
            (when (clairn/dom:element-p d) (element d))))))
    found))

(defun has-touched (page has kind node detail old)
  "The HAS-USEs (of HAS, from SHEET-FEATURES) whose argument may match
otherwise after the change KIND of NODE (see PAGE-INVALIDATE)."
  (destructuring-bind (uses . index) has
    (case kind
      (:attribute
       (let* ((name (has-lower detail))
              (quirks (eq (clairn/dom:document-mode (page-document page)) :quirks))
              (changed-classes
                (and (string= name "class") (not quirks)
                     (let ((new (clairn/dom:element-class-list node))
                           (old (and old (split-ascii-whitespace old))))
                       (append (set-difference new old :test #'string=)
                               (set-difference old new :test #'string=)))))
              (ids (and (string= name "id") (not quirks)
                        (remove nil (list old (clairn/dom:element-id node))))))
         (remove-if-not
          (lambda (use)
            (or (has-use-attribute-state use)
                (member name (has-use-attributes use) :test #'string=)
                (cond ((string= name "class")
                       (and (has-use-classes use)
                            (or quirks
                                (intersection changed-classes (has-use-classes use)
                                              :test #'string=))))
                      ((string= name "id")
                       (and (has-use-ids use)
                            (or quirks
                                (intersection ids (has-use-ids use) :test #'string=)))))))
          uses)))
      (:state (remove-if-not #'has-use-state uses))
      (:tree
       (if (null detail)
           uses
           (union (remove-if-not (lambda (use) (or (has-use-anywhere use)
                                                   (has-use-structural use)))
                                 uses)
                  (has-subtree-uses index detail))))
      (t uses))))

(defun has-anchor-p (anchor element)
  "False when ELEMENT cannot match the compound ANCHOR (of a HAS-USE)."
  (destructuring-bind (tag classes id attributes) anchor
    (and (or (null tag) (ascii-equal tag (clairn/dom:element-local-name element)))
         (or (null id)
             (let ((own (clairn/dom:element-id element))) (and own (ascii-equal id own))))
         (let ((own (clairn/dom:element-class-list element)))
           (every (lambda (class) (member class own :test #'ascii-equal)) classes))
         (every (lambda (name)
                  (find name (clairn/dom:element-attributes element)
                        :key #'clairn/dom:attr-name :test #'ascii-equal))
                attributes))))

(defun has-anchors (page has kind node detail old)
  "The elements whose :has() may match otherwise after the change KIND of
NODE; :ALL when they cannot be told."
  (let ((touched (has-touched page has kind node detail old)))
    (cond ((null touched) '())
          ((some (lambda (use) (eq (has-use-anchor use) :unknown)) touched) :all)
          (t
           (let ((anchors (mapcar #'has-use-anchor touched))
                 (sibling (some #'has-use-sibling touched))
                 (found '()))
             (flet ((check (e)
                      (when (some (lambda (anchor) (has-anchor-p anchor e)) anchors)
                        (push e found))))
               ;; (NODE itself too: the parent of a child inserted or removed)
               (do ((e node (clairn/dom:node-parent e)))
                   ((not (clairn/dom:element-p e)))
                 (check e)
                 (when sibling
                   (do ((s (clairn/dom:previous-element-sibling e)
                           (clairn/dom:previous-element-sibling s)))
                       ((null s))
                     (check s)))))
             found)))))

(defun note-restyle-root (page kind node &optional detail old)
  "Remember that the styles under NODE may have changed; or make the whole
document dirty.  DETAIL and OLD: see PAGE-INVALIDATE."
  (let* ((document (page-document page))
         (features (and *incremental-restyle* (page-engine page) (sheet-features page)))
         ;; (a change of a style alone, of an animation or of the style
         ;; attribute, changes what no selector matches: only the styles
         ;; under the element, whatever :has() and the siblings do)
         (has (and features (not (eq kind :style)) (getf features :has)))
         (anchors (and has (has-anchors page has kind node detail old))))
    (flet ((root-of (node kind)
             (when (and (eq kind :tree) (clairn/dom:document-fragment-p node))
               ;; (the children of a shadow root: the styles under its host)
               (setf node (clairn/dom:document-fragment-host node)))
             (and features (not (eq anchors :all))
                  (clairn/dom:element-p node)
                  ;; (:focus-within: a change of the focus is seen by
                  ;; the ancestors; a change of the hover state is not)
                  (not (and (eq kind :state) (not (member detail '(:hover :focus-within :defined)))
                            (eq (getf features :focus-within) t)))
                  (if (and (not (member kind '(:tree :style))) (getf features :siblings))
                      ;; the siblings after it may depend on it
                      (let ((parent (clairn/dom:node-parent node)))
                        (cond ((clairn/dom:element-p parent) parent)
                              ((clairn/dom:document-fragment-p parent) node)
                              (t nil)))
                      node)))
           (note (root &optional propagate)
             ;; (when all the styles are to be computed again, the roots
             ;; are dropped at PAGE-FLUSH: they are not kept, as the lists
             ;; would only grow)
             (when (and root (not propagate) (not (page-style-dirty page)))
               (pushnew root (getf (page-data page) :restyle-full)))
             ;; (the parent of NODE, for the siblings after it: all of its
             ;; children are styled again, not only when its style changed)
             (when (and root propagate (not (eq root node)) (not (page-style-dirty page)))
               (pushnew root (getf (page-data page) :restyle-children)))
             (cond ((or (null root) (page-style-dirty page)
                        ;; (the root element: what only its own style sees
                        ;; is styled from it, see RESTYLE-ROOTS-1)
                        (and (eq root (clairn/dom:document-element document))
                             (not propagate))
                        (>= (length (getf (page-data page) :restyle-roots))
                            *restyle-roots-limit*))
                    ;; (only styles are to be computed again: see PAGE-FLUSH)
                    (unless (page-style-dirty page)
                      (setf (getf (page-data page) :style-dirty-by-roots) t))
                    (setf (page-style-dirty page) t))
                   (t (pushnew root (getf (page-data page) :restyle-roots))))))
      (unless (or (and (eq kind :tree) features (not (eq anchors :all))
                       (child-change-restyle page node detail))
                  ;; (:focus-within of an element that no rule with
                  ;; :focus-within can be about)
                  (and features (eq kind :state) (eq detail :focus-within)
                       (listp (getf features :focus-within))
                       (clairn/dom:element-p node)
                       (notany (lambda (anchor) (has-anchor-p anchor node))
                               (getf features :focus-within))))
        (note (root-of node kind)
              (and features (member kind '(:attribute :state :style))
                   (not (context-change-p page kind node detail old)))))
      (when (listp anchors)
        (dolist (anchor anchors)
          ;; (the anchor's style, and those of the siblings after it)
          (note (root-of anchor :attribute)))))))

(defun child-change-restyle (page parent child)
  "When CHILD was inserted in (or removed from) the element PARENT, only
CHILD's subtree needs styles when no selector looked at the siblings of
PARENT's children or at whether it is empty (CLAIRN/CSS:CHILDREN-STRUCTURAL-P);
when one did, but for the children only (not :CONTEXT), the
children of PARENT too (STYLE-SUBTREE with :PROPAGATE).  Note them (CHILD
not when it went), and return true.  Otherwise false: the subtree of PARENT
is to be styled again."
  (let ((structural (and (clairn/dom:element-p parent)
                         (clairn/css:children-structural-p parent))))
    (when (and child
               (clairn/dom:element-p parent)
               (not (eq structural :context))
               (not (page-style-dirty page))
               (< (length (getf (page-data page) :restyle-roots)) *restyle-roots-limit*)
               ;; (the children of details are in its ::details-content slot
               ;; but its first summary; those of a shadow host are in slots)
               (not (and (eq (clairn/dom:element-namespace parent) :html)
                         (string= (clairn/dom:element-local-name parent) "details")))
               (not (getf (clairn/dom:node-plist parent) :shadow-root)))
      (when structural
        (pushnew parent (getf (page-data page) :restyle-roots))
        (pushnew parent (getf (page-data page) :restyle-children)))
      (when (and (clairn/dom:element-p child) (eq (clairn/dom:node-parent child) parent))
        (pushnew child (getf (page-data page) :restyle-roots))
        (pushnew child (getf (page-data page) :restyle-full)))
      t)))

(defun restyle-roots (page)
  "Compute again the styles under the recorded roots.  True when a style changed."
  (clairn/stages:with-stage (:style)
    (restyle-roots-1 page)))

(defun restyle-roots-1 (page)
  (let ((roots (getf (page-data page) :restyle-roots))
        (set (make-hash-table :test 'eq))       ; the roots whose whole subtree is styled
        (full (getf (page-data page) :restyle-full))
        (children (getf (page-data page) :restyle-children))
        (document (page-document page))
        (changed nil))
    (setf (getf (page-data page) :restyle-roots) nil
          (getf (page-data page) :restyle-full) nil
          (getf (page-data page) :restyle-children) nil)
    (flet ((in-document-p (node)
             (loop
               (let ((root (clairn/dom:node-root node)))
                 (cond ((eq root document) (return t))
                       ((and (clairn/dom:document-fragment-p root)
                             (clairn/dom:document-fragment-host root))
                        (setf node (clairn/dom:document-fragment-host root)))
                       (t (return nil))))))
           (inside-other-p (node)
             (do ((p (clairn/dom:node-parent node) (clairn/dom:node-parent p)))
                 ((null p) nil)
               (when (gethash p set) (return t)))))
      (dolist (root full)
        (setf (gethash root set) t))
      ;; (a root inside another whose descendants are styled only when
      ;; their parent's style changed is styled on its own)
      (dolist (root roots)
        (when (and (in-document-p root) (not (inside-other-p root)))
          (when (clairn/css:style-subtree (page-engine page) root
                                          :propagate (cond ((gethash root set) nil)
                                                           ((member root children) t)
                                                           ;; (a change that only its
                                                           ;; own style sees)
                                                           (t :self)))
            (setf changed t)))))
    (when *verify-incremental-restyle*
      (let ((before '()))
        (clairn/dom:do-descendants (d document)
          (when (clairn/dom:element-p d)
            (push (cons d (clairn/dom:element-style d)) before)))
        (restyle-page page)
        ;; (an element inside display: none may keep a style that
        ;; getComputedStyle computed for it; the full restyle drops it: no difference)
        (let ((different (remove-if (lambda (cell)
                                      (or (null (clairn/dom:element-style (car cell)))
                                          (equalp (cdr cell)
                                                  (clairn/dom:element-style (car cell)))))
                                    before)))
          (format *error-output* "~&; incremental restyle of ~D roots: ~:[same as the full one~;~:*~D elements DIFFER, e.g. ~A~]~@[ in the properties ~A~]~%"
                  (length roots) (and different (length different))
                  (car (first different))
                  (and different
                       (let ((old (cdr (first different)))
                             (new (clairn/dom:element-style (car (first different)))))
                         (if (and old new)
                             (loop for i from 0 below (length old)
                                   unless (equalp (svref old i) (svref new i))
                                     collect (let ((p (svref clairn/css:*props* i)))
                                               (if p (clairn/css:prop-name p) i)))
                             (list (if old "style lost" "style gained"))))))
          (when different (setf changed t)))))
    changed))

(defvar *trace-invalidate* nil
  "When true, each invalidation that makes a clean page dirty is written to *ERROR-OUTPUT*.")

(defparameter *rendered-attributes*
  '("class" "id" "style" "hidden" "align" "valign" "bgcolor" "background" "border"
    "bordercolor" "cellpadding" "cellspacing" "color" "cols" "rows" "colspan" "rowspan" "dir"
    "face" "height" "width" "hspace" "vspace" "lang" "nowrap" "size" "span" "start" "type"
    "value" "wrap" "open" "src" "srcset" "sizes" "href" "disabled" "checked" "selected"
    "readonly" "required" "placeholder" "multiple" "media" "rel" "alt" "label" "text" "link"
    "vlink" "alink" "marginwidth" "marginheight" "frame" "rules" "clear" "compact" "noshade"
    "popover" "inert" "contenteditable" "poster" "controls" "data" "name" "for")
  "The attributes that change how an HTML element is shown, whatever the style sheets say.")

(defun tokens-selector-attributes (tokens)
  "The names of the attributes that the sheet TOKENS look at (see SELECTOR-ATTRIBUTES)."
  (let ((names '()))
    (loop for i from 0 below (1- (length tokens))
          do (let ((token (svref tokens i)))
               (when (or (eql token #\[)
                         (and (consp token) (eq (car token) :function)
                              (equal (cdr token) "attr")))
                 (let ((next (svref tokens (1+ i))))
                   (when (eq next :ws)
                     (setf next (and (< (+ i 2) (length tokens)) (svref tokens (+ i 2)))))
                   (when (and (consp next) (eq (car next) :ident))
                     (push (ascii-downcase (cdr next)) names))))))
    names))

(defun selector-attributes (page)
  "The names of the attributes that the style sheets of PAGE look at
(attribute selectors and attr()): a hash table, made again when the sheets change."
  (or (getf (page-data page) :selector-attributes)
      (let ((table (make-hash-table :test 'equal)))
        (dolist (sheet (clairn/css:engine-all-sheets (page-engine page)))
          (dolist (name (sheet-cached sheet :selector-attributes #'tokens-selector-attributes))
            (setf (gethash name table) t)))
        (setf (getf (page-data page) :selector-attributes) table))))

(defun attribute-rendered-p (page element name)
  "False when a change of the attribute NAME of ELEMENT cannot change what is shown."
  (or (not (eq (clairn/dom:element-namespace element) :html))
      (member name *rendered-attributes* :test #'string=)
      (gethash name (selector-attributes page))))

(defun part-layout-pending-p (page)
  "True when PAGE is to be laid out again around some nodes only (see
NOTE-LAYOUT-DIRTY), its boxes laid out for its size."
  (and (page-layout-dirty page)
       (listp (getf (page-data page) :layout-dirty-nodes))
       (page-boxes page)
       (equal (getf (page-data page) :laid-out-size)
              (cons (page-width page) (page-height page)))))

(defun note-layout-dirty (page &optional node (why :unknown) (image-node node))
  "PAGE is to be laid out again: only around NODE (a node whose text or
children changed, see CLAIRN/LAYOUT:RELAYOUT-PARTS) when it is given and
what changed before was such nodes too, else the whole document (WHY, for
*TRACE-PARTIAL-LAYOUT*).  IMAGE-NODE: the node under which images may have
come, or (:ONLY . ELEMENT) for an element alone (see LOAD-IMAGES), NIL for
none."
  (when (and (null node) *trace-partial-layout* (page-boxes page)
             (listp (getf (page-data page) :layout-dirty-nodes)))
    (format *error-output* "~&; whole layout to come: ~(~A~)~%" why))
  (let ((nodes (getf (page-data page) :layout-dirty-nodes)))
    (when (or (not (page-layout-dirty page)) (null nodes))
      (remf (page-data page) :image-dirty-nodes))
    (when (and node image-node)
      (push image-node (getf (page-data page) :image-dirty-nodes)))
    (setf (getf (page-data page) :layout-dirty-nodes)
          (cond ((null node) :all)
                ((or (not (page-layout-dirty page)) (null nodes))
                 (remf (page-data page) :layout-dirty-table)
                 (list node))
                ((listp nodes) (adjoin-dirty-node page node nodes))
                (t :all))))
  (setf (page-layout-dirty page) t))

(defun adjoin-dirty-node (page node nodes)
  "NODES (the nodes to lay out again around) with NODE: a table of them is
kept once they are many (a change of many nodes is noted in a time linear
in their number)."
  (let ((table (getf (page-data page) :layout-dirty-table)))
    (cond (table
           (if (gethash node table)
               nodes
               (progn (setf (gethash node table) t) (cons node nodes))))
          ((member node nodes :test #'eq) nodes)
          (t (let ((nodes (cons node nodes)))
               (when (nthcdr 16 nodes)
                 (let ((table (make-hash-table :test 'eq)))
                   (dolist (n nodes) (setf (gethash n table) t))
                   (setf (getf (page-data page) :layout-dirty-table) table)))
               nodes)))))

(defun page-invalidate (page kind node &optional detail old)
  "The page changed (see the invalidate of CLAIRN/SCRIPT:HOST): note what is to be done again."
  (when (and (eq kind :attribute) (not (attribute-rendered-p page node detail)))
    (return-from page-invalidate nil))
  (when (and *trace-invalidate* (not (page-style-dirty page)) (not (page-layout-dirty page)))
    (format *error-output* "~&; invalidate ~(~A~) ~A ~@[~A~]~%" kind node detail))
  ;; (the focus moved: the elements with content-visibility: auto around it
  ;; are relevant to the user now)
  (when (and (eq kind :state)
             (or (eq detail :focus)
                 (and (eq detail :focus-within) (clairn/dom:element-p node)
                      (let ((style (clairn/dom:element-style node)))
                        (and style (eq (svref style clairn/css:+content-visibility+) :auto))))))
    (note-content-visibility-change page))
  (case kind
    (:sheets (setf (page-sheets-dirty page) t)
     ;; (a <style> or <link> of the document that came or went changes
     ;; the styles only when the list of sheets changes: PAGE-LOAD-SHEETS.
     ;; The rules of a sheet, adopted sheets and the <style> elements of
     ;; shadow trees change them anyway; a <link> outside the document has
     ;; no sheet that counts: CLAIRN/CSS::SHADOW-ROOT-SHEETS)
     (unless (and (clairn/dom:element-p node) (not (eq detail :rules))
                  (or (eq (clairn/dom:node-root node) (page-document page))
                      (string= (clairn/dom:element-local-name node) "link")))
       (setf (getf (page-data page) :sheet-rules-changed) t))
     (forget-sheet-features page))
    (:text (note-layout-dirty page node))
    (:control (note-layout-dirty page (and (clairn/dom:element-p node) node) :control))
    (:image (note-layout-dirty page nil :image))   ; (a lazy one is fetched)
    (:tree (note-restyle-root page kind node detail)
     ;; (the images to load are under a child inserted only)
     (note-layout-dirty page node :tree
                        (cond ((null detail) node)
                              ((eq (clairn/dom:node-parent detail) node) detail))))
    ((:attribute :state :style)
     (note-restyle-root page
                        (if (and (eq kind :attribute) (equal detail "style")
                                 (not (gethash "style" (selector-attributes page))))
                            :style
                            kind)
                        node detail old)
     ;; (an attribute of an SVG element (font-size, fill, d...) says what
     ;; its picture is, which the styles do not: the <svg> is painted again
     ;; from its markup, see SVG-ELEMENT-IMAGE)
     (when (and (eq kind :attribute) (clairn/dom:element-p node)
                (eq (clairn/dom:element-namespace node) :svg))
       (setf (page-paint-dirty page) t)))
    (:scroll
     (note-content-visibility-change page)
     ;; a scroll container scrolled: painted again, but for a scroll layer,
     ;; which is drawn where it is scrolled (CLAIRN/PAINT:SCROLL-LAYER-BOX-P)
     (unless (and (clairn/dom:element-p node) (clairn/dom:element-box node)
                  (clairn/paint:scroll-layer-box-p (clairn/dom:element-box node)))
       (setf (page-paint-dirty page) t))
     (note-scroll-timelines page))
    (:paint (setf (page-paint-dirty page) t))    ; a canvas was drawn on
    (:selection (note-content-visibility-change page))
    (t (setf (page-style-dirty page) t)
     (remf (page-data page) :style-dirty-by-roots)))
  ;; (while animations run, the next frame takes the change: a script that
  ;; removes an animation cancels it then, not when it would have ended)
  (when (and (page-loop page) (page-engine page)
             (clairn/css:engine-animations (page-engine page)))
    (schedule-animation-tick page 16))
  (request-redraw page))

(defun note-content-visibility-change (page)
  "PAGE or a scroll container in it scrolled, or the focus moved: the
elements with content-visibility: auto that become relevant to the user
(or no longer are) are to be laid out again, alone."
  (let ((boxes (page-boxes page))
        (document (page-document page)))
    (when (and boxes document (not (page-layout-dirty page)) (not (page-flushing page)))
      (let ((table (clairn/layout:cv-auto-elements document)))
        (when (and table (plusp (hash-table-count table)))
          (dolist (element (with-cv-selection (page)
                             (clairn/layout:judge-content-visibility
                              boxes (page-scroll-x page) (page-scroll-y page))))
            (note-layout-dirty page element :content-visibility))
          (let ((events (clairn/layout:take-cv-events document)))
            (when (and events (page-window page))
              (clairn/script:queue-content-visibility-events (page-window page) events))))))))

(defun note-scroll-timelines (page)
  "PAGE or a scroll container in it may have been scrolled: the elements
animated on scroll() timelines that moved are to be restyled.  Returns
them."
  (let ((engine (page-engine page)))
    (when (and engine (page-boxes page) (clairn/css:engine-animations engine))
      (let ((targets (clairn/css:scroll-timeline-changes engine)))
        (dolist (element targets)
          (page-invalidate page :style element))
        targets))))

(defun note-time (page name start)
  "Add the time since START (ms) to the counter NAME of PAGE: (count . ms)."
  (let ((cell (or (getf (getf (page-data page) :timings) name)
                  (setf (getf (getf (page-data page) :timings) name) (cons 0 0)))))
    (incf (car cell))
    (incf (cdr cell) (- (clairn/platform:current-time-ms) start))))

(defun page-timings (page)
  "What bringing PAGE up to date has cost so far: a plist name -> (count . ms)."
  (getf (page-data page) :timings))

;;; ---- animations
;;;
;;; The animations of a page (CSS animations and transitions, element.animate())
;;; run on its event loop: a timer advances them (TICK-ANIMATIONS), makes the
;;; elements whose animated styles changed dirty and fires their events.  A
;;; page without scripts has no loop: the window's ticks do it (when the
;;; window shows the animations moving).

(defun schedule-animation-tick (page delay &optional weak)
  "Advance the animations of PAGE in DELAY ms (or sooner).  WEAK: only for
the next iteration of an animation that is not drawn, which commands
without a window do not wait for (CLAIRN/LOOP:SET-TIMER)."
  (let* ((now (clairn/platform:current-time-ms))
         (due (+ now (max 0 (round delay))))
         (key (if weak :animation-weak-due :animation-due))
         (current (getf (page-data page) key))
         (strong (getf (page-data page) :animation-due)))
    (when (and (or (null current) (< due current))
               (or (not weak) (null strong) (< due strong)))
      (setf (getf (page-data page) key) due)
      (if (page-loop page)
          (clairn/loop:set-timer (page-loop page)
                                 (lambda ()
                                   (when (eql (getf (page-data page) key) due)
                                     (tick-animations page)))
                                 (max 0 (- due now))
                                 nil weak)
          (clairn/platform:schedule-tick (max 0 (- due now)))))))

(defun animation-due (page)
  "When (ms) the animations of PAGE are to be advanced next, or NIL."
  (let ((due (getf (page-data page) :animation-due))
        (weak (getf (page-data page) :animation-weak-due)))
    (if (and due weak) (min due weak) (or due weak))))

(defun ensure-animation-hook (page)
  (let ((engine (page-engine page)))
    (when (and engine (null (clairn/css:engine-animation-hook engine)))
      (setf (clairn/css:engine-animation-hook engine)
            (lambda () (schedule-animation-tick page 0))))
    (when (and engine (null (clairn/css:engine-scroll-progress engine)))
      (setf (clairn/css:engine-scroll-progress engine)
            (lambda (element timeline range) (timeline-progress page element timeline range))))))

(defun tick-animations (page)
  "Advance the animations of PAGE to now: restyle what they change, fire their events."
  (setf (getf (page-data page) :animation-due) nil
        (getf (page-data page) :animation-weak-due) nil)
  ;; (first the styles that scripts changed meanwhile, as a frame does: an
  ;; animation that a script removed is cancelled before it would go on)
  (page-flush page)
  (when (getf (page-data page) :moving-progress)
    (setf (page-paint-dirty page) t)
    (request-redraw page))
  (let ((engine (page-engine page)))
    (when engine
      (multiple-value-bind (events changed next weak-next) (clairn/css:update-animations engine)
        (dolist (element changed)
          (page-invalidate page :style element))
        (when (and events (page-window page))
          (clairn/script:dispatch-animation-events (page-window page) events))
        (when next (schedule-animation-tick page next))
        (when weak-next (schedule-animation-tick page weak-next t))))))

(defun tick-animations-for-frame (page)
  "A requestAnimationFrame callback is about to run: when the animations of
PAGE are to be advanced within this frame, advance them now, so that the
callback sees their styles at the time of the frame (getComputedStyle), as
the rendering update does before the callbacks.  (The tick waiting for
them is then put off: one tick a frame.)"
  (let ((due (animation-due page)))
    (when (and due (<= due (+ (clairn/platform:current-time-ms) 16)))
      (tick-animations page))))

(defun animation-tick-due-p (page)
  "For a page without a loop: true when its animations are to be advanced."
  (let ((due (animation-due page)))
    (and due (>= (clairn/platform:current-time-ms) due))))

(defvar *paint-only-restyle* t
  "When true, a change of styles that needs only painting again (opacity,
transform) does not lay the page out again: RESTYLE-BOXES-FOR-PAINT.")

(defun paint-only-restyle-possible-p (page &key part-layout-pending)
  "True when the boxes of PAGE are laid out for the styles and the viewport
that it has, so that changes of styles may be given to them as they are.
PART-LAYOUT-PENDING: some parts of them may be still to be laid out again
(they are laid out with the new styles)."
  (and *paint-only-restyle* (not *verify-incremental-restyle*)
       (page-boxes page)
       (or (not (page-layout-dirty page))
           (and part-layout-pending (part-layout-pending-p page)))
       (equal (getf (page-data page) :laid-out-size)
              (cons (page-width page) (page-height page)))))

(defun restyle-boxes-for-paint (page changes)
  "The styles of PAGE changed as CHANGES says (clairn/css:*style-changes*):
when only what painting does changed, give the boxes the new styles and
return true; else NIL (the page is to be laid out again)."
  ;; (no style changed: nothing to paint again, as when the pointer
  ;; moved onto an element that no :hover rule matches)
  (when (null changes)
    (return-from restyle-boxes-for-paint t))
  (let ((styles (make-hash-table :test 'eq))
        (pseudo-elements (make-hash-table :test 'eq)))
    (dolist (change (reverse changes))
      (destructuring-bind (element old new reason) change
        (case reason
          ((nil)
           (unless (clairn/css:paint-only-change-p old new)
             (return-from restyle-boxes-for-paint nil))
           (let ((cell (gethash element styles)))
             (if cell
                 (setf (cdr cell) new)
                 (setf (gethash element styles) (cons old new)))))
          (:pseudo-animated (setf (gethash element pseudo-elements) t))
          (t (return-from restyle-boxes-for-paint nil)))))
    (when (clairn/layout:restyle-boxes (page-boxes page) (page-engine page)
                                       styles pseudo-elements)
      (setf (page-paint-dirty page) t)
      (incf (getf (page-data page) :paint-only-restyles 0))
      ;; (a transform moves what the observers of intersections see)
      (when (page-window page)
        (clairn/script:notify-layout-done (page-window page)))
      t)))

(defun page-load-sheets (page)
  "When the style sheets of PAGE changed, fetch and parse them again (the
styles are then to be computed again)."
  (when (and (page-engine page) (page-sheets-dirty page))
    (let* ((document (page-document page))
           (start (clairn/platform:current-time-ms))
           (sheets (append (getf (page-data page) :app-sheets)
                           (collect-stylesheets document)
                           (and (page-window page)
                                (clairn/script:with-window ((page-window page))
                                  (clairn/script:document-adopted-stylesheets document)))))
           (signature (sheets-signature sheets))
           (old (getf (page-data page) :sheet-signature :none)))
      (setf (page-sheets-dirty page) nil)
      (cond
        ((and (not (getf (page-data page) :sheet-rules-changed))
              (listp old) (same-sheets-signature-p old signature))
         ;; (the same sheets as before: the styles stay)
         (note-time page :sheets start))
        (t
         (remf (page-data page) :sheet-rules-changed)
         (setf (getf (page-data page) :sheet-signature) signature)
         (clairn/css:engine-set-author-sheets (page-engine page) sheets)
         (forget-sheet-features page)
         ;; (all the styles are computed again, not only those of some roots)
         (remf (page-data page) :style-dirty-by-roots)
         (note-time page :sheets start)
         (setf (page-style-dirty page) t))))))

(defun sheets-signature (sheets)
  "What the styles depend on in the list SHEETS, besides the rules (the
scripts that change those make the styles be computed again)."
  (mapcar (lambda (sheet)
            (list sheet (clairn/css:stylesheet-disabled sheet)
                  (clairn/css:stylesheet-media sheet)))
          sheets))

(defun same-sheets-signature-p (a b)
  (and (= (length a) (length b))
       (every (lambda (x y)
                (and (eq (first x) (first y)) (eq (second x) (second y))
                     ;; (media lists are parsed again each time)
                     (equalp (third x) (third y))))
              a b)))

(defun page-flush (page)
  "Bring the styles and the layout of PAGE up to date.  True when anything was done."
  (ensure-animation-hook page)
  ;; the animations of a frame move as those of the page around it do
  (let ((parent (getf (page-data page) :parent-page)))
    (when (and parent (page-engine parent) (page-engine page))
      (setf (clairn/css:engine-animations-live (page-engine page))
            (clairn/css:engine-animations-live (page-engine parent)))))
  (when (and (page-engine page) (not (page-flushing page))
             (or (page-sheets-dirty page) (page-style-dirty page) (page-layout-dirty page)
                 (getf (page-data page) :restyle-roots)))
    (setf (page-flushing page) t)
    (note-scroll-anchor page)
    (unwind-protect
         (let ((document (page-document page))
               (sheets-dirty (page-sheets-dirty page)))
           (page-load-sheets page)
           (cond
             ((page-style-dirty page)
              ;; (when only the styles of elements were to be computed
              ;; again, those changes may need only painting)
              (let ((paint-only (and (getf (page-data page) :style-dirty-by-roots)
                                     (not sheets-dirty)
                                     (paint-only-restyle-possible-p page))))
                (setf (page-style-dirty page) nil
                      (getf (page-data page) :restyle-roots) nil
                      (getf (page-data page) :restyle-full) nil
                      (getf (page-data page) :restyle-children) nil)
                (remf (page-data page) :style-dirty-by-roots)
                (let ((start (clairn/platform:current-time-ms))
                      (clairn/css:*style-changes* (if paint-only '() :none)))
                  (restyle-page page)
                  (unless (and paint-only
                               (restyle-boxes-for-paint page clairn/css:*style-changes*))
                    (note-layout-dirty page nil :styles))
                  (note-time page :style start))))
             ((getf (page-data page) :restyle-roots)
              (let* ((start (clairn/platform:current-time-ms))
                     ;; (as the focus ring that a key shows, with what the
                     ;; key changed in the document)
                     (paint-only (paint-only-restyle-possible-p page :part-layout-pending t))
                     (clairn/css:*style-changes*
                       (if (or paint-only (part-layout-pending-p page)) '() :none)))
                (when (restyle-roots page)
                  (let ((changes clairn/css:*style-changes*))
                    (cond ((not (listp changes)) (note-layout-dirty page nil :style-roots))
                          ((and paint-only (restyle-boxes-for-paint page changes)))
                          ;; (the parts around the elements whose styles changed
                          ;; are laid out again: around their parents, for the
                          ;; numbers of the items of a list)
                          ;; (the images to load are those of the elements
                          ;; whose styles changed, each on its own: an element
                          ;; under it whose style changed is on the list too)
                          (t (dolist (change changes)
                               (let ((element (first change)))
                                 (note-layout-dirty
                                  page
                                  (and (not (eq (fourth change) :shadow))
                                       (or (clairn/dom:node-parent element) element))
                                  :style-change
                                  (cons :only element))))))))
                (note-time page :style-part start))))
           (when (page-layout-dirty page)
             (setf (page-layout-dirty page) nil)
             (let ((*base-url-cache* (cons document (document-base-url document))))
               (let ((start (clairn/platform:current-time-ms)))
                 ;; (a layout in parts: the images under the parts only)
                 (load-images page (let ((nodes (getf (page-data page) :layout-dirty-nodes)))
                                     (and (listp nodes) (page-boxes page)
                                          ;; (:NONE: no node under which images came)
                                          (or (getf (page-data page) :image-dirty-nodes)
                                              :none))))
                 (note-time page :images start))
               (let ((start (clairn/platform:current-time-ms)))
                 (layout-page page)
                 (note-time page :layout start)))
             (setf (page-paint-dirty page) t)
             (let ((events (clairn/layout:take-cv-events document)))
               (when (and events (page-window page))
                 (clairn/script:queue-content-visibility-events (page-window page) events)))
             (when (page-window page)
               (clairn/script:notify-layout-done (page-window page)))))
      (remf (page-data page) :scroll-anchor)
      (remf (page-data page) :scroller-anchors)
      (setf (page-flushing page) nil))
    t))

;;; ---- what scripts ask about layout

(defun element-or-pseudo-box (element pseudo)
  "The box of ELEMENT, or of its pseudo-element PSEUDO (:before, :after ...)."
  (let ((box (clairn/dom:element-box element)))
    (if (and box pseudo)
        (find pseudo (clairn/layout:box-children box) :key #'clairn/layout:box-pseudo)
        box)))

(defun used-box-values (box)
  "For getComputedStyle: the used sizes of BOX in px, as a plist; NIL for inline boxes."
  (unless (member (clairn/layout:box-kind box) '(:inline :text :br))
    (let* ((style (clairn/layout:box-style box))
           (out-of-flow (and style (member (svref style clairn/css:+position+)
                                           '(:absolute :fixed))))
           (cb (if out-of-flow
                   (clairn/layout:containing-block-of-positioned box)
                   (do ((p (clairn/layout:box-parent box) (clairn/layout:box-parent p)))
                       ((null p) nil)
                     (unless (member (clairn/layout:box-kind p) '(:inline :text))
                       (return p))))))
      (append
       ;; the offsets of the margin box from the padding box of the containing block
       (and cb out-of-flow
            (multiple-value-bind (x y w h) (clairn/layout:box-absolute-rect box)
              (multiple-value-bind (cx cy cw ch) (clairn/layout:box-absolute-rect cb)
                (let ((left (- x (clairn/layout:box-margin-left box)
                                cx (clairn/layout:box-border-left cb)))
                       (top (- y (clairn/layout:box-margin-top box)
                               cy (clairn/layout:box-border-top cb)))
                       (pw (- cw (clairn/layout:box-border-left cb)
                              (clairn/layout:box-border-right cb)))
                       (ph (- ch (clairn/layout:box-border-top cb)
                              (clairn/layout:box-border-bottom cb))))
                  (list :offset-left left :offset-top top
                        :offset-right (- pw left w (clairn/layout:box-margin-left box)
                                         (clairn/layout:box-margin-right box))
                        :offset-bottom (- ph top h (clairn/layout:box-margin-top box)
                                          (clairn/layout:box-margin-bottom box)))))))
       (used-box-sizes box cb out-of-flow)))))

(defun used-box-sizes (box cb out-of-flow)
  (let ((border-box (let ((style (clairn/layout:box-style box)))
                      (and style (eq (svref style clairn/css:+box-sizing+) :border-box)))))
      ;; width and height are of the box that box-sizing names
      (list :border-width (clairn/layout:box-width box)
            :border-height (clairn/layout:box-height box)
            :grid-tracks (getf (clairn/layout:box-plist box) :grid-tracks)
            :width (if border-box
                       (clairn/layout:box-width box)
                       (clairn/layout:box-content-width box))
            :height (if border-box
                        (clairn/layout:box-height box)
                        (clairn/layout:box-content-height box))
            :margin-top (clairn/layout:box-margin-top box)
            :margin-right (clairn/layout:box-margin-right box)
            :margin-bottom (clairn/layout:box-margin-bottom box)
            :margin-left (clairn/layout:box-margin-left box)
            :padding-top (clairn/layout:box-padding-top box)
            :padding-right (- (clairn/layout:box-padding-right box)
                              (nth-value 1 (clairn/layout:box-gutter box)))
            :padding-bottom (clairn/layout:box-padding-bottom box)
            :padding-left (- (clairn/layout:box-padding-left box)
                             (clairn/layout:box-gutter box))
            :cb-width (if cb
                          (if out-of-flow
                              (- (clairn/layout:box-width cb) (clairn/layout:box-border-left cb)
                                 (clairn/layout:box-border-right cb))
                              (clairn/layout:box-content-width cb))
                          0d0)
            :cb-height (if cb
                           (if out-of-flow
                               (- (clairn/layout:box-height cb) (clairn/layout:box-border-top cb)
                                  (clairn/layout:box-border-bottom cb))
                               (clairn/layout:box-content-height cb))
                           0d0))))

(defun soft-wrap-offsets (box)
  "Where the lines of the text in the form control BOX (a textarea) start,
after the first: offsets in the text of its text box, which has no line
breaks (see the textarea wrapping transformation in clairn/script)."
  (let ((offsets '()) (stack (list box)))
    (loop while stack
          do (let ((b (pop stack)))
               (dolist (line (rest (clairn/layout:box-lines b)))
                 (let ((frag (find :text (clairn/layout:line-fragments line)
                                   :key #'clairn/layout:frag-kind)))
                   (when (and frag (plusp (clairn/layout:frag-start frag)))
                     (push (clairn/layout:frag-start frag) offsets))))
               (dolist (child (clairn/layout:box-children b))
                 (push child stack))))
    (sort offsets #'<)))

(defmacro with-skipped-contents-laid-out ((page element) &body body)
  "Run BODY with ELEMENT laid out even when it is inside an element with
content-visibility: auto whose contents are skipped (as Chrome lays them
out for a script that asks about them)."
  (let ((p (gensym "PAGE")))
    `(let ((,p ,page))
       (flet ((body () ,@body))
         (if (and (page-boxes ,p) (clairn/dom:element-p ,element)
                  (null (clairn/dom:element-box ,element))
                  (clairn/layout:skipped-cv-ancestors ,element))
             (let ((clairn/layout:*image-source* (lambda (e) (page-image ,p e))))
               (clairn/layout:call-with-cv-forced-layout ,element (page-boxes ,p) (page-engine ,p)
                                                          #'body))
             (body))))))

(defun page-element-rect (page element)
  "The border box of ELEMENT of PAGE (CLAIRN/LAYOUT:ELEMENT-RECT), laid out
even in the skipped contents of an element with content-visibility: auto,
as getBoundingClientRect."
  (with-skipped-contents-laid-out (page element)
    (clairn/layout:element-rect element)))

(defun element-metric (page element kind)
  (when (eq kind :soft-wraps)
    (let ((box (clairn/dom:element-box element)))
      (return-from element-metric (and box (soft-wrap-offsets box)))))
  (when (consp kind)
    ;; (:used-box pseudo) and (:transform-matrix pseudo), for getComputedStyle
    (let ((box (if (eq (second kind) :backdrop)
                   ;; (the ::backdrop of the top layer is a box of the viewport)
                   (and (page-boxes page)
                        (find-if (lambda (b)
                                   (and (eq (clairn/layout:box-pseudo b) :backdrop)
                                        (eq (clairn/layout:box-node b) element)))
                                 (clairn/layout:box-children (page-boxes page))))
                   (element-or-pseudo-box element (second kind)))))
      (return-from element-metric
        (and box
             (ecase (first kind)
               (:used-box (used-box-values box))
               (:transform-matrix
                (clairn/layout:box-transform-property-values box)))))))
  (when (eq kind :content-offset)
    ;; (the content box from the border box: where the viewport of a frame is)
    (let ((box (clairn/dom:element-box element)))
      (return-from element-metric
        (if box
            (list (+ (clairn/layout:box-border-left box) (clairn/layout:box-padding-left box))
                  (+ (clairn/layout:box-border-top box) (clairn/layout:box-padding-top box)))
            (list 0 0)))))
  (when (eq kind :layout-rect)
    (let ((*svg-css-engine* (page-engine page)))
      (return-from element-metric
        (multiple-value-list
         (clairn/layout:element-layout-rect element :scroll-x (page-scroll-x page)
                                                    :scroll-y (page-scroll-y page))))))
  (let* ((document (page-document page))
         (box (clairn/dom:element-box element))
         (root (clairn/dom:document-element document)))
    (flet ((viewport-extent (accessor size)
             (let ((boxes (page-boxes page)))
               (max size (if boxes (funcall accessor boxes) 0d0)))))
      (cond
        ((eq kind :fixed) (and box (clairn/layout:inside-fixed-p box)))
        ((eq kind :offset-parent)
         ;; (none for an element fixed to the viewport; an ancestor with
         ;; a transform, a filter ... is one, as in Chrome)
         (and box (not (eq element root)) (not (eq element (clairn/dom:document-body document)))
              (not (clairn/layout:viewport-fixed-p box))
              (or (do ((p (clairn/dom:node-parent element) (clairn/dom:node-parent p)))
                      ((not (clairn/dom:element-p p)) nil)
                    (let ((style (clairn/dom:element-style p))
                          (pbox (clairn/dom:element-box p)))
                      (when (and style
                                 (or (not (eq (svref style clairn/css:+position+) :static))
                                     (and pbox (clairn/layout:fixed-containing-block-p pbox))))
                        (return p))))
                  (clairn/dom:document-body document))))
        ((eq element root)
         (ecase kind
           (:client-width (page-width page))
           (:client-height (page-height page))
           ((:client-top :client-left) 0)
           (:scroll-width (viewport-extent #'clairn/layout:box-scroll-width (page-width page)))
           (:scroll-height (viewport-extent #'clairn/layout:box-scroll-height
                                            (page-height page)))))
        ((null box) 0)
        ((member (clairn/layout:box-kind box) '(:inline :text :br)) 0)
        (t
         (multiple-value-bind (gutter-left gutter-right) (clairn/layout:box-gutter box)
         ;; (the gutters of scrollbar-gutter are the scrollbar's, not the client area's)
         ;; as Chrome, a one-line text field's client area is its inner
         ;; editor: without the left and right padding
         (when (and (getf (clairn/layout:box-plist box) :field-size)
                    (not (getf (clairn/layout:box-plist box) :field-area)))
           (incf gutter-left (clairn/layout:box-padding-left box))
           (incf gutter-right (clairn/layout:box-padding-right box)))
         (let ((client-width (- (clairn/layout:box-width box) (clairn/layout:box-border-left box)
                                (clairn/layout:box-border-right box) gutter-left gutter-right))
               (client-height (- (clairn/layout:box-height box)
                                 (clairn/layout:box-border-top box)
                                 (clairn/layout:box-border-bottom box))))
           (ecase kind
             (:client-width client-width)
             (:client-height client-height)
             (:client-top (clairn/layout:box-border-top box))
             (:client-left (+ (clairn/layout:box-border-left box) gutter-left))
             ;; (the content that overflows, as far as scrolling reaches it)
             (:scroll-width (max client-width
                                 (- (clairn/layout:box-scroll-width box) gutter-left gutter-right)
                                 (nth-value 0 (clairn/layout:box-scroll-extent box))))
             (:scroll-height (max client-height (clairn/layout:box-scroll-height box)
                                  (nth-value 1 (clairn/layout:box-scroll-extent box))))))))))))

(defun script-fetch (url &key (method "GET") headers body cache site-for-cookies referrer
                          (destination :empty) mode (credentials :same-origin)
                          (redirect :follow) origin force-preflight referrer-policy
                          (referer-from :client) receive)
  "The fetch of the host interface: status, reason, headers, body, final URL
and the type of the response (\"basic\", \"cors\", \"opaque\",
\"opaqueredirect\"; NIL without a MODE).  SITE-FOR-COOKIES is that of the
document (DOCUMENT-SITE-FOR-COOKIES); REFERRER (the document that makes the
request), DESTINATION, MODE, CREDENTIALS, REDIRECT, ORIGIN,
FORCE-PREFLIGHT, REFERRER-POLICY and REFERER-FROM are as for clairn/net:fetch.  RECEIVE: a
function that gets the status, reason, headers, final URL and type of the
response before its body, and returns NIL or a function that gets the body
a part at a time (as clairn/net:*BODY-RECEIVER*).  NIL for a network error."
  (let ((response (if (and cache (null receive) (string= method "GET") (null body) (null mode)
                           ;; (the cache keeps what the default policy sent)
                           (member referrer-policy '(nil "" "strict-origin-when-cross-origin")
                                   :test #'equal)
                           (eq referer-from :client))
                      (fetch-resource url :headers headers :site-for-cookies site-for-cookies
                                          :referrer referrer :destination destination)
                      (handler-case
                          (progn
                            (when *log-fetches*
                              (format *error-output* "~&; fetch ~A ~A~%" method url))
                            (let ((clairn/net:*body-receiver*
                                    (and receive
                                         (lambda (head)
                                           (funcall receive (clairn/net:response-status head)
                                                    (clairn/net:response-reason head)
                                                    (clairn/net:response-headers head)
                                                    (response-final-url head url)
                                                    (clairn/net:response-type head))))))
                              (clairn/net:fetch url :method method :headers headers :body body
                                                    :site-for-cookies site-for-cookies
                                                    :referrer referrer :destination destination
                                                    :mode mode :credentials credentials
                                                    :redirect redirect :origin origin
                                                    :force-preflight force-preflight
                                                    :referrer-policy referrer-policy
                                                    :referer-from referer-from)))
                        (error () nil)))))
    (and response
         (values (clairn/net:response-status response)
                 (clairn/net:response-reason response)
                 (clairn/net:response-headers response)
                 (clairn/net:response-body response)
                 (response-final-url response url)
                 (clairn/net:response-type response)))))

(defun response-final-url (response url)
  "The URL string of RESPONSE (that of the request for URL)."
  (let ((final (clairn/net:response-url response)))
    (cond ((null final) url)
          ((stringp final) final)
          (t (clairn/url:url-string final)))))

(defun load-element-image (page element callback)
  "The load-image of the host: the image of the img ELEMENT is fetched away
from the main flow, then decoded (and cached for layout) in the main flow;
CALLBACK gets its URL and natural size (NIL when it fails): the image's
size over its density (of a srcset candidate)."
  (multiple-value-bind (url density)
      (handler-case (element-image-url (page-document page) element) (error () nil))
    (flet ((finish (&rest ignore)
             (declare (ignore ignore))
             (let ((image (and url (fetch-image url :referrer (page-url page)
                                                    :site-for-cookies (document-site-for-cookies
                                                                       (page-document page))))))
               (funcall callback url
                        (and image (/ (clairn/platform:image-width image) (or density 1)))
                        (and image (/ (clairn/platform:image-height image) (or density 1)))))))
      (when url
        ;; (the service worker of the document answers it: CONTROLLED-RESPONSE)
        (multiple-value-bind (response handled)
            (controlled-response (page-document page) url "image" :element element)
          (when handled
            ;; (HTML: an opaque response taints the canvases it is drawn on)
            (setf (getf (clairn/dom:node-plist element) :image-tainted)
                  (and response (equal (clairn/net:response-type response) "opaque")))
            (fetch-image url :response response)
            (return-from load-element-image (finish)))))
      (flet ((checked (&rest ignore)
               (declare (ignore ignore))
               (if (eq (image-cors-check page element url) :fail)
                   (funcall callback url nil nil)
                   (finish))))
        (if (or (null url) (gethash url *image-cache*) (null (page-loop page)))
            (checked)
            (clairn/loop:start-async (page-loop page)
                                     (lambda ()
                                       (fetch-resource url :referrer (page-url page)
                                                           :site-for-cookies (document-site-for-cookies
                                                                              (page-document page))
                                                           :destination :image)
                                       nil)
                                     #'checked))))))

(defun image-cors-check (page element url)
  "For the image URL of the img ELEMENT of PAGE (not answered by a service
worker): :FAIL when its crossorigin attribute asks for CORS and the response
of another origin fails the CORS check (a network error; the response is
fetched before, in the cache); else it notes on
ELEMENT whether the image taints the canvases it is drawn on (one of
another origin fetched without CORS, or redirected to one)."
  (let* ((parsed (and url (clairn/url:parse-url url)))
         (origin (let ((page-url (page-url page)))
                   (if (or (null page-url) (stringp page-url))
                       "null"
                       (clairn/url:url-origin page-url))))
         (http (and parsed (member (clairn/url:url-scheme parsed) '("http" "https")
                                   :test #'string=)))
         (other (and http
                     (or (string/= (clairn/url:url-origin parsed) origin)
                         ;; (the URL after the redirects, of the response
                         ;; in the cache)
                         (let* ((response (fetch-resource
                                           url :referrer (page-url page)
                                               :site-for-cookies (document-site-for-cookies
                                                                  (page-document page))
                                               :destination :image))
                                (final (and response (clairn/net:response-url response))))
                           (and final (not (stringp final))
                                (string/= (clairn/url:url-origin final) origin)))))))
    (setf (getf (clairn/dom:node-plist element) :image-tainted) nil)
    (multiple-value-bind (mode credentials) (cors-request-mode element)
      (cond ((not other) nil)
            ((string= mode "no-cors")
             (setf (getf (clairn/dom:node-plist element) :image-tainted) t)
             nil)
            (t
             (let ((response (fetch-resource url :referrer (page-url page)
                                                 :site-for-cookies (document-site-for-cookies
                                                                    (page-document page))
                                                 :destination :image)))
               (if (and response
                        (clairn/net:cors-check response origin (string= credentials "include")))
                   nil
                   :fail)))))))

(defvar *restore-form-state* nil
  "While a page loads from its history entry: the state of its form
controls kept there (clairn/script:save-form-state), to be given back.")

(defvar *initial-about-blank* nil
  "True while the initial about:blank document of a browsing context that a
page opened loads (BROWSER-NAVIGATE-OPENED): the Navigation API leaves it
out, and a navigation from it replaces it.")

(defvar *frame-restore* nil
  "While a page loads from its history entry: ((path url state key) ...),
the entries of its frames (CLAIRN/SCRIPT:FRAME-PATH) to go to.")

(defvar *load-history-position* '(1 . 0)
  "While a page loads: (length . index) of the session history as it will
be when the page has its entry (the browser window binds it).")

(defun load-history-length (page)
  "history.length for the scripts of PAGE while it loads: the entries of
the session before it, its own and those its pushState added."
  (let ((length (car *load-history-position*))
        (index (cdr *load-history-position*)))
    (loop for (nil replace nil) in (getf (page-data page) :load-history)
          unless replace
            do (setf index (1+ index) length (1+ index)))
    length))

(defun center-if-needed (start size view view-size)
  "Where a view VIEW-SIZE long, now at VIEW, is to be to show START..START
+ SIZE, as Chrome scrolls a focused element into view (center if needed):
NIL when it is shown whole; its nearest edge when it is shown in part; its
middle in the middle when it is not shown."
  (let ((end (+ start size)) (view-end (+ view view-size)))
    (cond ((and (>= start view) (<= end view-end)) nil)
          ((or (>= start view-end) (<= end view))
           (- (+ start (/ size 2)) (/ view-size 2)))
          ((>= size view-size) start)
          ((< start view) start)
          (t (- end view-size)))))

(defun scroll-alignment-position (start size view view-size mode)
  "Where a view VIEW-SIZE long, now at VIEW, is to start to show START..START
+ SIZE as MODE asks, or NIL to stay: :if-needed (CENTER-IF-NEEDED), or as
scrollIntoView() aligns (CSSOM View): :start, :end, :center, :nearest."
  (let ((end (+ start size)) (view-end (+ view view-size)))
    (ecase mode
      (:if-needed (center-if-needed start size view view-size))
      (:start start)
      (:end (- end view-size))
      (:center (- (+ start (/ size 2)) (/ view-size 2)))
      (:nearest
       (cond ((and (>= start view) (<= end view-end)) nil)
             ((and (< start view) (> end view-end)) nil)
             ((or (and (< start view) (<= size view-size))
                  (and (> end view-end) (> size view-size)))
              start)
             (t (- end view-size)))))))

(defun physical-alignments (node block inline)
  "The alignments across and down, for scrollIntoView(), of the BLOCK and
INLINE ones in the scroll container (or root element) NODE: in a vertical
writing mode the block axis is across, from the right in vertical-rl; the
inline axis goes from the right in a horizontal rtl one, and up in a
vertical one where it starts at the bottom."
  (multiple-value-bind (mode direction)
      (let ((style (and node (clairn/dom:element-p node) (clairn/dom:element-style node))))
        (cond ((null style) (values nil nil))
              ;; (the page: the principal writing mode)
              ((clairn/dom:document-p (clairn/dom:node-parent node))
               (clairn/css:principal-writing-mode node))
              (t (values (svref style clairn/css:+writing-mode+)
                         (svref style clairn/css:+direction+)))))
    (let ((rtl (eq direction :rtl)))
      (flet ((flip (alignment)
               (case alignment (:start :end) (:end :start) (t alignment))))
        (cond ((not (and mode (clairn/css:vertical-writing-mode-p mode)))
               (values (if rtl (flip inline) inline) block))
              ;; (the inline axis starts at the top in sideways-lr when rtl,
              ;; otherwise when ltr: as LOGICAL-EDGE in css/container.lisp)
              (t (let ((down (if (eq (eq mode :sideways-lr) rtl) inline (flip inline))))
                   (if (member mode '(:vertical-lr :sideways-lr))
                       (values block down)
                       (values (flip block) down)))))))))

(defun reveal-element (page element &key (block :if-needed) (inline :if-needed) scroll-to
                                          (behavior :instant) rect smooth-to)
  "Scroll the scroll containers around ELEMENT and the page so that it is
in view: aligned as BLOCK (down) and INLINE (across) ask (see
SCROLL-ALIGNMENT-POSITION; :if-needed only as far as needed).  As Chrome
(CSS Scroll Snap): the area shown is ELEMENT's border box grown by its
scroll-margin, and the view of each scroll container is its scrollport
less its scroll-padding (the page: the root element's).  The page is
scrolled with SCROLL-TO (x y), by default as the scripts scroll it; not
when ELEMENT is inside a fixed box.  BEHAVIOR (:instant :smooth :auto, as
scrollIntoView()): a scroll container (the page: the root element) that
scrolls smoothly is put back and goes there in the next frames
(CLAIRN/SCRIPT:SMOOTH-SCROLL-TO).  As Chrome, when PAGE is the page of a
frame, the page around it is scrolled after it so that what is shown of
ELEMENT in the frame is in view there too.  RECT (x y w h, x and y from
the top left of ELEMENT's border box): the area to show instead of
ELEMENT's border box (that of an element in the frame that ELEMENT is),
without its scroll-margin.  SMOOTH-TO (target x y, TARGET :viewport or a
scroll container): how a smooth one goes there, instead of the scripts'
smooth scroll (a page that no window runs scripts in)."
  (page-flush page)
  (let* ((box (clairn/dom:element-box element))
         (scrolled nil)
         (window (page-window page))
         (smooth '())                    ; (container . its scroll before)
         (behavior (if (or window smooth-to) behavior :instant))
         (block (or block :if-needed))
         (inline (or inline :if-needed))
         ;; where the page is to be scrolled
         (final-x (page-scroll-x page))
         (final-y (page-scroll-y page))
         ;; x y w h of what is shown of it in the viewport
         (shown nil))
    (when box
      (multiple-value-bind (mt mr mb ml) (if rect
                                             (values 0d0 0d0 0d0 0d0)
                                             (clairn/layout:element-scroll-margins element))
        (labels ((area (&optional viewport)
                   ;; x y w h of what is shown, in the coordinates of PAGE
                   ;; (VIEWPORT: as the page scrolls, a box in a fixed box with it)
                   (cond (rect
                          (multiple-value-bind (bx by) (clairn/layout:box-absolute-position box)
                            (values (+ bx (first rect)) (+ by (second rect))
                                    (third rect) (fourth rect))))
                         (viewport
                          (clairn/layout:element-rect element :scroll-x (page-scroll-x page)
                                                              :scroll-y (page-scroll-y page)))
                         (t (clairn/layout:box-absolute-rect box))))
                 (place (x y w h vx vy vw vh node)
                 ;; the new start of the view (x y) of VX VY VW VH (NIL: stays)
                 ;; to show X Y W H with the margins, as the scroll-padding of NODE
                 (multiple-value-bind (pt pr pb pl)
                     (clairn/layout:element-scroll-paddings node vw vh)
                   (multiple-value-bind (across down) (physical-alignments node block inline)
                     (let ((nx (scroll-alignment-position (- x ml) (+ w ml mr) (+ vx pl)
                                                          (max 0d0 (- vw pl pr)) across))
                           (ny (scroll-alignment-position (- y mt) (+ h mt mb) (+ vy pt)
                                                          (max 0d0 (- vh pt pb)) down)))
                       (values (and nx (- nx pl)) (and ny (- ny pt))))))))
          ;; (those that its chain of containing blocks goes through)
          (dolist (c (rest (clairn/layout:containing-block-chain box)))
            (when (clairn/layout:box-scrollable-p c)
              (multiple-value-bind (x y w h) (area)
                (multiple-value-bind (cx cy) (clairn/layout:box-absolute-position c)
                  (let ((vx (+ cx (clairn/layout:box-border-left c)))
                        (vy (+ cy (clairn/layout:box-border-top c)))
                        (vw (- (clairn/layout:box-width c) (clairn/layout:box-border-left c)
                               (clairn/layout:box-border-right c)))
                        (vh (- (clairn/layout:box-height c) (clairn/layout:box-border-top c)
                               (clairn/layout:box-border-bottom c))))
                    (multiple-value-bind (nx ny)
                        (place x y w h vx vy vw vh (clairn/layout:box-node c))
                      (let* ((node (clairn/layout:box-node c))
                             (before (getf (clairn/dom:node-plist node) :scroll)))
                        (when (clairn/layout:scroll-box-by c (if nx (- nx vx) 0d0)
                                                           (if ny (- ny vy) 0d0))
                          (setf scrolled t)
                          (cond ((clairn/script:smooth-behavior-p behavior node nil)
                                 (push (cons node (or before (cons 0d0 0d0))) smooth))
                                (window
                                 (clairn/script:note-element-scroll node window)))))))))))
          (when scrolled (setf (page-paint-dirty page) t))
          ;; (scrolling does not move a fixed element into view)
          (unless (clairn/layout:inside-fixed-p box)
            (multiple-value-bind (x y w h) (area t)
              (multiple-value-bind (nx ny)
                  (place x y w h (page-scroll-x page) (page-scroll-y page)
                         (page-width page) (page-height page)
                         (clairn/dom:document-element (page-document page)))
                (when (or nx ny)
                  (let ((f (or scroll-to (page-hook page :scroll-to)))
                        (sx (max (if (page-boxes page)
                                     (clairn/layout:viewport-min-scroll-x (page-boxes page))
                                     0d0)
                                 (or nx (page-scroll-x page))))
                        (sy (max 0d0 (or ny (page-scroll-y page)))))
                    (setf final-x sx final-y sy)
                    (cond ((clairn/script:smooth-behavior-p
                            behavior (clairn/dom:document-element (page-document page)) nil)
                            (if smooth-to
                               (funcall smooth-to :viewport sx sy)
                               (clairn/script:smooth-scroll-to window :viewport sx sy)))
                          (f (funcall f sx sy))
                          (t (setf (page-scroll-x page) sx (page-scroll-y page) sy))))))))
          ;; what is shown of it in the viewport (of a frame), once scrolled
          (multiple-value-bind (x y w h) (area t)
            (let ((x0 (max 0d0 (- x final-x))) (y0 (max 0d0 (- y final-y)))
                  (x1 (min (coerce (page-width page) 'double-float) (- (+ x w) final-x)))
                  (y1 (min (coerce (page-height page) 'double-float) (- (+ y h) final-y))))
              (setf shown (list x0 y0 (max 0d0 (- x1 x0)) (max 0d0 (- y1 y0))))))
          ;; the smooth ones go from where they were
          (loop for (node . before) in smooth
                for after = (getf (clairn/dom:node-plist node) :scroll)
                do (setf (getf (clairn/dom:node-plist node) :scroll) before)
                   (if smooth-to
                       (funcall smooth-to node (car after) (cdr after))
                       (clairn/script:smooth-scroll-to window node (car after) (cdr after)))))))
    ;; the page around a frame, to show it there
    (let ((parent (getf (page-data page) :parent-page))
          (frame (getf (page-data page) :frame-element)))
      (when (and shown parent frame (clairn/dom:element-box frame))
        (let ((frame-box (clairn/dom:element-box frame)))
          (destructuring-bind (x y w h) shown
            (reveal-element parent frame :block block :inline inline :behavior behavior
                                         :rect (list (+ x (clairn/layout:box-content-x frame-box))
                                                     (+ y (clairn/layout:box-content-y frame-box))
                                                     w h))))))))

(defun page-history-length (page)
  "history.length for the scripts of PAGE."
  (let ((f (page-hook page :history-length)))
    (if f (funcall f) (load-history-length page))))

(defun make-page-host (page)
  (flet ((hook (name) (page-hook page name)))
    (clairn/script:make-host
     :flush-layout (lambda ()
                     (prog1 (page-flush page)
                       ;; scrolled scroll containers move the sticky boxes in them
                       (when (page-boxes page)
                         (clairn/layout:apply-sticky-positions
                          (page-boxes page) (page-scroll-y page) (page-scroll-x page)))))
     :invalidate (lambda (kind node &optional detail old)
                   (page-invalidate page kind node detail old))
     :load-style-sheets (lambda () (unless (page-flushing page) (page-load-sheets page)))
     :element-rect (lambda (element)
                     ;; (the style sheets, for the elements of an inline <svg>)
                     (let ((*svg-css-engine* (page-engine page)))
                       (with-skipped-contents-laid-out (page element)
                         (clairn/layout:element-rect element :scroll-x (page-scroll-x page)
                                                             :scroll-y (page-scroll-y page)))))
     :element-metric (lambda (element kind)
                       (with-skipped-contents-laid-out (page element)
                         (element-metric page element kind)))
     :viewport-size (lambda () (values (page-width page) (page-height page)))
     :scroll-position (lambda ()
                        ;; (scrolled down, a new layout may move the scroll:
                        ;; scroll anchoring)
                        (when (or (plusp (page-scroll-y page)) (/= 0 (page-scroll-x page)))
                          (page-flush page))
                        (values (page-scroll-x page) (page-scroll-y page)))
     :scroll-to (lambda (x y)
                  (let ((f (hook :scroll-to)))
                    ;; (a page without a window: as far as its document
                    ;; goes, with the scroll and scrollend events)
                    (if f
                        (funcall f x y)
                        (scroll-frame-page page x y))))
     :reveal (lambda (element &optional block inline (behavior :instant))
               (reveal-element page element :block block :inline inline :behavior behavior))
     :hit-test (lambda (x y)
                 (and (page-boxes page)
                      (clairn/layout:hit-test (page-boxes page) (+ x (page-scroll-x page))
                                              (+ y (page-scroll-y page))
                                              :scroll-x (page-scroll-x page)
                                              :scroll-y (page-scroll-y page))))
     :svg-bbox (lambda (element)
                 (let ((*svg-css-engine* (page-engine page)))
                   (multiple-value-bind (width height) (svg-root-content-size element)
                     (svg-element-bbox element width height))))
     :element-rects (lambda (element)
                      (with-skipped-contents-laid-out (page element)
                        (clairn/layout:element-rects element :scroll-x (page-scroll-x page)
                                                             :scroll-y (page-scroll-y page))))
     :text-rects (lambda (node from to)
                   (clairn/layout:text-node-rects node from to :scroll-x (page-scroll-x page)
                                                               :scroll-y (page-scroll-y page)))
     :control-text-rects (lambda (element from to)
                           (let ((raw (clairn/script:control-value element))
                                 (sx (page-scroll-x page)) (sy (page-scroll-y page)))
                             (if (= from to)
                                 (let ((caret (clairn/layout:control-caret-rect
                                               element raw from :scroll-x sx :scroll-y sy)))
                                   ;; (a caret wider than high: in a vertical line)
                                   (and caret (destructuring-bind (x y w h) caret
                                                (list (if (> w h)
                                                          (list x y w 0d0)
                                                          (list x y 0d0 h))))))
                                 (mapcar (lambda (r) (subseq r 0 4))
                                         (clairn/layout:control-selection-rects
                                          element raw from to :scroll-x sx :scroll-y sy)))))
     :vertical-caret (lambda (element index direction goal-x)
                       (clairn/layout:control-vertical-index
                        element (clairn/script:control-value element) index direction goal-x))
     :row-edge-caret (lambda (element index direction)
                       (clairn/layout:control-row-edge-index
                        element (clairn/script:control-value element) index direction))
     :editable-vertical-caret (lambda (host node offset upstream direction goal-x)
                                (clairn/layout:editable-vertical-place
                                 host node offset upstream direction goal-x))
     :editable-row-edge (lambda (host node offset upstream direction)
                          (clairn/layout:editable-row-edge-place
                           host node offset upstream direction))
     :caret-position (lambda (x y)
                       (and (page-boxes page)
                            (clairn/layout:text-position-at
                             (page-boxes page) (+ x (page-scroll-x page)) (+ y (page-scroll-y page))
                             :scroll-x (page-scroll-x page) :scroll-y (page-scroll-y page))))
     :navigate (lambda (url &rest keys)
                 (let ((f (hook :navigate)))
                   (cond (f (apply f url keys))
                         ;; (window.stop(): none)
                         ((null url) (remf (page-data page) :pending-navigation))
                         (t (setf (getf (page-data page) :pending-navigation)
                                  (list* url (append keys (list :referrer (page-url page)))))))))
     :history-push (lambda (url replace state)
                     (let ((f (hook :history-push)))
                       (if f
                           (funcall f url replace state)
                           ;; while the page loads it has no history entry
                           ;; yet: the window adds these to it (ADOPT-LOAD-HISTORY)
                           ;; (with the entry of the Navigation API it made)
                           (setf (getf (page-data page) :load-history)
                                 (append (getf (page-data page) :load-history)
                                         (list (list url replace state
                                                     (and (page-window page)
                                                          (clairn/script:window-nav-entry
                                                           (page-window page))))))))))
     :history-go (lambda (delta)
                   (let ((f (hook :history-go)))
                     (if f
                         (funcall f delta)
                         ;; (history.back() as the page loads: the window
                         ;; goes there once the page has its entries)
                         (unless (getf (page-data page) :pending-go)
                           (setf (getf (page-data page) :pending-go) delta)))))
     :history-go-to (lambda (nav &optional allowed canceled)
                      (let ((f (hook :history-go-to)))
                        (and f (funcall f nav allowed canceled))))
     :history-length (lambda () (page-history-length page))
     :frame-history (lambda (&rest arguments)
                      (let ((f (hook :frame-history)))
                        (if f
                            (apply f arguments)
                            ;; while the page loads it has no history entry
                            ;; yet: the window adds these to it (ADOPT-LOAD-HISTORY)
                            (setf (getf (page-data page) :load-frame-history)
                                  (append (getf (page-data page) :load-frame-history)
                                          (list arguments))))))
     :frame-entry (let ((restore *frame-restore*))
                    (lambda (path)
                      ;; each entry is taken once; else (a frame that loads
                      ;; the document of an entry) the session history now
                      (let ((entry (assoc path restore :test #'equal))
                            (f (hook :frame-entry)))
                        (cond (entry (setf restore (remove entry restore))
                                     (rest entry))
                              (f (funcall f path))))))
     :alert (lambda (message)
              (when *script-log* (format *error-output* "~&[alert] ~A~%" message)))
     :confirm (lambda (message)
                (when *script-log* (format *error-output* "~&[confirm] ~A~%" message))
                t)
     :prompt (lambda (message default)
               (when *script-log* (format *error-output* "~&[prompt] ~A~%" message))
               default)
     :fetch (lambda (url &rest keys)
              (apply #'script-fetch url
                     :site-for-cookies (document-site-for-cookies (page-document page)) keys))
     :load-image (lambda (element callback) (load-element-image page element callback))
     :image-url (lambda (element)
                  (handler-case (element-image-url (page-document page) element)
                    (error () nil)))
     :image-for-url #'cached-image
     :get-cookies (lambda ()
                    (or (handler-case
                         (clairn/net:cookie-header-for
                          (page-url page) :from-script t
                          :site-for-cookies (document-site-for-cookies (page-document page)))
                         (error () nil))
                        ""))
     :set-cookie (lambda (string)
                   (handler-case
                    (clairn/net:store-cookie
                     (page-url page) string :from-script t
                     :site-for-cookies (document-site-for-cookies (page-document page)))
                    (error () nil)))
     :title-changed (lambda ()
                      (let ((f (hook :title-changed)))
                        (when f (funcall f))))
     :style-engine (lambda () (page-engine page))
     :animation-frame (lambda () (tick-animations-for-frame page))
     :frame-host (lambda (element document) (make-frame-page-host page element document))
     :frame-removed (lambda (element)
                      (remf (clairn/dom:node-plist element) :frame-page)
                      ;; (its history entries: the window's)
                      (let ((f (hook :frame-removed)))
                        (when f (funcall f element))))
     :frame-response (lambda (status headers body final)
                       (frame-response-document page status headers body final))
     :window-created (lambda (window)
                       (when (eq (clairn/script:window-document window) (page-document page))
                         (note-client-window (page-document page) window))
                       (unless (page-window page)
                         (setf (page-window page) window)
                         ;; (the document timeline counts from where
                         ;; performance.now() does; that of a frame too)
                         (when (page-engine page)
                           (setf (clairn/css:engine-time-origin (page-engine page))
                                 (clairn/script:window-time-origin window))))))))

;;; ---- frames
;;;
;;; The document of an iframe is a page of its own (document, style
;;; engine, boxes), kept in the plist of the iframe element under
;;; :FRAME-PAGE.  It is laid out for the content box of the iframe when its
;;; scripts ask about layout, or when FRAME-PAGE-LAID-OUT is called: that is
;;; what painting the frame inside its box needs (not done yet).

(defun frame-page (element)
  "The page of the document that the iframe ELEMENT shows, or NIL."
  (getf (clairn/dom:node-plist element) :frame-page))

(defun frame-content-size (element)
  "Width and height (px) of the content box of the iframe ELEMENT."
  (let ((box (clairn/dom:element-box element)))
    (flet ((attribute (name default)
             (let* ((s (clairn/dom:get-attribute element name))
                    (n (and s (parse-integer s :junk-allowed t))))
               (if (and n (plusp n)) n default))))
      (if (and box (plusp (clairn/layout:box-content-width box)))
          (values (max 1 (round (clairn/layout:box-content-width box)))
                  (max 1 (round (clairn/layout:box-content-height box))))
          (values (attribute "width" 300) (attribute "height" 150))))))

(defun frame-page-laid-out (element)
  "The page of the iframe ELEMENT, styled and laid out for the size of its
content box; NIL when the frame has no document of its own."
  (let ((page (frame-page element)))
    (when (and page (page-engine page))
      (multiple-value-bind (width height) (frame-content-size element)
        (unless (and (= width (page-width page)) (= height (page-height page)))
          (setf (page-width page) width (page-height page) height)
          (clairn/css:engine-set-viewport (page-engine page) width height)
          (setf (page-style-dirty page) t)))
      (unless (page-boxes page) (note-layout-dirty page))
      (page-flush page)
      page)))

(defun make-frame-page-host (parent element document)
  "The host for the window of DOCUMENT, which is loaded into the iframe ELEMENT of PARENT."
  (multiple-value-bind (width height) (frame-content-size element)
    (let ((page (make-page :url (clairn/dom:document-url document) :document document
                           :encoding "UTF-8" :width width :height height
                           :scripting t :loop (page-loop parent))))
      (setf (page-engine page)
            (clairn/css:make-style-engine document :author-sheets '()
                                                   :width width :height height
                                                   :scripting t)
            (page-sheets-dirty page) t
            (getf (page-data page) :parent-page) parent
            (getf (page-data page) :frame-element) element
            ;; (SameSite cookies: the frame's requests are of the top-level
            ;; document's site, unless a frame between is of another)
            (getf (clairn/dom:node-plist document) :site-for-cookies)
            (clairn/net:frame-site-for-cookies
             (document-site-for-cookies (page-document parent))
             (clairn/dom:document-url document))
            ;; history.length of a frame is that of the joint session
            ;; history: the top-level page's (the window of the frame
            ;; sends its pushState and navigations there)
            ;; the frame is painted in the display list of its parent
            (page-hooks page) (list :redraw (lambda ()
                                              (setf (page-paint-dirty parent) t)
                                              (request-redraw parent))
                                    :scroll-to (lambda (x y) (scroll-frame-page page x y))
                                    :history-length (lambda () (page-history-length parent))))
      (setf (getf (clairn/dom:node-plist element) :frame-page) page)
      (make-page-host page))))

(defparameter *static-frame-depth-limit* 3
  "How deep LOAD-STATIC-FRAMES goes into frames in frames (as the frames of
pages with scripts: clairn/script/window::*frame-depth-limit*).")

(defun static-frame-source (element)
  "What the iframe ELEMENT shows when no script runs: (:srcdoc HTML),
(:url URL), or NIL for about:blank (nothing to load)."
  (let ((srcdoc (clairn/dom:get-attribute element "srcdoc"))
        (src (clairn/dom:get-attribute element "src")))
    (cond (srcdoc (list :srcdoc srcdoc))
          ((and src (plusp (length (strip-ascii-whitespace src))))
           (let ((url (resolve-url (clairn/dom:node-document element) src)))
             (and url
                  (member (clairn/url:url-scheme url) '("http" "https" "file" "data")
                          :test #'string=)
                  (list :url url)))))))

(defun make-static-frame-page (parent element document)
  "The page of DOCUMENT in the iframe ELEMENT of PARENT, which runs no script."
  (multiple-value-bind (width height) (frame-content-size element)
    (let ((page (make-page :url (clairn/dom:document-url document) :document document
                           :encoding "UTF-8" :width width :height height)))
      (setf (getf (page-data page) :parent-page) parent
            (getf (page-data page) :frame-element) element
            (getf (clairn/dom:node-plist document) :site-for-cookies)
            (clairn/net:frame-site-for-cookies
             (document-site-for-cookies (page-document parent))
             (clairn/dom:document-url document))
            (page-hooks page) (list :redraw (lambda ()
                                              (setf (page-paint-dirty parent) t)
                                              (request-redraw parent))
                                    :scroll-to (lambda (x y) (scroll-frame-page page x y))))
      (setf (getf (clairn/dom:node-plist element) :frame-page) page)
      (finish-page page))))

(defun load-static-frames (page)
  "The documents of the iframes of PAGE, which runs no script, and of the
iframes in them (as deep as *STATIC-FRAME-DEPTH-LIMIT*): as Chrome with
JavaScript off, they are loaded and shown, and their scripts do not run
either.  Those at the same depth are fetched together."
  (let ((pages (list page)))
    (loop repeat *static-frame-depth-limit*
          while pages
          do (let ((frames '()))           ; (parent element source)
               (dolist (p pages)
                 (clairn/dom:do-descendants (node (page-document p))
                   (when (and (clairn/dom:element-p node)
                              (eq (clairn/dom:element-namespace node) :html)
                              (string= (clairn/dom:element-local-name node) "iframe"))
                     (let ((source (static-frame-source node)))
                       (when source (push (list p node source) frames))))))
               (setf frames (nreverse frames))
               (let ((responses
                       (clairn/platform:pmap
                        (lambda (frame)
                          (destructuring-bind (parent element (kind value)) frame
                            (declare (ignore element))
                            (and (eq kind :url)
                                 (fetch-resource value
                                                 :referrer (page-url parent)
                                                 :headers '(("Sec-Fetch-Dest" . "iframe")
                                                            ("Sec-Fetch-Mode" . "navigate"))
                                                 :site-for-cookies (document-site-for-cookies
                                                                    (page-document parent))
                                                 :destination :iframe))))
                        frames)))
                 (setf pages '())
                 (loop for (parent element (kind value)) in frames
                       for response in responses
                       do (let ((frame
                                  (handler-case
                                      (if (eq kind :srcdoc)
                                          (let ((document (clairn/html:parse-html
                                                           value :url (clairn/url:parse-url "about:srcdoc"))))
                                            ;; (relative URLs go by the parent's base URL)
                                            (setf (getf (clairn/dom:node-plist document) :fallback-base)
                                                  (document-base-url (page-document parent))
                                                  (clairn/dom:document-mode document) :no-quirks)
                                            (make-static-frame-page parent element document))
                                          (when response
                                            (multiple-value-bind (html encoding content-type xml)
                                                (response-document-text response :frame t)
                                              (let* ((url (clairn/net:response-url response))
                                                     (document (if xml
                                                                   (frame-xml-document
                                                                    html url encoding content-type)
                                                                   (clairn/html:parse-html
                                                                    html :url url :encoding encoding))))
                                                (setf (clairn/dom:document-url document) url)
                                                (when (and content-type (not xml))
                                                  (setf (clairn/dom:document-content-type document)
                                                        content-type
                                                        (clairn/dom:document-mode document)
                                                        :no-quirks))
                                                (make-static-frame-page parent element document)))))
                                    ;; (a file to save, a document that fails: the frame stays empty)
                                    (error (e)
                                      (format *error-output* "~&; error while loading a frame: ~A~%" e)
                                      nil))))
                            (when frame (push frame pages))))
                 (setf pages (nreverse pages)))))
    page))

(defun scroll-frame-page (page x y)
  "Scroll the page of a frame (or one that no window shows) to X, Y as far
as its document goes, and fire scroll at it (as the top-level page does: SET-SCROLL).  True when it moved."
  (unless (page-boxes page) (page-flush page))
  (let* ((boxes (page-boxes page))
         (old-x (page-scroll-x page)) (old-y (page-scroll-y page))
         (min-x (if boxes (clairn/layout:viewport-min-scroll-x boxes) 0d0))
         (nx (max min-x (if boxes
                            (min (coerce x 'double-float)
                                 (+ min-x (- (clairn/layout:box-scroll-width boxes)
                                             (page-width page))))
                            (coerce x 'double-float))))
         (ny (max 0d0 (if boxes
                          (min (coerce y 'double-float)
                               (- (clairn/layout:box-scroll-height boxes) (page-height page)))
                          (coerce y 'double-float)))))
    (unless (and (= nx old-x) (= ny old-y))
      (setf (page-scroll-x page) nx (page-scroll-y page) ny)
      (request-redraw page)
      (when (page-window page)
        (clairn/script:notify-scroll (page-window page)))
      t)))

(defun root-page (page)
  "The top-level page that PAGE (perhaps the page of a frame) is in."
  (loop for parent = (getf (page-data page) :parent-page)
        while parent do (setf page parent))
  page)

(defun frame-xml-document (text url encoding content-type)
  "The document of a frame (without scripts) of the XML TEXT, read by the
XML parser: the report of its first error goes in it."
  (let* ((url (if (stringp url) (clairn/url:parse-url url) url))
         (document (multiple-value-bind (document errors)
                       (clairn/html:parse-xml text :url url :content-type content-type)
                     (when errors (clairn/html:insert-xml-error-report document errors))
                     document)))
    (setf (clairn/dom:document-encoding document) encoding)
    document))

(defun frame-response-document (page status headers body final)
  "The FRAME-RESPONSE of the host of PAGE: as the top-level page shows a
response (an image, text, HTML), but as Chrome shows them in a frame; a
file to save goes to the application (REQUEST-DOWNLOAD), and the frame stays."
  (let ((response (clairn/net:make-response :status status :headers headers
                                            :body (or body (make-octets 0)) :url final)))
    (handler-case (multiple-value-bind (html encoding content-type xml)
                      (response-document-text response :frame t)
                    (declare (ignore encoding))
                    (values :document html content-type xml))
      (download-response (c)
        (handler-case
            (let ((hook (page-hook (root-page page) :download)))
              (when hook
                (funcall hook (download-response-response c) (download-response-filename c))))
          (error (e)
            (format *error-output* "~&; download failed: ~A~%" e)))
        :download)
      (error (e)
        (format *error-output* "~&; error while reading the document of a frame: ~A~%" e)
        nil))))

;;; ---- loading

(defun load-page-with-scripts (response width height &key xml)
  "A PAGE for the fetched RESPONSE, its scripts run up to DOMContentLoaded.
XML: the response is an XML document shown as itself (LOAD-PAGE)."
  (let ((final (clairn/net:response-url response)))
    (multiple-value-bind (text encoding content-type) (if xml
                                                          (xml-response-text response)
                                                          (response-document-text response))
      (let* ((document (clairn/dom:make-document :url final :encoding encoding
                                                 :content-type (or content-type "text/html")))
             (loop (clairn/loop:make-event-loop))
             (page (make-page :url final :document document :response response
                              :encoding encoding :width width :height height
                              :scripting t :loop loop))
             (window (clairn/script:make-window document :host (make-page-host page)
                                                         :loop loop :url final)))
        (setf (page-window page) window)
        (when *initial-about-blank*
          (setf (getf (clairn/dom:node-plist document) :initial-about-blank) t))
        ;; its entry of the Navigation API (the browser keeps the entries:
        ;; *NAVIGATION-LOAD*)
        (destructuring-bind (&optional history kind target)
            (shiftf clairn/script:*navigation-load* nil)
          (clairn/script:navigation-init window history kind target))
        (note-client-window document window)
        (when *frame-restore*
          (clairn/script:restore-frame-entries window))
        ;; (a JSON document is in no-quirks mode, as Chrome's)
        (when content-type
          (setf (getf (clairn/dom:node-plist document) :parser-cannot-change-mode) t))
        ;; the window of the browsing context, before its scripts run (its
        ;; frames have none)
        (let ((context *page-context*))
          (when context
            (setf *page-context* nil)
            (clairn/script:attach-context window context)
            ;; (the initial about:blank of a popup: the controller of its opener)
            (when *initial-about-blank*
              (clairn/script:inherit-opener-controller window))))
        ;; (the sandbox of its Content-Security-Policy, its agent cluster)
        (clairn/script:apply-document-policies window (clairn/net:response-headers response))
        (when *document-referrer*
          (setf (getf (clairn/dom:node-plist document) :referrer) *document-referrer*))
        ;; an engine from the start: scripts may ask for styles while the
        ;; document is still being parsed
        (setf (page-engine page)
              (clairn/css:make-style-engine document :author-sheets '()
                                                     :width width :height height
                                                     :scripting t)
              (page-sheets-dirty page) t)
        ;; (the document timeline counts from where performance.now() does)
        (setf (clairn/css:engine-time-origin (page-engine page))
              (clairn/script:window-time-origin window))
        (ensure-animation-hook page)
        (handler-case
            (clairn/script:load-document-with-scripts
             window text :encoding encoding :form-state *restore-form-state*
             :xml (and xml (response-mime-type response))
             :prefetch (lambda (urls)
                         (clairn/platform:pmap
                          (lambda (url)
                            (fetch-resource url :referrer final :site-for-cookies final
                                                :destination :script))
                          urls)))
          (error (e)
            (format *error-output* "~&; error while loading scripts: ~A~%" e)))
        (setf (page-sheets-dirty page) t)
        (page-flush page)
        page))))

(defun attach-scriptless-window (page)
  "The window of PAGE.  A page without scripts gets one whose scripts do
not run, so that what the user does (form controls, selection, editing,
links) goes through it as with scripts: Chrome with JavaScript off."
  (or (page-window page)
      (let* ((loop (clairn/loop:make-event-loop))
             (window (clairn/script:make-window (page-document page)
                                                :host (make-page-host page) :loop loop
                                                :url (page-url page) :scripts nil)))
        (setf (page-loop page) loop
              (page-window page) window)
        (ensure-animation-hook page)
        window)))

(defun restore-scriptless-form-state (page)
  "The values of the form controls of PAGE, a page without scripts, as
they were when its history entry was left (*RESTORE-FORM-STATE*)."
  (when *restore-form-state*
    (clairn/script:restore-form-state (attach-scriptless-window page) *restore-form-state*)
    (page-flush page)))

(defun run-page-loop (page &key (max-ms 5000) until)
  "Drive the event loop of PAGE until it has nothing to do (at most
MAX-MS, or until the function UNTIL returns true), then bring the page up
to date."
  (when (page-loop page)
    (let ((start (clairn/platform:current-time-ms)))
      (loop repeat 4
            do (clairn/loop:run-until-idle
                (page-loop page)
                :max-ms (max 1 (- max-ms (- (clairn/platform:current-time-ms) start)))
                :until until)
               (unless (page-flush page) (return))
               (when (and until (funcall until)) (return))
               (when (>= (- (clairn/platform:current-time-ms) start) max-ms) (return)))))
  page)

(defun page-errors (page)
  "The messages of the uncaught exceptions of PAGE's scripts, oldest first."
  (and (page-window page)
       (reverse (clairn/script:window-errors (page-window page)))))

(defun page-eval (page source)
  "Run the script SOURCE in PAGE; its value as a string."
  (if (page-window page)
      (handler-case (clairn/script:window-eval-string (page-window page) source)
        (error (e) (format nil "error: ~A" e)))
      "error: the page has no scripting"))

(defun load-page-settled (url &key (width 1280) (height 720) (scripting t) (max-ms 8000))
  "LOAD-PAGE, then the event loop until it is idle; a navigation that the
scripts ask for meanwhile is followed."
  (let ((page (load-page url :width width :height height :scripting scripting)))
    (when scripting
      (loop repeat 5
            do (run-page-loop page :max-ms max-ms)
               (let ((pending (getf (page-data page) :pending-navigation)))
                 (unless pending (return))
                 (let ((next (handler-case
                                 (apply #'load-page (first pending)
                                        :width width :height height :scripting t
                                        (loop for (k v) on (rest pending) by #'cddr
                                              unless (member k '(:replace :download))
                                                append (list k v)))
                               ;; (a 204 or 205: the page stays)
                               (no-content-response () nil))))
                   (unless next
                     (remf (page-data page) :pending-navigation)
                     (return))
                   (clairn/script:destroy-window (page-window page))
                   (setf page next)))))
    page))
