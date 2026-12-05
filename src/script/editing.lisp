;;;; Editing the content of an element with contenteditable, as the user
;;;; does with the keyboard (as Chrome does).  The caret is the selection
;;;; of the window (getSelection()); the positions are DOM boundary points.

(defpackage :clairn/script/editing
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:host-editable-row-edge
                #:host-editable-vertical-caret #:host-flush-layout #:wdata #:window #:window-data
                #:window-focus #:window-host)
  (:import-from :clairn/script/binding #:unwrap #:with-window)
  (:import-from :clairn/script/node #:cd-replace #:cd-units #:exec-command #:in-main-document-p
                #:invalidate #:split-text)
  (:import-from :clairn/script/element #:focused-element)
  (:import-from :clairn/script/html #:control-value #:html-named-p #:input-type)
  (:import-from :clairn/script/range #:dom-range-end-node #:dom-range-end-offset
                #:dom-range-start-node #:dom-range-start-offset #:make-live-range #:point-compare
                #:range-collapsed-p #:range-delete-contents #:range-extract-contents
                #:selection-object #:selection-set #:selection-state-direction
                #:selection-state-range)
  (:import-from :clairn/script/interaction #:block-element-p #:caret-step #:delete-edit-selection
                #:edit-host-input #:edit-selection #:editing-host-p #:editing-key #:editing-type
                #:find-editing-host #:fire-input-event #:focus-editing-host #:insert-text-at-caret
                #:leaf-after #:leaf-before #:logical-arrow #:placeholder-br-p #:replace-selection #:set-caret
                #:set-edit-selection #:text-control-p #:word-end-after #:word-start-before)
  (:import-from :clairn/dom #:append-child #:child-count #:children #:clone-node #:connected-p
                #:contains-p #:do-descendants #:document #:element #:element-local-name #:element-p
                #:element-style #:get-attribute #:insert-before #:make-element #:make-text #:node #:node-document
                #:node-first-child #:node-index #:node-last-child #:node-next-sibling #:node-parent
                #:node-previous-sibling #:remove-attribute #:remove-node #:text #:text-p)
  (:import-from :clairn/js #:host-object-data #:js-string #:lisp-string)
  (:export #:editable-caret #:ensure-line-open #:point-before #:point-block
           #:user-select-in-editing-host))
(in-package :clairn/script/editing)

(defun editable-value-p (value)
  (and value (or (string= value "") (ascii-equal value "true")
                 (ascii-equal value "plaintext-only"))))

(defun editing-host-p (element)
  "True when ELEMENT is an editing host: its contenteditable makes it
editable and its parent is not."
  (and (element-p element)
       (editable-value-p (get-attribute element "contenteditable"))
       (not (let ((parent (node-parent element)))
              (and (element-p parent) (node-editable-p parent))))))

(defun node-editable-p (node)
  "True when NODE is inside an element whose contenteditable makes it editable."
  (loop for n = node then (node-parent n)
        while (element-p n)
        do (let ((value (get-attribute n "contenteditable")))
             (when value
               (return (editable-value-p value))))))

(defun selection-state-of-window ()
  (host-object-data (selection-object)))

(defun set-edit-selection (node offset &optional (end-node node) (end-offset offset) backward)
  "The selection (the caret when it is collapsed) is from NODE, OFFSET to
END-NODE, END-OFFSET now; BACKWARD: its focus is at the start."
  (let ((s (selection-state-of-window)))
    (selection-set s node offset end-node end-offset)
    (setf (selection-state-direction s)
          (cond ((and (eq node end-node) (= offset end-offset)) "none")
                (backward "backward")
                (t "forward")))
    (setf (wdata :caret-upstream) nil
          (wdata :caret-goal-x) nil)
    (invalidate-caret)))

(defun invalidate-caret ()
  (let ((focus (window-focus *window*)))
    (when (and focus (in-main-document-p focus))
      (invalidate :state focus))))

(defun edit-selection (host)
  "The selection in HOST: start node, offset, end node, offset and whether
it is backward.  When the selection is not in HOST, the caret goes to
the end of it."
  (let ((r (selection-state-range (selection-state-of-window))))
    (unless (and r (contains-p host (dom-range-start-node r))
                 (contains-p host (dom-range-end-node r)))
      (place-caret host :end)
      (setf r (selection-state-range (selection-state-of-window))))
    (values (dom-range-start-node r) (dom-range-start-offset r)
            (dom-range-end-node r) (dom-range-end-offset r)
            (string= (selection-state-direction (selection-state-of-window)) "backward"))))

(defun host-edge-point (host where)
  "The point at the start or the end (WHERE: :start, :end) of the text of HOST."
  (let ((leaf (if (eq where :start)
                  (leaf-after host host 0)
                  (leaf-before host host (child-count host)))))
    (cond ((and leaf (text-p leaf))
           (values leaf (if (eq where :start) 0 (length (cd-units leaf)))))
          (leaf
           (values (node-parent leaf) (if (eq where :start)
                                          (node-index leaf)
                                          (1+ (node-index leaf)))))
          (t (values host (if (eq where :start) 0 (child-count host)))))))

(defun place-caret (host where)
  "The caret goes to the start or the end (WHERE: :start, :end) of the text of HOST."
  (multiple-value-call #'set-edit-selection (host-edge-point host where)))

(defun focus-editing-host (host by-pointer)
  "HOST takes the focus: as Chrome, the caret goes to its start, or for a
click, where the click is (the browser then puts it there with the hit
test of the text, USER-SELECT-AT; here it goes to the end until then)."
  (let ((r (selection-state-range (selection-state-of-window))))
    (unless (and r (contains-p host (dom-range-start-node r)))
      (place-caret host (if by-pointer :end :start)))))

;;; ---- the structure: blocks and leaves

(defparameter *block-names*
  '("div" "p" "h1" "h2" "h3" "h4" "h5" "h6" "li" "ul" "ol" "blockquote" "pre" "section"
    "article" "header" "footer" "nav" "aside" "main" "table" "tr" "td" "th" "dl" "dt" "dd"
    "figure" "figcaption" "hr" "address" "form" "fieldset" "details" "summary"))

(defun block-element-p (node)
  (and (element-p node)
       (member (element-local-name node) *block-names* :test #'string=)))

(defun whitespace-between-blocks-p (node)
  "True for a text node of white space only next to a block (the line
breaks of the markup): it shows nothing."
  (and (text-p node)
       (every #'ascii-whitespace-p (cd-units node))
       (or (null (node-previous-sibling node)) (block-element-p (node-previous-sibling node))
           (null (node-next-sibling node)) (block-element-p (node-next-sibling node)))
       (or (block-element-p (node-previous-sibling node))
           (block-element-p (node-next-sibling node))
           (block-element-p (node-parent node)))))

(defun leaf-p (node)
  "True for what the caret passes: text with data, a line break, an image
or another element without content (a control)."
  (cond ((text-p node) (and (plusp (length (cd-units node)))
                            (not (whitespace-between-blocks-p node))))
        ((element-p node)
         (or (html-named-p node "br" "img" "input" "textarea" "select" "button" "video"
                           "canvas" "iframe" "svg" "hr")))
        (t nil)))

(defun deepest-last (node)
  (loop while (and (element-p node) (node-last-child node) (not (leaf-p node)))
        do (setf node (node-last-child node)))
  node)

(defun deepest-first (node)
  (loop while (and (element-p node) (node-first-child node) (not (leaf-p node)))
        do (setf node (node-first-child node)))
  node)

(defun leaf-before (host node offset)
  "The leaf before the point NODE, OFFSET in HOST, or NIL.  Second value:
true when a block starts or ends between them (they are in different lines)."
  (let ((crossed nil) (enter nil) (before nil))
    ;; ENTER: a node entered from its end; BEFORE: the point is just before it
    (cond ((and (text-p node) (plusp offset)) (return-from leaf-before (values node nil)))
          ((text-p node) (setf before node))
          ((plusp offset) (setf enter (nth (1- offset) (children node))))
          (t (when (eq node host) (return-from leaf-before nil))
             (when (block-element-p node) (setf crossed t))
             (setf before node)))
    (loop
      (cond (enter
             (cond ((leaf-p enter) (return (values enter crossed)))
                   ((and (element-p enter) (block-element-p enter)) (setf crossed t)))
             (if (and (element-p enter) (node-last-child enter))
                 (setf enter (node-last-child enter))
                 (setf before enter enter nil)))
            (t
             (let ((previous (node-previous-sibling before)))
               (if previous
                   (setf enter previous before nil)
                   (let ((parent (node-parent before)))
                     (when (or (null parent) (eq parent host)) (return nil))
                     (when (block-element-p parent) (setf crossed t))
                     (setf before parent)))))))))

(defun leaf-after (host node offset)
  "The leaf after the point NODE, OFFSET in HOST, or NIL.  Second value:
true when a block starts or ends between them."
  (let ((crossed nil) (enter nil) (after nil))
    (cond ((and (text-p node) (< offset (length (cd-units node))))
           (return-from leaf-after (values node nil)))
          ((text-p node) (setf after node))
          ((< offset (child-count node)) (setf enter (nth offset (children node))))
          (t (when (eq node host) (return-from leaf-after nil))
             (when (block-element-p node) (setf crossed t))
             (setf after node)))
    (loop
      (cond (enter
             (cond ((leaf-p enter) (return (values enter crossed)))
                   ((and (element-p enter) (block-element-p enter)) (setf crossed t)))
             (if (and (element-p enter) (node-first-child enter))
                 (setf enter (node-first-child enter))
                 (setf after enter enter nil)))
            (t
             (let ((next (node-next-sibling after)))
               (if next
                   (setf enter next after nil)
                   (let ((parent (node-parent after)))
                     (when (or (null parent) (eq parent host)) (return nil))
                     (when (block-element-p parent) (setf crossed t))
                     (setf after parent)))))))))

(defun point-block (host node)
  "The innermost block around NODE inside HOST, or HOST."
  (loop for n = (if (element-p node) node (node-parent node)) then (node-parent n)
        while (and n (not (eq n host)))
        do (when (block-element-p n) (return n))
        finally (return host)))

(defun block-empty-p (block)
  (do-descendants (d block t)
    (when (and (not (eq d block)) (leaf-p d) (not (html-named-p d "br")))
      (return nil))))

(defun placeholder-br-p (br)
  "True for a <br> that only holds an empty line open: the last leaf of its
block, after another <br> or alone."
  (let* ((host (or (find-editing-host br) (node-parent br)))
         (block (point-block host br)))
    (and (html-named-p br "br")
         (multiple-value-bind (after crossed) (leaf-after host (node-parent br) (1+ (node-index br)))
           (or (null after) crossed (not (contains-p block after))))
         (multiple-value-bind (before crossed)
             (leaf-before host (node-parent br) (node-index br))
           (or (null before) crossed (not (contains-p block before))
               (html-named-p before "br"))))))

(defun find-editing-host (node)
  (loop for n = node then (node-parent n)
        while (element-p n)
        do (when (editing-host-p n) (return n))))

(defun point-before (node)
  (values (node-parent node) (node-index node)))

(defun point-after (node)
  (values (node-parent node) (1+ (node-index node))))

;;; ---- the edits

(defun delete-edit-selection (host)
  "Remove what is selected in HOST; the caret is where it was.  True when
something was selected.  As Chrome, when the selection goes from one block
to another, the line after it joins the line where it starts."
  (multiple-value-bind (sn so en eo) (edit-selection host)
    (unless (and (eq sn en) (= so eo))
      (let ((r (make-live-range sn so en eo))
            (end-block (point-block host en)))
        (range-delete-contents r)
        ;; (the caret stays at the start, as Chrome, not after the start
        ;; node's ancestor where the range goes)
        (if (connected-p sn)
            (set-edit-selection sn so)
            (set-edit-selection (dom-range-start-node r) (dom-range-start-offset r)))
        (unless (eq (point-block host sn) end-block)
          (join-lines-after-delete host end-block))
        (let ((block (point-block host (edit-selection host))))
          (when (and (not (eq block host)) (block-empty-p block)
                     (null (find-if (lambda (c) (html-named-p c "br")) (children block))))
            (append-child block (make-element (node-document host) "br"))))
        t))))

(defun join-lines-after-delete (host end-block)
  "After a selection from one block to END-BLOCK was removed: the line
after the caret joins the line of the caret (END-BLOCK goes when nothing
is left in it)."
  (multiple-value-bind (node offset) (edit-selection host)
    ;; the text node left empty at the start goes (with the inline
    ;; elements it leaves empty)
    (when (and (text-p node) (zerop (length (cd-units node))) (node-parent node))
      (let ((top node))
        (loop for parent = (node-parent top)
              while (and parent (not (eq parent host)) (not (block-element-p parent))
                         (= (child-count parent) 1) (not (leaf-p parent)))
              do (setf top parent))
        (let ((empty node))
          (multiple-value-setq (node offset) (point-before top))
          (remove-empty-inline empty host)
          (set-edit-selection node offset))))
    (when (and (not (eq end-block host)) (node-parent end-block)
               (not (contains-p end-block node)) (block-empty-p end-block))
      (remove-node end-block))
    (multiple-value-bind (leaf crossed) (leaf-after host node offset)
      (when (and leaf crossed)
        (multiple-value-bind (before before-crossed) (leaf-before host node offset)
          (multiple-value-bind (ln lo) (if (text-p leaf) (values leaf 0) (point-before leaf))
            (if (and before (not before-crossed))
                (merge-into-previous host ln lo before)
                (move-line-to-point host ln lo node offset))))))))

(defun move-line-to-point (host node offset to to-offset)
  "The line of the point NODE, OFFSET (at its start) moves to the point
TO, TO-OFFSET, where its line has nothing before it."
  (let* ((block (point-block host node))
         (moving (inline-run block node offset)))
    (when (text-p to)
      (multiple-value-setq (to to-offset) (point-after to)))
    (let ((reference (nth to-offset (children to))))
      (loop while (and reference (member reference moving))
            do (setf reference (node-next-sibling reference)))
      (when (and moving (html-named-p (lastcar moving) "br"))
        (remove-node (lastcar moving))
        (setf moving (butlast moving)))
      (dolist (n moving)
        (insert-before to n reference))
      (when (and (not (eq block host)) (node-parent block) (block-empty-p block)
                 (not (contains-p block to)))
        (remove-node block))
      (cond ((null moving) (set-edit-selection to (min to-offset (child-count to))))
            ((text-p (first moving))
             (set-edit-selection (first moving) 0)
             (keep-edge-spaces host (first moving)))
            (t (multiple-value-call #'set-edit-selection (point-before (first moving))))))))

(defun insert-text-at-caret (host text &key raw)
  "Insert TEXT at the caret of HOST (over the selection).  RAW: the spaces
around it are left as they are (a drop sets them itself)."
  (delete-edit-selection host)
  (multiple-value-bind (node offset) (edit-selection host)
    (let ((units (js-string text)))
      ;; a placeholder line break after the caret gives way to the text
      (let ((next (multiple-value-bind (leaf crossed) (leaf-after host node offset)
                    (and leaf (not crossed) leaf))))
        (when (and next (html-named-p next "br") (placeholder-br-p next))
          (remove-node next)))
      ;; at the start of a text node that follows another: the end of that one
      (when (and (text-p node) (zerop offset) (text-p (node-previous-sibling node)))
        (setf node (node-previous-sibling node) offset (length (cd-units node))))
      (unless (text-p node)
        ;; into the text next to the point, or a new text node
        (let* ((kids (children node))
               (previous (and (plusp offset) (nth (1- offset) kids)))
               (next (nth offset kids)))
          (cond ((text-p previous) (setf node previous offset (length (cd-units previous))))
                ((text-p next) (setf node next offset 0))
                (t (let ((new (make-text (node-document host) "")))
                     (insert-before node new next)
                     (setf node new offset 0))))))
      ;; as Chrome: a space that would collapse is a no-break space, and
      ;; one that is followed by text again is a space
      (let* ((data (cd-units node))
             (nbsp (code-char #xA0))
             (space-p (lambda (c) (or (char= c #\Space) (char= c nbsp)))))
        (when (and (not raw) (string= units " ")
                   (or (zerop offset) (funcall space-p (char data (1- offset)))
                       (>= offset (length data))
                       (funcall space-p (char data offset))))
          (setf units (string nbsp)))
        (when (and (not raw) (plusp offset) (char= (char data (1- offset)) nbsp)
                   (not (string= units (string nbsp)))
                   (or (= offset 1) (not (funcall space-p (char data (- offset 2))))))
          (cd-replace node (1- offset) 1 " "))
        (when (and (not raw) (< (1+ offset) (length data)) (char= (char data offset) nbsp)
                   (not (funcall space-p (char data (1+ offset))))
                   (not (string= units (string nbsp))))
          (cd-replace node offset 1 " ")))
      (cd-replace node offset 0 units)
      (set-edit-selection node (+ offset (length units))))))

(defun remove-empty-inline (node host)
  "NODE is an empty text node, or an inline element left empty: it goes,
with the inline elements around it that it leaves empty."
  (loop while (and node (not (eq node host)) (not (block-element-p node))
                   (node-parent node)
                   (if (text-p node)
                       (zerop (length (cd-units node)))
                       (and (element-p node) (null (node-first-child node))
                            (not (leaf-p node)))))
        do (let ((parent (node-parent node)))
             (remove-node node)
             (setf node parent))))

(defun ensure-line-open (block)
  "A block left without anything to show gets a <br>, as Chrome does, so
that its line stays."
  (when (and (element-p block) (block-empty-p block)
             (null (find-if (lambda (d) (html-named-p d "br")) (children block))))
    (append-child block (make-element (node-document block) "br"))))

(defun inline-run (host node offset)
  "The children of HOST that make the line of the point NODE, OFFSET (it
is in the inline content of HOST, at the start of a line): up to the
next block, or to a <br> (with it)."
  (let ((top (if (eq node host)
                 (nth offset (children host))
                 (loop for n = node then (node-parent n)
                       until (eq (node-parent n) host)
                       finally (return n)))))
    (loop for n = top then (node-next-sibling n)
          while (and n (not (block-element-p n)))
          collect n
          until (html-named-p n "br"))))

(defun merge-into-previous (host node offset leaf)
  "Backspace at the start of a line: the line of the point NODE, OFFSET
joins the line before, which ends with LEAF (a <br> there goes)."
  (let* ((block (point-block host node))
         (leaf-block (point-block host leaf))
         ;; (only the first line of a block: what is after a <br> stays)
         (moving (inline-run block node offset))
         (after (loop for n = leaf then (node-parent n)
                      until (or (null (node-parent n)) (eq (node-parent n) leaf-block))
                      finally (return n)))
         (reference (node-next-sibling after))
         (caret nil))
    (loop while (and reference (member reference moving))
          do (setf reference (node-next-sibling reference)))
    (cond ((text-p leaf) (setf caret (list leaf (length (cd-units leaf)))))
          ((html-named-p leaf "br")
           (when (eq reference leaf) (setf reference (node-next-sibling leaf)))
           (when (eq after leaf) (setf after nil))
           (remove-node leaf))
          (t (setf caret (multiple-value-list (point-after leaf)))))
    ;; a <br> at the end of the line that moves goes: the line ends there now
    (when (and moving (html-named-p (lastcar moving) "br"))
      (remove-node (lastcar moving))
      (setf moving (butlast moving)))
    (dolist (n moving)
      (insert-before leaf-block n reference))
    (unless caret
      (setf caret (if moving
                      (if (text-p (first moving))
                          (list (first moving) 0)
                          (multiple-value-list (point-before (first moving))))
                      (list leaf-block (if reference (node-index reference)
                                           (child-count leaf-block))))))
    (when (and (not (eq block host)) (node-parent block) (block-empty-p block)
               (not (contains-p block leaf-block)))
      (remove-node block))
    ;; the line of a block came among inline content: a <br> ends it
    (let ((next (and moving (node-next-sibling (lastcar moving)))))
      (when (and (not (eq block host)) next (not (block-element-p next))
                 (not (html-named-p next "br")))
        (insert-before leaf-block (make-element (node-document host) "br") next)))
    (unless (eq leaf-block host) (ensure-line-open leaf-block))
    (when (and (text-p leaf) moving (text-p (first moving))
               (eq (node-next-sibling leaf) (first moving)))
      (join-text-with-next leaf))
    (apply #'set-edit-selection caret)))

(defun join-text-with-next (text)
  "The text node after TEXT becomes part of it.  As Chrome, a space at the
end of TEXT before a space becomes a no-break space, so that it stays."
  (let* ((next (node-next-sibling text))
         (units (cd-units text))
         (more (cd-units next))
         (end (length units)))
    (when (and (plusp end) (plusp (length more))
               (char= (char units (1- end)) #\Space) (char= (char more 0) #\Space))
      (cd-replace text (1- end) 1 (string (code-char #xA0))))
    (cd-replace text end 0 (lisp-string more))
    (remove-node next)))

(defun keep-edge-spaces (host text)
  "As Chrome: a space at the start or the end of a line in the text node
TEXT is a no-break space, so that it does not collapse."
  (when (and (node-parent text) (plusp (length (cd-units text))))
    (let ((nbsp (string (code-char #xA0)))
          (caret (multiple-value-list (edit-selection host))))
      (let ((units (cd-units text)))
        (when (and (char= (char units (1- (length units))) #\Space)
                   (multiple-value-bind (after crossed)
                       (leaf-after host text (length units))
                     (or (null after) crossed (html-named-p after "br"))))
          (cd-replace text (1- (length units)) 1 nbsp)))
      (let ((units (cd-units text)))
        (when (and (char= (char units 0) #\Space)
                   (multiple-value-bind (before crossed) (leaf-before host text 0)
                     (or (null before) crossed (html-named-p before "br"))))
          (cd-replace text 0 1 nbsp)))
      (apply #'set-edit-selection caret))))

(defun remove-between-texts (node)
  "Remove NODE; the text nodes on its two sides become one.  The caret
goes where NODE was (at the end of the text before it)."
  (let ((previous (node-previous-sibling node))
        (next (node-next-sibling node)))
    (multiple-value-bind (p i) (point-before node)
      (remove-node node)
      (cond ((text-p previous)
             (let ((end (length (cd-units previous))))
               (when (text-p next)
                 (cd-replace previous end 0 (lisp-string (cd-units next)))
                 (remove-node next))
               (set-edit-selection previous end)))
            (t (set-edit-selection p i))))))

(defun delete-backward (host &optional word)
  "Backspace in HOST: the character before the caret, the line break, or
the start of the line, which joins the line before.  WORD: Ctrl+Backspace,
the word before the caret (in its text node)."
  (unless (delete-edit-selection host)
    (multiple-value-bind (node offset) (edit-selection host)
      (multiple-value-bind (leaf crossed) (leaf-before host node offset)
        (cond ((null leaf) nil)
              (crossed (merge-into-previous host node offset leaf))
              ((text-p leaf)
               (let* ((units (cd-units leaf))
                      (end (if (eq leaf node) offset (length units)))
                      (start (if word
                                 (word-start-before units end)
                                 (caret-step units end :back))))
                 (cd-replace leaf start (- end start) "")
                 (set-edit-selection leaf start)
                 (keep-edge-spaces host leaf)
                 (when (zerop (length (cd-units leaf)))
                   (multiple-value-bind (p i) (point-before leaf)
                     (set-edit-selection p i)
                     (let ((block (point-block host leaf)))
                       (remove-empty-inline leaf host)
                       (ensure-line-open block))))))
              (t
               (let ((block (point-block host leaf))
                     (br (html-named-p leaf "br")))
                 (remove-between-texts leaf)
                 ;; the <br> that held the line open after it is no longer needed
                 (when br
                   (multiple-value-bind (p i) (edit-selection host)
                     (multiple-value-bind (next crossed) (leaf-after host p i)
                       (let ((before (leaf-before host p i)))
                         (when (and next (not crossed) (html-named-p next "br")
                                    before (not (html-named-p before "br"))
                                    (placeholder-br-p next))
                           (remove-node next))))))
                 (ensure-line-open block))))))))

(defun delete-forward (host &optional word)
  "Delete in HOST: the character after the caret, or the line after joins
this one.  WORD: Ctrl+Delete, the word after the caret (in its text node)."
  (unless (delete-edit-selection host)
    (multiple-value-bind (node offset) (edit-selection host)
      (multiple-value-bind (leaf crossed) (leaf-after host node offset)
        (when (and leaf (not crossed) (html-named-p leaf "br") (placeholder-br-p leaf))
          ;; an empty line: the next line comes up into it
          (multiple-value-bind (next next-crossed)
              (multiple-value-call #'leaf-after host (point-after leaf))
            (declare (ignore next-crossed))
            (when next
              (multiple-value-call #'merge-into-previous host
                (if (text-p next) (values next 0) (point-before next))
                leaf))
            (return-from delete-forward)))
        (cond ((null leaf) nil)
              (crossed
               ;; as Backspace at the start of the next line
               (let ((before (leaf-before host node offset)))
                 (when before
                   (multiple-value-call #'merge-into-previous host
                     (if (text-p leaf) (values leaf 0) (point-before leaf))
                     before))))
              ((text-p leaf)
               (let* ((units (cd-units leaf))
                      (start (if (eq leaf node) offset 0))
                      (end (if word
                               (word-end-after units start)
                               (caret-step units start :forward))))
                 (cd-replace leaf start (- end start) "")
                 (set-edit-selection leaf start)
                 (keep-edge-spaces host leaf)
                 (when (zerop (length (cd-units leaf)))
                   (multiple-value-bind (p i) (point-before leaf)
                     (set-edit-selection p i)
                     (let ((block (point-block host leaf)))
                       (remove-empty-inline leaf host)
                       (ensure-line-open block))))))
              (t
               (let ((block (point-block host leaf)))
                 (remove-between-texts leaf)
                 (ensure-line-open block))))))))

(defun insert-line-break (host)
  "Shift+Enter: a <br> at the caret (two at the end of a line, as Chrome,
the second holding the new line open)."
  (delete-edit-selection host)
  (multiple-value-bind (node offset) (edit-selection host)
    (let ((br (make-element (node-document host) "br")))
      (cond ((text-p node)
             (cond ((zerop offset) (insert-before (node-parent node) br node))
                   ((>= offset (length (cd-units node)))
                    (insert-before (node-parent node) br (node-next-sibling node)))
                   (t (split-text node offset)
                      (insert-before (node-parent node) br (node-next-sibling node)))))
            (t (insert-before node br (nth offset (children node)))))
      (multiple-value-bind (after crossed)
          (leaf-after host (node-parent br) (1+ (node-index br)))
        (when (or (null after) crossed)
          (insert-before (node-parent br) (make-element (node-document host) "br")
                         (node-next-sibling br))))
      (multiple-value-call #'set-edit-selection (point-after br)))))

(defun insert-paragraph (host)
  "Enter: the line is split at the caret; what follows goes into a new
<div> (a copy of the block the caret is in), as Chrome."
  (delete-edit-selection host)
  (multiple-value-bind (node offset) (edit-selection host)
    (when (and (eq (point-block host node) host)
               (multiple-value-bind (before crossed) (leaf-before host node offset)
                 (or (null before) crossed)))
      ;; at the start of a line of HOST's own text: an empty line before it
      (let ((top (if (eq node host)
                     (nth offset (children host))
                     (loop for n = node then (node-parent n)
                           until (eq (node-parent n) host)
                           finally (return n))))
            (div (make-element (node-document host) "div")))
        (append-child div (make-element (node-document host) "br"))
        (insert-before host div top)
        (multiple-value-call #'set-edit-selection
          (if (text-p node) (values node offset) (point-after div)))
        (return-from insert-paragraph)))
    (let* ((document (node-document host))
           (block (point-block host node))
           (new (if (eq block host)
                    (make-element document "div")
                    (let ((copy (clone-node block nil)))
                      (remove-attribute copy "id")
                      copy)))
           (end-parent nil) (end-offset 0))
      (if (eq block host)
          ;; the inline content of HOST up to the next block or <br>
          (let* ((top (loop for n = node then (node-parent n)
                            until (or (eq n host) (eq (node-parent n) host))
                            finally (return n)))
                 (stop (if (eq top host)
                           (nth offset (children host))
                           (loop for n = (node-next-sibling top) then (node-next-sibling n)
                                 while (and n (not (block-element-p n)))
                                 finally (return n)))))
            (setf end-parent host
                  end-offset (if stop (node-index stop) (child-count host))))
          (setf end-parent block end-offset (child-count block)))
      (let* ((r (make-live-range node offset end-parent end-offset))
             (fragment (range-extract-contents r)))
        ;; the empty text left at the cut
        (dolist (d (let ((list '()))
                     (do-descendants (d fragment) (when (and (text-p d) (zerop (length (cd-units d))))
                                                    (push d list)))
                     list))
          (remove-node d))
        (append-child new fragment)
        (if (eq block host)
            (insert-before host new (nth end-offset (children host)))
            (insert-before (node-parent block) new (node-next-sibling block)))
        (when (not (eq block host)) (ensure-line-open block))
        (when (eq block host)
          ;; the line before keeps its height
          (multiple-value-bind (before crossed) (leaf-before host host (node-index new))
            (when (or (null before) crossed)
              (insert-before host (make-element document "br") new))))
        (ensure-line-open new)
        ;; the spaces at the cut would collapse
        (let ((last (leaf-before host (node-parent new) (node-index new))))
          (when (text-p last) (keep-edge-spaces host last)))
        (let ((first (leaf-after new new 0)))
          (when (text-p first) (keep-edge-spaces host first)))
        (let ((first (leaf-after new new 0)))
          (cond ((and first (text-p first)) (set-edit-selection first 0))
                (first (multiple-value-call #'set-edit-selection (point-before first)))
                (t (set-edit-selection new 0))))))))

;;; ---- moving the caret

(defun caret-point-moved (host node offset key)
  "Where KEY (:left :right :home :end) moves the point NODE, OFFSET in HOST."
  (ecase key
    (:left
     (multiple-value-bind (leaf crossed) (leaf-before host node offset)
       (cond ((null leaf) (values node offset))
             ((text-p leaf)
              (let ((end (if (eq leaf node) offset (length (cd-units leaf)))))
                (if crossed
                    (values leaf end)
                    (values leaf (caret-step (cd-units leaf) end :back)))))
             (crossed (point-after leaf))
             (t (point-before leaf)))))
    (:right
     (multiple-value-bind (leaf crossed) (leaf-after host node offset)
       (cond ((null leaf) (values node offset))
             ((text-p leaf)
              (let ((start (if (eq leaf node) offset 0)))
                (if crossed
                    (values leaf start)
                    (values leaf (caret-step (cd-units leaf) start :forward)))))
             (crossed (point-before leaf))
             (t (point-after leaf)))))
    ((:home :end)
     ;; to the ends of the line: up to a <br> or a block
     (let ((n node) (o offset))
       (loop
         (multiple-value-bind (leaf crossed)
             (if (eq key :home) (leaf-before host n o) (leaf-after host n o))
           (when (or (null leaf) crossed (html-named-p leaf "br"))
             (return))
           (if (text-p leaf)
               (setf n leaf o (if (eq key :home) 0 (length (cd-units leaf))))
               (multiple-value-setq (n o)
                 (if (eq key :home) (point-before leaf) (point-after leaf))))))
       (values n o)))))

(defun move-edit-caret (host key &key shift ctrl)
  "An arrow key, Home or End in the editing host HOST: the caret moves
(Ctrl: by word, or to the start or end of all the text), or with Shift
the selection grows or shrinks at its moving end."
  (multiple-value-bind (sn so en eo backward) (edit-selection host)
    (let ((collapsed (and (eq sn en) (= so eo))))
      (multiple-value-bind (an ao mn mo)
          (if backward (values en eo sn so) (values sn so en eo))
        (cond ((and (not shift) (not collapsed) (not ctrl) (eq key :left))
               (set-edit-selection sn so))
              ((and (not shift) (not collapsed) (not ctrl) (eq key :right))
               (set-edit-selection en eo))
              (t
               ;; (Ctrl+Left and Ctrl+Right go from the start, the end of a selection)
               (when (and ctrl (not shift) (not collapsed) (member key '(:left :right)))
                 (if (eq key :left)
                     (setf mn sn mo so)
                     (setf mn en mo eo)))
               (multiple-value-bind (n o upstream goal-x) (edit-point-moved host mn mo key ctrl)
                 (cond ((not shift) (set-edit-selection n o))
                       ((> (point-compare an ao n o) 0) (set-edit-selection n o an ao t))
                       (t (set-edit-selection an ao n o)))
                 (when upstream
                   (setf (wdata :caret-upstream) (cons n o)))
                 (when goal-x
                   (setf (wdata :caret-goal-x) (list goal-x n o))))))))))

(defun caret-upstream-p (node offset &optional (window *window*))
  "True when the caret at the point NODE, OFFSET belongs to the end of the
line before it (where a line wraps): it is drawn there, not at the start
of the next line."
  (let ((upstream (wdata :caret-upstream window)))
    (and upstream (eq (car upstream) node) (eql (cdr upstream) offset))))

(defun edit-point-moved (host node offset key ctrl)
  "Where KEY (:left :right :home :end :up :down; CTRL: by word, or to the
ends of the text) moves the point NODE, OFFSET in HOST.  Values: the
point, true when the caret belongs to the end of the line before it, and
the x that Up and Down go by (the next of them keeps it)."
  (ecase key
    ((:left :right)
     (if ctrl
         (edit-word-moved host node offset key)
         (caret-point-moved host node offset key)))
    ((:home :end)
     (if ctrl
         (host-edge-point host (if (eq key :home) :start :end))
         (edit-row-moved host node offset key)))
    ((:up :down) (edit-row-moved host node offset key))))

(defun caret-anchor (host node offset)
  "The place where the caret at the point NODE, OFFSET of HOST is drawn:
a text node and an offset in its data, or a leaf element and 0 (before
it) or 1 (after it).  NIL when HOST has no leaf."
  (if (text-p node)
      (values node offset)
      (flet ((after-end (leaf)
               (if (text-p leaf) (values leaf (length (cd-units leaf))) (values leaf 1))))
        (multiple-value-bind (after crossed) (leaf-after host node offset)
          (if (and after (not crossed))
              (values after 0)
              (multiple-value-bind (before crossed-before) (leaf-before host node offset)
                (cond ((and before (not crossed-before)) (after-end before))
                      (after (values after 0))
                      (before (after-end before))
                      (t nil))))))))

(defun anchor-point (node offset)
  "The point of the place NODE, OFFSET (as CARET-ANCHOR gives it)."
  (cond ((text-p node) (values node offset))
        ((eql offset 0) (point-before node))
        (t (point-after node))))

(defun edit-row-moved (host node offset key)
  "Up, Down, Home or End (KEY) from the point NODE, OFFSET in HOST, as
Chrome by the lines as drawn: the values of EDIT-POINT-MOVED.  Without a
layout, Home and End go to the ends of the line of the text and Up and
Down do not move."
  (let* ((window-host (window-host *window*))
         (goal (wdata :caret-goal-x))
         (goal-x (and goal (eq (second goal) node) (eql (third goal) offset) (first goal)))
         (upstream (caret-upstream-p node offset))
         (vertical (member key '(:up :down))))
    (funcall (host-flush-layout window-host))
    (multiple-value-bind (anchor anchor-offset) (caret-anchor host node offset)
      (multiple-value-bind (n o x u)
          (cond ((null anchor) nil)
                (vertical
                 (funcall (host-editable-vertical-caret window-host)
                          host anchor anchor-offset upstream key goal-x))
                (t
                 ;; (Home and End: the node, the offset and the affinity)
                 (multiple-value-bind (n o u)
                     (funcall (host-editable-row-edge window-host)
                              host anchor anchor-offset upstream key)
                   (values n o nil u))))
        (cond ((member n '(:start :end))
               (multiple-value-bind (n o) (host-edge-point host n)
                 (values n o nil x)))
              (n (multiple-value-bind (n o) (anchor-point n o)
                   (values n o u x)))
              (vertical (values node offset nil nil))
              (t (caret-point-moved host node offset key)))))))

;;; ---- moving by words: the text of the editing host

(defparameter *line-separator* (code-char 0)
  "What stands for the end of a line in HOST-TEXT: Ctrl+Left and
Ctrl+Right stop at it as at a punctuation character (as Chrome).")

(defun host-text (host)
  "The text of the leaves of HOST in order, *LINE-SEPARATOR* between
lines (an image or a control is U+FFFC).  Second value: a list (LEAF
START END) for each leaf, where it is in the text."
  (let ((leaves '()) (position 0) (node host) (offset 0) (first t))
    (values
     (with-output-to-string (out)
       (loop
         (multiple-value-bind (leaf crossed) (leaf-after host node offset)
           (unless leaf (return))
           (when (and crossed (not first))
             (write-char *line-separator* out)
             (incf position))
           (setf first nil)
           (let ((start position))
             (cond ((text-p leaf)
                    (write-string (cd-units leaf) out)
                    (incf position (length (cd-units leaf))))
                   ((html-named-p leaf "br")
                    ;; (a <br> at the end of a block makes no line)
                    (multiple-value-bind (after crossed-after)
                        (leaf-after host (node-parent leaf) (1+ (node-index leaf)))
                      (when (and after (not crossed-after))
                        (write-char *line-separator* out)
                        (incf position))))
                   (t (write-char (code-char #xFFFC) out)
                      (incf position)))
             (push (list leaf start position) leaves))
           (if (text-p leaf)
               (setf node leaf offset (length (cd-units leaf)))
               (multiple-value-setq (node offset) (point-after leaf))))))
     (nreverse leaves))))

(defun host-text-index (host leaves node offset)
  "The index in the text of HOST (HOST-TEXT gave LEAVES) of the point NODE, OFFSET."
  (flet ((start-of (leaf) (second (assoc leaf leaves)))
         (end-of (leaf) (third (assoc leaf leaves))))
    (if (and (text-p node) (assoc node leaves))
        (+ (start-of node) (min offset (length (cd-units node))))
        (multiple-value-bind (after crossed) (leaf-after host node offset)
          (if (and after (not crossed))
              (start-of after)
              (multiple-value-bind (before crossed-before) (leaf-before host node offset)
                (cond ((and before (not crossed-before)) (end-of before))
                      (after (start-of after))
                      (before (end-of before))
                      (t 0))))))))

(defun host-text-point (leaves index)
  "The point at INDEX in the text of an editing host (HOST-TEXT gave
LEAVES); where two texts meet, at the end of the first (as Chrome).  NIL
when there is none."
  (dolist (entry leaves nil)
    (destructuring-bind (leaf start end) entry
      (cond ((text-p leaf)
             (when (<= start index end)
               (return (values leaf (- index start)))))
            ((= index start) (return (point-before leaf)))
            ((and (= index end) (not (html-named-p leaf "br")))
             (return (point-after leaf)))))))

(defun edit-word-moved (host node offset key)
  "Ctrl+Left or Ctrl+Right (KEY :left, :right) from the point NODE,
OFFSET in HOST: as Chrome, to the start of the word before, the end of
the word after; the end of a line is a stop of its own."
  (multiple-value-bind (text leaves) (host-text host)
    (let* ((index (host-text-index host leaves node offset))
           (to (if (eq key :left) (word-start-before text index) (word-end-after text index))))
      (multiple-value-bind (n o) (host-text-point leaves to)
        (if n (values n o) (values node offset))))))

(defun editable-caret (window)
  "Where the caret of the editing host that has the focus in WINDOW is
drawn (the selection is collapsed in it): a text node and an offset in
its data, or an element and 0 (before it) or 1 (after it; the host
itself when it has no leaf), and true when the caret is drawn at the end
of the line before it.  NIL when there is no such caret."
  (let* ((host (focused-element window))
         (object (gethash :selection (window-data window)))
         (r (and object (selection-state-range (unwrap object)))))
    (when (and host (editing-host-p host) r (range-collapsed-p r)
               (contains-p host (dom-range-start-node r)))
      (let ((node (dom-range-start-node r)) (offset (dom-range-start-offset r)))
        (multiple-value-bind (anchor anchor-offset) (caret-anchor host node offset)
          (if anchor
              (values anchor anchor-offset (caret-upstream-p node offset window))
              (values host 0 nil)))))))

;;; ---- the user's input

(defun edit-host-input (host input-type data function &optional transfer)
  "The user edits HOST: beforeinput (it can be canceled), FUNCTION does
the edit, and input.  TRANSFER: their dataTransfer."
  (when (fire-input-event host "beforeinput" input-type data transfer)
    (funcall function)
    (fire-input-event host "input" input-type data transfer))
  t)

(defun logical-arrow (host key)
  "The arrow KEY as it moves the caret in the editing host or the text
control HOST, as in a horizontal line: in a vertical writing mode (as
Chrome), Up and Down go along the line (as Left and Right) and Left and
Right go to the line before or after (vertical-rl: Left to the next one,
as Down; sideways-lr: Up goes forward, as Right)."
  (funcall (host-flush-layout (window-host *window*)))
  (let* ((style (element-style host))
         (mode (and style (svref style clairn/css:+writing-mode+))))
    (if (and mode (clairn/css:vertical-writing-mode-p mode)
             (member key '(:left :right :up :down)))
        (let ((lr (member mode '(:vertical-lr :sideways-lr)))
              ;; (sideways-lr: the line goes up)
              (up (eq mode :sideways-lr)))
          (ecase key
            (:up (if up :right :left))
            (:down (if up :left :right))
            (:left (if lr :up :down))
            (:right (if lr :down :up))))
        key)))

(defun editing-key (host key &key ctrl shift alt meta)
  "KEY in the editing host HOST.  True when it took it."
  (declare (ignore alt meta))
  (case key
    (:backspace (edit-host-input host (if ctrl "deleteWordBackward" "deleteContentBackward") nil
                                 (lambda () (delete-backward host ctrl))))
    (:delete (edit-host-input host (if ctrl "deleteWordForward" "deleteContentForward") nil
                              (lambda () (delete-forward host ctrl))))
    ((:return :enter)
     (if shift
         (edit-host-input host "insertLineBreak" nil (lambda () (insert-line-break host)))
         (edit-host-input host "insertParagraph" nil (lambda () (insert-paragraph host)))))
    ((:left :right :home :end :up :down)
     (move-edit-caret host (logical-arrow host key) :shift shift :ctrl ctrl)
     t)
    (:a (when ctrl
          (set-edit-selection host 0 host (child-count host))
          t))
    (t nil)))

(defun editing-type (host text)
  (edit-host-input host "insertText" text (lambda () (insert-text-at-caret host text))))

(defun exec-command (document command value)
  "document.execCommand: the commands of editing at the focused element
(an editing host or a text control).  True when it was done."
  (declare (ignore document))
  (let ((focus (focused-element *window*))
        (command (ascii-downcase command)))
    (cond ((null focus) nil)
          ((text-control-p focus)
           (cond ((string= command "inserttext")
                  (replace-selection focus value "insertText" value)
                  t)
                 ((string= command "delete")
                  (replace-selection focus "" "deleteContentBackward" nil :delete :back)
                  t)
                 ((string= command "forwarddelete")
                  (replace-selection focus "" "deleteContentForward" nil :delete :forward)
                  t)
                 ((string= command "selectall")
                  (set-caret focus 0 (length (js-string (control-value focus))))
                  t)))
          ((and (element-p focus) (editing-host-p focus))
           (flet ((run (input-type data function)
                    ;; (no beforeinput for a command, as Chrome)
                    (funcall function)
                    (fire-input-event focus "input" input-type data)
                    t))
             (cond ((string= command "inserttext")
                    (run "insertText" value (lambda () (insert-text-at-caret focus value))))
                   ((string= command "delete")
                    (run "deleteContentBackward" nil (lambda () (delete-backward focus))))
                   ((string= command "forwarddelete")
                    (run "deleteContentForward" nil (lambda () (delete-forward focus))))
                   ((string= command "insertparagraph")
                    (run "insertParagraph" nil (lambda () (insert-paragraph focus))))
                   ((string= command "insertlinebreak")
                    (run "insertLineBreak" nil (lambda () (insert-line-break focus))))
                   ((string= command "selectall")
                    (set-edit-selection focus 0 focus (child-count focus))
                    t))))
          (t nil))))

(defun user-select-in-editing-host (window node text)
  "The user pressed at NODE, and the text nearest to there is TEXT (or
NIL).  When NODE is in an editing host and TEXT is not, the caret goes to
the start of the host (as Chrome: a click in an empty contenteditable
puts the caret in it).  True when it did."
  (let ((host (and node (find-editing-host (if (element-p node) node (node-parent node))))))
    (when (and host (not (and text (contains-p host text))))
      (with-window (window)
        (setf (wdata :select-word window) nil)
        (place-caret host :start))
      t)))
