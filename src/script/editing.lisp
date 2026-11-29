;;;; Editing the content of an element with contenteditable, as the user
;;;; does with the keyboard (as Chrome does).  The caret is the selection
;;;; of the window (getSelection()); the positions are DOM boundary points.

(in-package :clairn.script)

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

(defun place-caret (host where)
  "The caret goes to the start or the end (WHERE: :start, :end) of the text of HOST."
  (let ((leaf (if (eq where :start)
                  (leaf-after host host 0)
                  (leaf-before host host (child-count host)))))
    (cond ((and leaf (text-p leaf))
           (set-edit-selection leaf (if (eq where :start) 0 (length (cd-units leaf)))))
          (leaf
           (set-edit-selection (node-parent leaf) (if (eq where :start)
                                                      (node-index leaf)
                                                      (1+ (node-index leaf)))))
          (t (set-edit-selection host (if (eq where :start) 0 (child-count host)))))))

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
something was selected."
  (multiple-value-bind (sn so en eo) (edit-selection host)
    (unless (and (eq sn en) (= so eo))
      (let ((r (make-live-range sn so en eo)))
        (range-delete-contents r)
        (set-edit-selection (dom-range-start-node r) (dom-range-start-offset r))
        (let ((block (point-block host (dom-range-start-node r))))
          (when (and (not (eq block host)) (block-empty-p block)
                     (null (find-if (lambda (c) (html-named-p c "br")) (children block))))
            (append-child block (make-element (node-document host) "br"))))
        t))))

(defun insert-text-at-caret (host text)
  "Insert TEXT at the caret of HOST (over the selection)."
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
        (when (and (string= units " ")
                   (or (zerop offset) (funcall space-p (char data (1- offset)))
                       (>= offset (length data))
                       (funcall space-p (char data offset))))
          (setf units (string nbsp)))
        (when (and (plusp offset) (char= (char data (1- offset)) nbsp)
                   (not (string= units (string nbsp)))
                   (or (= offset 1) (not (funcall space-p (char data (- offset 2))))))
          (cd-replace node (1- offset) 1 " "))
        (when (and (< (1+ offset) (length data)) (char= (char data offset) nbsp)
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
         (moving (if (eq block host) (inline-run host node offset) (children block)))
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
    (unless (eq leaf-block host) (ensure-line-open leaf-block))
    (apply #'set-edit-selection caret)))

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
      (let* ((top (if (eq node host)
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

(defun move-edit-caret (host key &key shift)
  (multiple-value-bind (sn so en eo backward) (edit-selection host)
    (let* ((collapsed (and (eq sn en) (= so eo))))
      (multiple-value-bind (an ao mn mo)
          (if backward (values en eo sn so) (values sn so en eo))
        (cond (shift
               (multiple-value-bind (n o) (caret-point-moved host mn mo key)
                 (if (> (point-compare an ao n o) 0)
                     (set-edit-selection n o an ao t)
                     (set-edit-selection an ao n o))))
              ((and (not collapsed) (eq key :left)) (set-edit-selection sn so))
              ((and (not collapsed) (eq key :right)) (set-edit-selection en eo))
              (t
               (multiple-value-bind (n o) (caret-point-moved host mn mo key)
                 (set-edit-selection n o))))))))

;;; ---- the user's input

(defun edit-host-input (host input-type data function)
  "The user edits HOST: beforeinput (it can be canceled), FUNCTION does
the edit, and input."
  (when (fire-input-event host "beforeinput" input-type data)
    (funcall function)
    (fire-input-event host "input" input-type data))
  t)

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
    ((:left :right :home :end)
     (move-edit-caret host key :shift shift)
     t)
    ((:up :down) t)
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
