;;;; The styles of the elements: computing them with the cascade and the
;;;; animations, for a document, a subtree or a pseudo-element, and what
;;;; changed.

(defpackage :clairn/css/style
  (:use :cl :clairn.util)
  (:import-from :clairn.dom)
  (:import-from :clairn.stages)
  (:import-from :clairn/css/selector #:*matching-subject* #:*quirks-mode* #:*shadow-host* #:csel-pseudo-element
                #:*ancestor-filters* #:make-ancestor-filters)
  (:import-from :clairn/css/properties #:+display+ #:+opacity+ #:+transform+ #:+translate+
                #:+transform-origin+ #:+rotate+ #:+scale+ #:+-clairn-generation+
                #:+outline-width+ #:+outline-style+ #:+outline-color+ #:+outline-offset+)
  (:import-from :clairn/css/vars #:same-style-p)
  (:import-from :clairn/css/syntax #:style-rule-declarations #:decl-name)
  (:import-from :clairn/css/cascade #:*matched-cache* #:*sibling-matches* #:shared-matching-entries #:entry #:entry-csel #:entry-rule #:entry-conditions #:engine-document
                #:engine-generation #:engine-root-font-size #:*starting-style* #:*before-change-style* #:ensure-index
                #:*shadow-scope-index* #:shadow-root-index #:element-shadow-root
                #:host-scoped-entries #:assigned-slot-style #:part-entries #:matching-entries
                #:entry< #:cascade-and-compute #:container-conditions-hold-p #:note-container)
  (:import-from :clairn/css/animation #:anim-kind #:anim-pseudo #:element-anims #:cancel-anim
                #:animated-element-p #:animate-element-style)
  (:export #:restyle-containers #:compute-element-style #:*computed-styles* #:pseudo-style #:*style-changes*
           #:pseudo-may-show-images-p #:pseudo-may-have-content-p
           #:paint-only-change-p #:animated-pseudo-elements #:style-document #:style-subtree
           #:element-computed-style))
(in-package :clairn/css/style)

(defun restyle-containers (engine containers)
  "Compute again the styles under the CONTAINERS (whose sizes changed).
True when a style changed."
  (let ((changed nil))
    (dolist (container containers)
      (unless (some (lambda (other)
                      (and (not (eq other container))
                           (clairn.dom:contains-p other container)))
                    containers)
        (when (style-subtree engine container)
          (setf changed t))))
    changed))

;;; ---- elements

(defvar *computed-styles* 0
  "How many times the style of an element was computed (COMPUTE-ELEMENT-STYLE):
for tests and measurements of what a change restyles.")

(defun compute-element-style (engine element parent-style)
  "Compute and store the style of ELEMENT.  Returns the style."
  (incf *computed-styles*)
  (let* ((*matching-subject* element)
         (index (or *shadow-scope-index* (ensure-index engine)))
         (*quirks-mode* (eq (clairn.dom:document-mode (engine-document engine)) :quirks))
         (parent (clairn.dom:node-parent element))
         (slotted (and (clairn.dom:element-p parent) (element-shadow-root parent)))
         (parent-style (or (and slotted (assigned-slot-style parent element))
                           (details-content-style engine parent element)
                           parent-style))
         (entries (append (shared-matching-entries index element)
                          ;; :host rules of its own shadow tree, ::slotted() rules
                          ;; of the shadow tree of its parent
                          (and (element-shadow-root element)
                               (host-scoped-entries engine element element))
                          (and slotted (host-scoped-entries engine parent element))))
         (own '()) (pseudo-entries '()) (starting '()))
    (dolist (entry entries)
      (let ((conditions (entry-conditions entry)))
        (cond ((csel-pseudo-element (entry-csel entry))
               (push entry pseudo-entries))
              ((null conditions) (push entry own))
              ;; (the rules in @starting-style: for the starting style)
              ((member :starting-style conditions)
               (when (let ((*starting-style* t))
                       (container-conditions-hold-p engine conditions element nil))
                 (push entry starting)))
              ((container-conditions-hold-p engine conditions element nil)
               (push entry own)))))
    (when (and *shadow-host* (not (eq element *shadow-host*)))
      (dolist (entry (part-entries engine element))
        ;; (the rule of the element itself keeps the pseudo-element :part)
        (if (eq (csel-pseudo-element (entry-csel entry)) :part)
            (push entry own)
            (push entry pseudo-entries))))
    (let* ((sorted (sort own #'entry<))
           (style (cascade-and-compute engine element parent-style sorted nil)))
      (setf (svref style +-clairn-generation+) (engine-generation engine))
      (when (animated-element-p element style)
        (let* ((previous (clairn.dom:element-style element))
               ;; the starting style: of an element that has had no style
               ;; (or display: none), with the rules in @starting-style
               (*before-change-style*
                 (and starting (or (null previous) (eq (svref previous +display+) :none))
                      (let ((s (cascade-and-compute engine element parent-style
                                                    (sort (append starting (copy-list sorted))
                                                          #'entry<)
                                                    nil)))
                        (setf (svref s +-clairn-generation+) (engine-generation engine))
                        s))))
          (setf style (animate-element-style engine element parent-style sorted style))))
      (setf (clairn.dom:element-style element) style)
      (note-container engine element style)
      ;; (a pseudo-element's query container may be the element itself)
      (let ((pseudo-starting '()))
        (when (some #'entry-conditions pseudo-entries)
          (setf pseudo-entries
                (remove-if-not (lambda (entry)
                                 (let ((conditions (entry-conditions entry)))
                                   (cond ((null conditions) t)
                                         ;; (the rules in @starting-style: for
                                         ;; the starting style of the pseudo-element)
                                         ((member :starting-style conditions)
                                          (when (let ((*starting-style* t))
                                                  (container-conditions-hold-p
                                                   engine conditions element t))
                                            (push entry pseudo-starting))
                                          nil)
                                         (t (container-conditions-hold-p
                                             engine conditions element t)))))
                               pseudo-entries)))
        (if pseudo-starting
            (setf (getf (clairn.dom:node-plist element) :pseudo-starting) pseudo-starting)
            (when (getf (clairn.dom:node-plist element) :pseudo-starting)
              (remf (clairn.dom:node-plist element) :pseudo-starting))))
      ;; the entries of pseudo-elements, kept for PSEUDO-STYLE
      (if pseudo-entries
          (setf (getf (clairn.dom:node-plist element) :pseudo-entries) pseudo-entries)
          (when (getf (clairn.dom:node-plist element) :pseudo-entries)
            (setf (getf (clairn.dom:node-plist element) :pseudo-entries) nil)))
      (when (getf (clairn.dom:node-plist element) :pseudo-styles)
        (setf (getf (clairn.dom:node-plist element) :pseudo-styles) nil))
      (when (getf (clairn.dom:node-plist element) :pseudo-animated)
        ;; (an element that is display: none has no pseudo-elements: they
        ;; start again when it is shown)
        (drop-unstyled-pseudo-animations element (if (eq (svref style +display+) :none)
                                                     '()
                                                     pseudo-entries)))
      style)))

;;; HTML: the children of a details element other than its first summary are
;;; in its ::details-content slot, and inherit from it.
(defun details-content-style (engine parent element)
  "The style of the ::details-content of PARENT when PARENT is a details
element and ELEMENT is in that slot, or NIL."
  (and (clairn.dom:element-p parent)
       (eq (clairn.dom:element-namespace parent) :html)
       (string= (clairn.dom:element-local-name parent) "details")
       (clairn.dom:element-style parent)
       (getf (clairn.dom:node-plist parent) :pseudo-entries)
       (not (eq element
                (loop for c = (clairn.dom:node-first-child parent)
                        then (clairn.dom:node-next-sibling c)
                      while c
                      when (and (clairn.dom:element-p c)
                                (eq (clairn.dom:element-namespace c) :html)
                                (string= (clairn.dom:element-local-name c) "summary"))
                        return c)))
       (pseudo-style engine parent :details-content)))

(defun drop-unstyled-pseudo-animations (element pseudo-entries)
  "Cancel the CSS animations and transitions of the pseudo-elements of
ELEMENT that no entry of PSEUDO-ENTRIES styles any more."
  (let ((plist (clairn.dom:node-plist element)))
    (dolist (cell (getf plist :pseudo-animated))
      (let ((pseudo (car cell)))
        (unless (find pseudo pseudo-entries :key (lambda (e) (csel-pseudo-element (entry-csel e))))
          (dolist (a (element-anims element pseudo))
            (unless (eq (anim-kind a) :script) (cancel-anim a)))
          (setf (getf (clairn.dom:node-plist element) :pseudo-animated)
                (remove cell (getf (clairn.dom:node-plist element) :pseudo-animated))))))))

(defun pseudo-style (engine element pseudo)
  "The computed style of the pseudo-element PSEUDO (:before, :after,
:marker ...) of ELEMENT, or NIL when no rule mentions it."
  (let ((cached (assoc pseudo (getf (clairn.dom:node-plist element) :pseudo-styles))))
    (if cached
        (cdr cached)
        (let* ((entries (remove-if-not
                         (lambda (entry) (eq (csel-pseudo-element (entry-csel entry)) pseudo))
                         (getf (clairn.dom:node-plist element) :pseudo-entries)))
               (sorted (sort (copy-list entries) #'entry<))
               (style (and entries
                           (clairn.dom:element-style element)
                           (cascade-and-compute engine element
                                                (clairn.dom:element-style element)
                                                sorted t))))
          ;; the animations and transitions of ::before, ::after and ::marker
          (when (and style (member pseudo '(:before :after :marker)))
            (setf (svref style +-clairn-generation+) (engine-generation engine))
            (when (animated-element-p element style)
              (let* ((cell (assoc pseudo (getf (clairn.dom:node-plist element) :pseudo-animated)))
                     (starting (remove-if-not
                                (lambda (entry) (eq (csel-pseudo-element (entry-csel entry)) pseudo))
                                (getf (clairn.dom:node-plist element) :pseudo-starting)))
                     ;; the starting style of a pseudo-element that has had no
                     ;; style (or display: none): with its rules in @starting-style
                     (*before-change-style*
                       (and starting (or (null cell) (eq (svref (cddr cell) +display+) :none))
                            (let ((s (cascade-and-compute engine element
                                                          (clairn.dom:element-style element)
                                                          (sort (append starting (copy-list sorted))
                                                                #'entry<)
                                                          t)))
                              (setf (svref s +-clairn-generation+) (engine-generation engine))
                              s))))
                (setf style (animate-element-style engine element (clairn.dom:element-style element)
                                                   sorted style pseudo)))))
          (push (cons pseudo style) (getf (clairn.dom:node-plist element) :pseudo-styles))
          style))))

;;; The images of a pseudo-element come from the properties below of the
;;; rules for it (list-style-image is inherited: from the element, whose
;;; own style has the same image).  Its style is computed only when one of
;;; them sets them: the rules of every element may have pseudo-elements
;;; (*, ::before, ::after {box-sizing: ...}).

(defun image-declaration-p (decl)
  (let ((name (decl-name decl)))
    (or (member name '("background" "background-image" "mask" "mask-image" "list-style"
                       "list-style-image" "all")
                :test #'string=)
        (string-prefix-p "-webkit-mask" name))))

(defun pseudo-declares-p (element pseudo test)
  "True when a rule for the pseudo-element PSEUDO of ELEMENT has a
declaration that satisfies TEST (or when its pseudo-elements are animated)."
  (let ((plist (clairn.dom:node-plist element)))
    (or (getf plist :pseudo-animated)
        (dolist (entry (getf plist :pseudo-entries) nil)
          (when (and (eq (csel-pseudo-element (entry-csel entry)) pseudo)
                     (some test (style-rule-declarations (entry-rule entry))))
            (return t))))))

(defun pseudo-may-show-images-p (element pseudo)
  "False when the style of the pseudo-element PSEUDO of ELEMENT cannot
refer to an image that the element's style does not."
  (pseudo-declares-p element pseudo #'image-declaration-p))

(defun pseudo-may-have-content-p (element pseudo)
  "False when no rule gives the pseudo-element PSEUDO (::before, ::after)
of ELEMENT a content: it computes to none, and the pseudo-element has no
box (content is not inherited: only `content: inherit' takes the element's)."
  (pseudo-declares-p element pseudo
                     (lambda (decl)
                       (member (decl-name decl) '("content" "all") :test #'string=))))

;;; ---- what changed: painting again may be enough
;;;
;;; While *STYLE-CHANGES* is a list, STYLE-DOCUMENT and STYLE-SUBTREE push
;;; on it each element whose style (or what its pseudo-elements may be)
;;; changed: (element old new reason), REASON NIL for its own style,
;;; :PSEUDO-ENTRIES when the rules of its pseudo-elements changed,
;;; :PSEUDO-ANIMATED when it has animations of pseudo-elements (their styles
;;; may have moved), :SHADOW for a shadow host (its tree is not compared).
;;; The browser then decides whether the boxes need laying out again
;;; (PAINT-ONLY-CHANGE-P).

(defvar *style-changes* :none
  "A list to record the changes of styles on (see above), or :NONE.")

(defun note-style-change (element old old-pseudo new)
  "Record on *STYLE-CHANGES* how the style of ELEMENT went from OLD to NEW."
  (let ((pseudo-anims (some #'anim-pseudo (getf (clairn.dom:node-plist element) :animations))))
    (unless (same-style-p old new)
      (push (list element old new nil) *style-changes*))
    (unless (equal old-pseudo (getf (clairn.dom:node-plist element) :pseudo-entries))
      (push (list element old new :pseudo-entries) *style-changes*))
    (when pseudo-anims
      (push (list element old new :pseudo-animated) *style-changes*))))

(defparameter *paint-only-indices*
  (list +opacity+ +transform+ +translate+ +rotate+ +scale+ +transform-origin+
        ;; (the outline: the focus ring that :focus-visible draws)
        +outline-width+ +outline-style+ +outline-color+ +outline-offset+
        +-clairn-generation+)
  "The properties whose changes need only painting again (with the
condition of PAINT-ONLY-CHANGE-P).  None of them is inherited.")

(defun paint-only-change-p (old new)
  "True when the styles OLD and NEW differ only in opacity, transform,
translate and transform-origin, and transform and translate stay none or
stay something else: the boxes keep their sizes and places (a transform
moves a box by a translation that can be done again, and makes the
containing block of the fixed boxes inside it only when it is not none)."
  (and old new
       (= (length old) (length new))
       (eq (consp (svref old +transform+)) (consp (svref new +transform+)))
       (eq (consp (svref old +translate+)) (consp (svref new +translate+)))
       (eq (consp (svref old +rotate+)) (consp (svref new +rotate+)))
       (eq (consp (svref old +scale+)) (consp (svref new +scale+)))
       (dotimes (i (length old) t)
         (unless (or (member i *paint-only-indices*)
                     (equalp (svref old i) (svref new i)))
           (return nil)))))

(defun animated-pseudo-elements (element)
  "The pseudo-elements of ELEMENT that have animations."
  (let ((found '()))
    (dolist (a (getf (clairn.dom:node-plist element) :animations) found)
      (when (anim-pseudo a) (pushnew (anim-pseudo a) found)))))

(defun style-document (engine)
  "Compute the style of every element of the engine's document.  The
descendants of display:none elements get no style."
  (clairn.stages:with-stage (:style)
    (style-document-1 engine)))

(defun style-document-1 (engine)
  (let* ((document (engine-document engine))
         (root (clairn.dom:document-element document))
         (*ancestor-filters* (make-ancestor-filters))
         (*matched-cache* (list '()))
         (*sibling-matches* (list '())))
    (when root
      (let ((node root))
        (loop while node
              do (let ((skip nil))
                   (when (clairn.dom:element-p node)
                     (let* ((parent (clairn.dom:node-parent node))
                            (parent-style (and (clairn.dom:element-p parent)
                                               (clairn.dom:element-style parent)))
                            (old (clairn.dom:element-style node))
                            (old-pseudo (getf (clairn.dom:node-plist node) :pseudo-entries))
                            (style (compute-element-style engine node parent-style)))
                       (unless (eq *style-changes* :none)
                         (note-style-change node old old-pseudo style))
                       (cond ((eq (svref style +display+) :none)
                              (setf skip t)
                              (clear-descendant-styles node))
                             ((and (clairn.dom:node-plist node)
                                   (getf (clairn.dom:node-plist node) :shadow-root))
                              (unless (eq *style-changes* :none)
                                (push (list node old style :shadow) *style-changes*))
                              (style-shadow-tree engine
                                                 (getf (clairn.dom:node-plist node) :shadow-root)
                                                 style)))))
                   (setf node (if skip
                                  (clairn.dom:next-skipping-children node root)
                                  (clairn.dom:next-in-tree node root)))))))
    engine))

(defun style-shadow-tree (engine shadow-root host-style)
  "Compute the styles of the elements of the shadow tree under SHADOW-ROOT
(a document fragment that clairn.script attaches to its host).  They inherit
from the host and see only the rules of their own tree."
  (let ((node (clairn.dom:node-first-child shadow-root))
        (*shadow-scope-index* (shadow-root-index engine shadow-root))
        (*shadow-host* (clairn.dom:document-fragment-host shadow-root))
        (*ancestor-filters* nil)
        (*sibling-matches* (list '())))
    (setf *ancestor-filters* (make-ancestor-filters))
    (loop while node
          do (let ((skip nil))
               (when (clairn.dom:element-p node)
                 (let* ((parent (clairn.dom:node-parent node))
                        (style (compute-element-style
                                engine node
                                (if (clairn.dom:element-p parent)
                                    (clairn.dom:element-style parent)
                                    host-style))))
                   (cond ((eq (svref style +display+) :none)
                          (setf skip t)
                          (clear-descendant-styles node))
                         ((and (clairn.dom:node-plist node)
                               (getf (clairn.dom:node-plist node) :shadow-root))
                          (style-shadow-tree engine
                                             (getf (clairn.dom:node-plist node) :shadow-root)
                                             style)))))
               (setf node (if skip
                              (clairn.dom:next-skipping-children node shadow-root)
                              (clairn.dom:next-in-tree node shadow-root)))))))

(defun style-subtree (engine element &key propagate)
  "Compute again the styles of ELEMENT and of its descendants (those of
shadow trees included), the styles of its ancestors being up to date.
True when a style (or the set of rules for a pseudo-element) changed.
PROPAGATE: what changed matches no selector of a descendant (a class
that only the last compound of a selector looks at ...): the children of
ELEMENT are styled again, and the children of a descendant only when its
style changed (a style depends on the matched rules and the parent's
style).  PROPAGATE :SELF: the children of ELEMENT too only when its style
changed (what changed is seen by ELEMENT's own selectors only)."
  (let* ((changed nil)
         (parent (clairn.dom:node-parent element))
         (root (clairn.dom:node-root element))
         (host (and (clairn.dom:document-fragment-p root) (clairn.dom:document-fragment-host root)))
         (*shadow-scope-index* (and host (shadow-root-index engine root)))
         (*shadow-host* host)
         (*ancestor-filters* (make-ancestor-filters))
         (*matched-cache* (or *matched-cache* (list '())))
         (*sibling-matches* (list '()))
         (rem (engine-root-font-size engine))
         (node element))
    (flet ((parent-style-of (node)
             (let ((p (clairn.dom:node-parent node)))
               (cond ((clairn.dom:element-p p) (clairn.dom:element-style p))
                     ((and host (eq p root)) (clairn.dom:element-style host))
                     (t nil)))))
      ;; an element whose parent has no style is not rendered (display: none above)
      (when (and (or (clairn.dom:element-p parent) host)
                 (null (parent-style-of element)))
        (return-from style-subtree nil))
      (loop while node
            do (let ((skip nil) (changed-here nil))
                 (when (clairn.dom:element-p node)
                   (let ((old (clairn.dom:element-style node))
                          (old-pseudo (getf (clairn.dom:node-plist node) :pseudo-entries))
                          (style (compute-element-style engine node (parent-style-of node))))
                     (unless (and (same-style-p old style)
                                  (equal old-pseudo
                                         (getf (clairn.dom:node-plist node) :pseudo-entries))
                                  ;; (an animation of a pseudo-element of it may move it)
                                  (notany #'anim-pseudo
                                          (getf (clairn.dom:node-plist node) :animations)))
                       (setf changed t changed-here t)
                       (unless (eq *style-changes* :none)
                         (note-style-change node old old-pseudo style)))
                     (cond ((eq (svref style +display+) :none)
                            (setf skip t)
                            (clear-descendant-styles node))
                           ((and propagate (not changed-here)
                                 (or (not (eq node element)) (eq propagate :self))
                                 ;; (the children of display: contents are laid
                                 ;; out in the box of the parent)
                                 (not (eq (svref style +display+) :contents)))
                            (setf skip t))
                           ((and (clairn.dom:node-plist node)
                                 (getf (clairn.dom:node-plist node) :shadow-root))
                            (unless (eq *style-changes* :none)
                              (push (list node old style :shadow) *style-changes*))
                            (style-shadow-tree engine
                                               (getf (clairn.dom:node-plist node) :shadow-root)
                                               style)
                            ;; (changes inside the shadow tree are not compared)
                            (setf changed t)))))
                 (setf node (if skip
                                (clairn.dom:next-skipping-children node element)
                                (clairn.dom:next-in-tree node element)))))
      ;; (the root element's font size changed: the rem of every element)
      (unless (eql rem (engine-root-font-size engine))
        (style-document-1 engine)
        (setf changed t)))
    changed))

(defun clear-descendant-styles (element)
  (clairn.dom:do-descendants (d element)
    (when (clairn.dom:element-p d)
      (setf (clairn.dom:element-style d) nil))))

(defun element-computed-style (engine element)
  "The computed style of ELEMENT, computing it (and its ancestors') when
the element has none, e.g. inside display:none."
  (or (clairn.dom:element-style element)
      (let* ((parent (clairn.dom:node-parent element))
             (parent-style (and (clairn.dom:element-p parent)
                                (element-computed-style engine parent))))
        (compute-element-style engine element parent-style))))
