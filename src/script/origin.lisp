;;;; What makes the origin of a document more than that of its URL:
;;;;
;;;; - sandboxing (HTML: sandboxing flag sets).  The sandbox attribute of an
;;;;   iframe (as it is when a navigation of the frame begins) and the
;;;;   sandbox directive of a Content-Security-Policy header give a document
;;;;   its active sandboxing flag set, with those of its parent's document and
;;;;   of the document that opened its browsing context; without
;;;;   allow-same-origin its origin is a new opaque one, without allow-scripts
;;;;   its scripts do not run, without allow-forms its forms are not
;;;;   submitted, without allow-popups it opens no browsing context, without
;;;;   allow-top-navigation it does not navigate the top.
;;;; - the domain that document.domain sets, and the same origin-domain check
;;;;   of the scripts that use another window (SAME-ORIGIN-WINDOWS-P).
;;;; - agent clusters (HTML: obtain a similar-origin window agent): an origin
;;;;   is origin-keyed or site-keyed in a browsing context group, decided by
;;;;   the first document of that origin there (Origin-Agent-Cluster: ?1)
;;;;   and remembered (the historical agent cluster key map).  An
;;;;   origin-keyed document does not set document.domain.

(defpackage :clairn/script/origin
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:wdata #:window #:window-document)
  (:import-from :clairn/script/binding #:dom-throw #:target)
  (:import-from :clairn/script/node #:effective-domain #:set-document-domain)
  (:import-from :clairn/script/element #:top-window)
  (:import-from :clairn/script/html #:same-origin-windows-p #:supported-sandbox-tokens)
  (:import-from :clairn/script/context #:add-sandbox-flags #:allowed-to-navigate-p
                #:context-agent-cluster-keys #:context-opener #:origin-domain-document
                #:popup-sandbox-flags #:sandboxed-p #:user-activation-p #:window-context
                #:window-origin #:window-origin-key)
  (:import-from :clairn/dom #:document #:document-url #:element #:element-local-name #:element-namespace
                #:find-elements #:get-attribute #:intern-name #:node-plist)
  (:import-from :clairn/net)
  (:import-from :clairn/url)
  (:export #:apply-document-policies #:csp-sandbox-flags #:document-referrer-policy #:frame-creation-sandbox-flags #:frame-sandbox-attribute-flags
           #:origin-keyed-p #:same-agent-cluster-p)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; window.lisp (which import them from here).
  (:export #:current-url))
(in-package :clairn/script/origin)

;;; ---- sandboxing flag sets

(defparameter *sandbox-tokens*
  '("allow-downloads" "allow-forms" "allow-modals" "allow-orientation-lock"
    "allow-pointer-lock" "allow-popups" "allow-popups-to-escape-sandbox"
    "allow-presentation" "allow-same-origin" "allow-scripts"
    "allow-top-navigation" "allow-top-navigation-by-user-activation"
    "allow-top-navigation-to-custom-protocols")
  "The tokens of the sandbox attribute that HTMLIFrameElement.sandbox supports.")

(defun supported-sandbox-tokens () *sandbox-tokens*)

(defun parse-sandboxing-directive (string)
  "HTML: parse a sandboxing directive.  The flag set (a list of keywords)
of the sandbox attribute or CSP directive STRING."
  (let ((tokens (mapcar #'ascii-downcase (split-ascii-whitespace string))))
    (flet ((allows (&rest names)
             (some (lambda (name) (member name tokens :test #'string=)) names)))
      (let ((flags (list :navigation :plugins :document-domain)))
        (unless (allows "allow-popups") (push :auxiliary-navigation flags))
        (unless (allows "allow-top-navigation") (push :top-navigation flags))
        (unless (allows "allow-top-navigation" "allow-top-navigation-by-user-activation")
          (push :top-navigation-by-user-activation flags))
        (unless (allows "allow-same-origin") (push :origin flags))
        (unless (allows "allow-forms") (push :forms flags))
        (unless (allows "allow-pointer-lock") (push :pointer-lock flags))
        (unless (allows "allow-scripts")
          (push :scripts flags)
          (push :automatic-features flags))
        (unless (allows "allow-popups-to-escape-sandbox")
          (push :propagates-to-auxiliary flags))
        (unless (allows "allow-modals") (push :modals flags))
        (unless (allows "allow-orientation-lock") (push :orientation-lock flags))
        (unless (allows "allow-presentation") (push :presentation flags))
        (unless (allows "allow-downloads") (push :downloads flags))
        (unless (allows "allow-popups" "allow-top-navigation"
                        "allow-top-navigation-to-custom-protocols")
          (push :custom-protocols flags))
        flags))))

(defun csp-sandbox-flags (headers)
  "The sandboxing flags that the sandbox directives of the enforced
Content-Security-Policy headers of HEADERS (an alist of lowercase names)
give, or NIL.  (The first sandbox directive of each policy counts.)"
  (let ((flags '()))
    (loop for (name . value) in headers
          when (and (stringp name) (string= name "content-security-policy") (stringp value))
            do (dolist (policy (split-string value #\,))
                 (dolist (directive (split-string policy #\;))
                   (let ((tokens (split-ascii-whitespace directive)))
                     (when (and tokens (string= (ascii-downcase (first tokens)) "sandbox"))
                       (setf flags (union flags (parse-sandboxing-directive
                                                 (format nil "~{~A~^ ~}" (rest tokens)))))
                       (return))))))
    flags))

(defun document-sandbox-flags (document)
  "The active sandboxing flag set of DOCUMENT."
  (getf (node-plist document) :sandbox-flags))

(defun sandboxed-p (flag &optional (window *window*))
  "True when the document of WINDOW has FLAG in its active sandboxing flag set."
  (and window (member flag (document-sandbox-flags (window-document window))) t))

(defun frame-sandbox-attribute-flags (element)
  "The iframe sandboxing flag set of ELEMENT: that of its sandbox attribute,
with the sandbox directive of its csp attribute (CSP Embedded Enforcement,
as Chrome: the policy that the frame's documents must follow).  An iframe
without them, a frame or an object have none."
  (when (and (eq (element-namespace element) :html)
             (eq (element-local-name element) (load-time-value (intern-name "iframe"))))
    (let ((value (get-attribute element "sandbox"))
          (csp (get-attribute element "csp")))
      (union (and value (parse-sandboxing-directive value))
             (and csp (csp-sandbox-flags (list (cons "content-security-policy" csp))))))))

(defun frame-creation-sandbox-flags (element parent)
  "HTML: determine the creation sandboxing flags of the frame ELEMENT in
the document of PARENT: the iframe sandboxing flag set as it was when the
navigation began (SNAPSHOT-FRAME-REFERRER-POLICY), with the flags of the
parent's document."
  (let ((snapshot (getf (node-plist element) :frame-sandbox-flags :none)))
    (union (if (eq snapshot :none) (frame-sandbox-attribute-flags element) snapshot)
           (document-sandbox-flags (window-document parent)))))

(defun add-sandbox-flags (window flags)
  "The document of WINDOW gets FLAGS in its active sandboxing flag set: a
new opaque origin (sandboxed origin), its scripts off (sandboxed scripts)."
  (when flags
    (let ((document (window-document window)))
      (setf (getf (node-plist document) :sandbox-flags)
            (union flags (getf (node-plist document) :sandbox-flags)))
      (when (member :origin flags)
        (remf (node-plist document) :origin-key))
      (when (member :scripts flags)
        (setf (wdata :scripts-off window) t)))))

(defun popup-sandbox-flags (opener)
  "The popup sandboxing flag set of a browsing context that the window
OPENER opens: its flags, when they propagate to auxiliary browsing contexts."
  (let ((flags (and opener (document-sandbox-flags (window-document opener)))))
    (and (member :propagates-to-auxiliary flags) flags)))

(defun allowed-to-navigate-p (source target)
  "HTML: the window SOURCE is allowed by sandboxing to navigate the window TARGET."
  (let ((flags (document-sandbox-flags (window-document source))))
    (flet ((ancestor-p (a b)
             ;; A is an ancestor of B
             (loop for w = (wdata :parent-window b) then (wdata :parent-window w)
                   while w
                   thereis (eq w a))))
      (cond ((or (null flags) (eq source target)) t)
            ;; a frame in another tree than SOURCE's
            ((and (wdata :parent-window target) (not (ancestor-p source target)))
             (not (member :navigation flags)))
            ;; the top of SOURCE
            ((and (null (wdata :parent-window target)) (ancestor-p target source))
             (not (member (if (user-activation-p source)
                              :top-navigation-by-user-activation
                              :top-navigation)
                          flags)))
            ;; another top-level browsing context (one that SOURCE opened
            ;; may be navigated by it: the one permitted sandboxed navigator)
            ((null (wdata :parent-window target))
             (or (not (member :navigation flags))
                 (let ((context (window-context target)))
                   (and context (context-opener context)
                        (eq (context-opener context) source)))))
            (t t)))))

;;; ---- document.domain

(defun origin-domain-document (window)
  "The document that keeps the domain of the origin of WINDOW: its own, or
for a document with the origin of the window that made it (about:blank,
srcdoc), that of the maker, since the two share one origin."
  (let* ((document (window-document window))
         (plist (node-plist document))
         (creator (getf plist :creator-document))
         (key (window-origin-key window)))
    (if (and creator (stringp key) (equal key (getf plist :creator-key))
             (let ((url (document-url document)))
               (or (null url) (stringp url)
                   (string= (clairn/url:url-scheme url) "about"))))
        creator
        document)))

(defun origin-domain (window)
  "The domain of the origin of WINDOW, which document.domain set, or NIL."
  (getf (node-plist (origin-domain-document window)) :origin-domain))

(defun origin-host (window)
  "The host of the origin of WINDOW (NIL when it is opaque)."
  (let ((origin (window-origin window)))
    (and (string/= origin "null")
         (let ((url (handler-case (clairn/url:parse-url origin) (error () nil))))
           (and url (clairn/url:url-host url))))))

(defun effective-domain (window)
  "HTML: the effective domain of the origin of WINDOW, or NIL (opaque)."
  (and (stringp (window-origin-key window))
       (or (origin-domain window) (origin-host window))))

(defun domain-host-p (host)
  "True when HOST (serialized) is a domain, not an IP address."
  (not (or (zerop (length host))
           (char= (char host 0) #\[)
           (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host))))

(defun parse-domain-string (string)
  "The host that STRING parses to (lowercase, IDNA), or NIL."
  (and (plusp (length string))
       (not (find-if (lambda (c) (find c "/\\?#@:[]% ")) string))
       (let ((url (handler-case (clairn/url:parse-url (concat "http://" string "/"))
                    (error () nil))))
         (and url (clairn/url:url-host url)))))

(defun registrable-domain-suffix-p (string host)
  "HTML: STRING is a registrable domain suffix of or is equal to HOST."
  (let ((suffix (parse-domain-string string)))
    (and suffix
         (or (string= suffix host)
             (and (domain-host-p suffix) (domain-host-p host)
                  (string-suffix-p (concat "." suffix) host)
                  ;; not the public suffix of HOST, nor a part of it
                  (let ((site (clairn/net:registrable-domain host)))
                    (and (string/= site host)
                         (or (string= site suffix)
                             (string-suffix-p (concat "." site) suffix)))))))))

(defun set-document-domain (window value)
  "document.domain = VALUE in the document of WINDOW."
  (unless window
    (dom-throw "SecurityError" "Failed to set the 'domain' property on 'Document': Assignment is forbidden for documents without a browsing context."))
  (when (sandboxed-p :document-domain window)
    (dom-throw "SecurityError" "Failed to set the 'domain' property on 'Document': Assignment is forbidden for sandboxed iframes."))
  (let ((effective (effective-domain window)))
    (unless effective
      (dom-throw "SecurityError" "Failed to set the 'domain' property on 'Document': Assignment is forbidden for the opaque origin."))
    (unless (registrable-domain-suffix-p value effective)
      (dom-throw "SecurityError" "Failed to set the 'domain' property on 'Document': '~A' is not a suffix of '~A'." value effective))
    (unless (origin-keyed-p window)
      (setf (getf (node-plist (origin-domain-document window)) :origin-domain)
            (parse-domain-string value)))))

(defun origin-scheme (window)
  (let* ((origin (window-origin window))
         (colon (position #\: origin)))
    (if colon (subseq origin 0 colon) origin)))

(defun same-origin-windows-p (a b)
  "True when the scripts of the window B may use all of the window A: their
origins are the same origin-domain (WINDOW-ORIGIN-KEY, and the domains
that document.domain set)."
  (or (eq a b)
      (let ((key-a (window-origin-key a))
            (key-b (window-origin-key b)))
        (if (and (stringp key-a) (stringp key-b))
            (let ((domain-a (origin-domain a))
                  (domain-b (origin-domain b)))
              (cond ((and domain-a domain-b)
                     (and (string= domain-a domain-b)
                          (string= (origin-scheme a) (origin-scheme b))))
                    ((or domain-a domain-b) nil)
                    (t (string= key-a key-b))))
            (eq key-a key-b)))))

;;; ---- agent clusters

(defun agent-cluster-keys (window)
  "The historical agent cluster key map of the browsing context group of
WINDOW: origin -> :origin or :site.  A group is a top-level browsing context
and those it opened with an opener."
  (let* ((top (top-window window))
         (context (window-context top)))
    (if context
        (or (context-agent-cluster-keys context)
            (setf (context-agent-cluster-keys context)
                  (let ((opener (context-opener context)))
                    (if opener
                        (agent-cluster-keys opener)
                        (make-hash-table :test 'equal)))))
        (or (wdata :agent-cluster-keys top)
            (setf (wdata :agent-cluster-keys top) (make-hash-table :test 'equal))))))

(defun potentially-trustworthy-window-p (window)
  "True when the origin of WINDOW is potentially trustworthy (Secure
Contexts): https, wss or file, or localhost."
  (let ((origin (window-origin window)))
    (or (string-prefix-p "https:" origin)
        (string-prefix-p "wss:" origin)
        (let ((url (current-url window)))
          (and url (not (stringp url)) (string= (clairn/url:url-scheme url) "file")))
        (let ((host (origin-host window)))
          (and host (or (string= host "localhost") (string-suffix-p ".localhost" host)
                        (string= host "127.0.0.1") (string= host "[::1]")))))))

(defun secure-window-p (window)
  "True when WINDOW is a secure context (HTML): the URL of the top-level
window it is in (its top-level creation URL) is potentially trustworthy,
whatever the frames between (a data: frame) are."
  (let ((top window))
    (loop for parent = (wdata :parent-window top)
          while parent do (setf top parent))
    (let ((url (current-url top)))
      (if (and url (not (stringp url))
               (member (clairn/url:url-scheme url) '("https" "wss") :test #'string=))
          t
          (potentially-trustworthy-window-p top)))))

(defun origin-agent-cluster-requested-p (headers)
  "True when HEADERS have Origin-Agent-Cluster: ?1 (a structured boolean)."
  (let ((value (cdr (assoc "origin-agent-cluster" headers :test #'equal))))
    (and (stringp value)
         ;; (parameters after ";" do not change it)
         (string= (strip-ascii-whitespace (subseq value 0 (position #\; value))) "?1"))))

(defun obtain-agent-cluster (window requests-oac)
  "HTML: obtain a similar-origin window agent for the document of WINDOW:
whether its origin is origin-keyed in its browsing context group (an
opaque origin is).  REQUESTS-OAC: the response asked for it."
  (let ((key (window-origin-key window)))
    (setf (wdata :agent-cluster window)
          (if (not (stringp key))
              :origin
              (let ((map (agent-cluster-keys window)))
                (or (gethash key map)
                    (setf (gethash key map)
                          (if (and requests-oac (secure-window-p window)) :origin :site))))))))

(defun origin-keyed-p (&optional (window *window*))
  "window.originAgentCluster: the agent cluster of WINDOW is origin-keyed."
  (eq (or (wdata :agent-cluster window) (obtain-agent-cluster window nil)) :origin))

(defun agent-cluster-key (window)
  "HTML: the key of the agent cluster of WINDOW in its browsing context
group: its origin when it is origin-keyed, else its site (the scheme and
the registrable domain of its host)."
  (let ((key (window-origin-key window)))
    (if (or (origin-keyed-p window) (not (stringp key)))
        key
        (let ((host (origin-host window)))
          (concat (subseq key 0 (or (search "://" key) 0)) "://"
                  (or (and host (clairn/net:registrable-domain host)) host ""))))))

(defun same-agent-cluster-p (a b)
  "True when the windows A and B are in the same agent cluster: the same
browsing context group and the same key (a WebAssembly.Module may go
between them in a message)."
  (and (eq (agent-cluster-keys a) (agent-cluster-keys b))
       (equal (agent-cluster-key a) (agent-cluster-key b))))

(defun apply-document-policies (window headers)
  "The document of WINDOW comes from a response with HEADERS (an alist of
lowercase names; NIL for about:blank, srcdoc and the like): the sandbox
of its Content-Security-Policy, and the agent cluster of its origin."
  (add-sandbox-flags window (csp-sandbox-flags headers))
  (let ((policy (cdr (assoc "referrer-policy" headers :test #'string=))))
    (when policy
      (setf (getf (node-plist (window-document window)) :referrer-policy-header) policy)))
  (obtain-agent-cluster window (origin-agent-cluster-requested-p headers)))

(defparameter +referrer-policies+
  '("no-referrer" "no-referrer-when-downgrade" "same-origin" "origin" "strict-origin"
    "origin-when-cross-origin" "strict-origin-when-cross-origin" "unsafe-url"))

(defun document-referrer-policy (document)
  "The referrer policy of DOCUMENT (Referrer Policy): that of its last
<meta name=referrer> with a policy, else of the Referrer-Policy header of
its response (its last policy), else \"\"."
  (or (let ((policy nil))
        (dolist (e (find-elements document
                                  (lambda (e) (and (eq (element-local-name e)
                                                       (load-time-value (intern-name "meta")))
                                                   (equal (ascii-downcase (or (get-attribute e "name") ""))
                                                          "referrer"))))
                   policy)
          (let ((value (ascii-downcase (strip-ascii-whitespace (or (get-attribute e "content") "")))))
            (when (member value +referrer-policies+ :test #'string=)
              (setf policy value)))))
      (let ((header (getf (node-plist document) :referrer-policy-header)))
        (and header
             (let ((policy nil))
               (dolist (token (split-string header #\,) policy)
                 (let ((value (ascii-downcase (strip-ascii-whitespace token))))
                   (when (member value +referrer-policies+ :test #'string=)
                     (setf policy value)))))))
      ""))
