;;;; Scripting: the entry of the part (docs/packages.md).
;;;;
;;;; Each file of src/script/ is a package of its own (clairn/script/host,
;;;; clairn/script/binding, ...); src/script/host.lisp lists them.  This file
;;;; imports every file in the order they load and exports again the names
;;;; the rest of Clairn uses.

(defpackage :clairn/script
  (:use)
  (:import-from :clairn/script/host #:*console-to-stderr* #:*window* #:host #:host-alert
                #:host-animation-frame #:host-confirm #:host-device-pixel-ratio
                #:host-element-metric #:host-element-rect #:host-fetch #:host-flush-layout
                #:host-frame-entry #:host-frame-history #:host-frame-host #:host-frame-removed
                #:host-frame-response #:host-get-cookies #:host-history-go #:host-history-go-to
                #:host-history-length #:host-history-push #:host-hit-test #:host-image-for-url
                #:host-image-url #:host-inner-text #:host-invalidate #:host-load-image
                #:host-navigate #:host-p #:host-prompt #:host-scroll-position #:host-scroll-to
                #:host-set-cookie #:host-style-engine #:host-title-changed #:host-user-agent
                #:host-viewport-size #:host-window-created #:make-host #:window
                #:window-console-hook #:window-data #:window-document #:window-errors #:window-host
                #:window-loop #:window-p #:window-realm #:window-url)
  (:import-from :clairn/script/binding #:with-window)
  (:import-from :clairn/script/events #:add-lisp-listener #:dom-call #:dom-property
                #:event-current-target #:event-p #:event-prevent-default #:event-property
                #:event-stop-propagation #:event-target #:event-type #:remove-lisp-listener
                #:set-dom-property)
  (:import-from :clairn/script/node #:destroy-window #:focused-window)
  (:import-from :clairn/script/collections)
  (:import-from :clairn/script/element #:focused-element #:hold-scrollend #:note-element-scroll
                #:release-scrollend #:smooth-behavior-p #:smooth-scroll-to)
  (:import-from :clairn/script/html #:control-checked-p #:control-value #:form-control-display-text
                #:frame-window #:queue-content-visibility-events #:select-selected-option)
  (:import-from :clairn/script/style #:document-adopted-stylesheets #:element-stylesheet
                #:finish-document-load)
  (:import-from :clairn/script/context #:*block-popups* #:attach-context #:browsing-context
                #:browsing-context-p #:context-by-script #:context-closed #:context-loading
                #:context-name
                #:context-opener #:element-target #:link-open-flags #:make-browsing-context)
  (:import-from :clairn/script/origin #:apply-document-policies)
  (:import-from :clairn/script/window #:*load-frames* #:*navigation-client-id*
                #:*navigation-controller* #:*navigation-load* #:make-client-id
                #:focus-fragment-target #:frame-at-path #:frame-path #:freeze-window
                #:load-document-with-scripts #:make-window #:navigation-init
                #:navigation-traverse-away #:notify-popstate #:render-after-input
                #:restore-frame-entries #:run-javascript-url #:service-worker-for-navigation #:thaw-window #:traverse-frame
                #:unload-window #:window-eval #:window-eval-string #:window-nav-entry)
  (:import-from :clairn/script/observers)
  (:import-from :clairn/script/animations #:dispatch-animation-events #:window-time-origin)
  (:import-from :clairn/script/traversal)
  (:import-from :clairn/script/range #:char-offset-units #:has-selection-p
                #:selection-intersection-test #:selection-intersects-p #:selection-node-span
                #:selection-string #:selection-text-spans #:take-selection-dirty #:user-select-all
                #:user-select-at #:user-select-none #:user-select-to)
  (:import-from :clairn/script/opaque-range)
  (:import-from :clairn/script/net)
  (:import-from :clairn/script/crypto)
  (:import-from :clairn/script/indexeddb-source)
  (:import-from :clairn/script/indexeddb)
  (:import-from :clairn/script/urlpattern-source)
  (:import-from :clairn/script/prelude-source)
  (:import-from :clairn/script/loader #:execute-script-text #:restore-form-state)
  (:import-from :clairn/script/worker #:inherit-opener-controller #:navigation-client-id
                #:service-worker-navigation-response
                #:service-worker-subresource-response #:window-parent-window)
  (:import-from :clairn/script/cache)
  (:import-from :clairn/script/interaction #:blur-focused #:choose-select-option #:close-select
                #:dispatch-key-event #:dispatch-mouse-event #:dispatch-simple-event #:file-paths
                #:focus-element #:focus-start #:manual-scroll-restoration-p #:navigation-traverse
                #:notify-layout-done #:notify-resize #:notify-scroll #:open-select
                #:run-animation-frames #:save-form-state #:select-option-labels #:set-hover-target
                #:take-hover-stale #:text-control-p #:user-cancel-composition #:user-choose-files
                #:user-click #:user-clipboard-key #:user-commit-composition
                #:user-control-select-at #:user-control-select-to #:user-drag-cancel
                #:user-drag-image #:user-drag-outside-leave #:user-drag-outside-over
                #:user-drag-over #:user-drag-start #:user-draggable-at #:user-drop
                #:user-drop-files #:user-drop-text #:user-element-drag-start #:user-focus-window
                #:user-key #:user-mouse-down #:user-mouse-up #:user-point-in-control-selection-p
                #:user-point-in-selection-p #:user-resize-element #:user-type-text #:user-wheel
                #:window-frame-element)
  (:import-from :clairn/script/navigation #:make-nav-history #:navigation-frame-pruned
                #:navigation-prune-forward
                #:navigation-restored #:navigation-scroll-restorer #:window-nav-history)
  (:import-from :clairn/script/editing #:editable-caret #:user-select-in-editing-host)
  (:import-from :clairn/script/composition #:composing-p #:composition-spans #:user-compose
                #:user-finish-composition)
  (:import-from :clairn/script/canvas #:element-canvas-image)
  (:import-from :clairn/script/media #:element-video-image)
  (:export #:*block-popups* #:*console-to-stderr* #:*load-frames* #:*navigation-client-id*
           #:make-client-id #:*navigation-controller*
           #:*navigation-load* #:*window* #:add-lisp-listener #:apply-document-policies
           #:attach-context #:blur-focused #:browsing-context #:browsing-context-p
           #:char-offset-units #:choose-select-option #:close-select #:composing-p
           #:composition-spans #:context-by-script #:context-closed #:context-loading
           #:context-name #:context-opener
           #:control-checked-p #:control-value #:destroy-window #:dispatch-animation-events
           #:dispatch-key-event #:dispatch-mouse-event #:dispatch-simple-event
           #:document-adopted-stylesheets #:dom-call #:dom-property #:editable-caret
           #:element-canvas-image #:element-stylesheet #:element-target #:element-video-image
           #:event-current-target #:event-p #:event-prevent-default #:event-property
           #:event-stop-propagation #:event-target #:event-type #:execute-script-text #:file-paths
           #:finish-document-load #:focus-element #:focus-fragment-target #:focus-start
           #:focused-element #:focused-window #:form-control-display-text #:frame-at-path
           #:frame-path #:frame-window #:freeze-window #:has-selection-p #:hold-scrollend #:host
           #:host-alert #:host-animation-frame #:host-confirm #:host-device-pixel-ratio
           #:host-element-metric #:host-element-rect #:host-fetch #:host-flush-layout
           #:host-frame-entry #:host-frame-history #:host-frame-host #:host-frame-removed
           #:host-frame-response #:host-get-cookies #:host-history-go #:host-history-go-to
           #:host-history-length #:host-history-push #:host-hit-test #:host-image-for-url
           #:host-image-url #:host-inner-text #:host-invalidate #:host-load-image #:host-navigate
           #:host-p #:host-prompt #:host-scroll-position #:host-scroll-to #:host-set-cookie
           #:host-style-engine #:host-title-changed #:host-user-agent #:host-viewport-size
           #:host-window-created #:link-open-flags #:load-document-with-scripts
           #:make-browsing-context #:make-host #:make-nav-history #:make-window
           #:manual-scroll-restoration-p #:navigation-frame-pruned #:navigation-init
           #:navigation-prune-forward
           #:navigation-restored #:navigation-scroll-restorer #:navigation-traverse
           #:navigation-traverse-away
           #:note-element-scroll #:notify-layout-done #:notify-popstate #:notify-resize
           #:notify-scroll #:open-select #:pressed-node #:queue-content-visibility-events
           #:release-scrollend #:remove-lisp-listener #:render-after-input #:restore-form-state #:restore-frame-entries
           #:run-animation-frames #:run-javascript-url #:save-form-state #:select-option-labels
           #:select-selected-option #:selection-intersection-test #:selection-intersects-p
           #:selection-node-span #:selection-string #:selection-text-spans
           #:inherit-opener-controller #:navigation-client-id
           #:service-worker-for-navigation #:service-worker-navigation-response
           #:service-worker-subresource-response #:set-dom-property #:set-hover-target
           #:smooth-behavior-p #:smooth-scroll-to #:take-hover-stale #:take-selection-dirty
           #:text-control-p #:thaw-window #:traverse-frame #:unload-window
           #:user-cancel-composition #:user-choose-files #:user-click #:user-clipboard-key
           #:user-commit-composition #:user-compose #:user-control-select-at
           #:user-control-select-to #:user-drag-cancel #:user-drag-image #:user-drag-outside-leave
           #:user-drag-outside-over #:user-drag-over #:user-drag-start #:user-draggable-at
           #:user-drop #:user-drop-files #:user-drop-text #:user-element-drag-start
           #:user-finish-composition #:user-focus-window #:user-key #:user-mouse-down
           #:user-mouse-up #:user-point-in-control-selection-p #:user-point-in-selection-p
           #:user-resize-element #:user-select-all #:user-select-at #:user-select-in-editing-host #:user-select-none
           #:user-select-to #:user-type-text #:user-wheel #:window #:window-console-hook
           #:window-data #:window-document #:window-errors #:window-eval #:window-eval-string
           #:window-frame-element #:window-host #:window-loop #:window-nav-entry
           #:window-nav-history #:window-p #:window-parent-window #:window-realm
           #:window-time-origin #:window-url #:with-window))
