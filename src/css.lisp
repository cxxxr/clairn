;;;; CSS: the syntax, selectors, values and properties, the cascade and the
;;;; computed styles, and the animations.
;;;;
;;;; The entry of src/css/, which re-exports the names the other parts use.

(defpackage :clairn/css
  (:use)
  (:import-from :clairn/css/syntax #:tokenize #:ident-p #:ident-name #:ident-is #:fn-p #:fn-name
                #:fn-args #:token-number-p #:token-percentage-p #:token-dimension-p
                #:parse-component-values #:component-values-from-string #:strip-ws
                #:split-on-comma #:split-on-ws #:css-escape-ident #:serialize-component-values
                #:serialize-tokens #:stylesheet #:make-stylesheet #:stylesheet-rules
                #:stylesheet-url #:stylesheet-referrer #:stylesheet-origin #:stylesheet-tokens
                #:stylesheet-disabled #:stylesheet-media #:stylesheet-owner #:stylesheet-data
                #:rule #:rule-sheet #:rule-order #:decl #:make-decl #:decl-name #:decl-value
                #:decl-important #:decl-text #:decl-parsed #:style-rule #:style-rule-p
                #:style-rule-parent #:style-rule-selector-tokens #:style-rule-selectors
                #:style-rule-body #:at-rule #:at-rule-p #:at-rule-name #:at-rule-prelude
                #:at-rule-has-block #:at-rule-rules #:at-rule-body #:style-rule-children
                #:style-rule-declarations #:at-rule-declarations #:parse-stylesheet
                #:parse-declaration-list)
  (:import-from :clairn/css/selector #:+state-hover+ #:+state-active+ #:+state-focus+
                #:children-structural-p
                #:+state-target+ #:+state-focus-visible+ #:+state-checked+ #:+state-visited+
                #:+state-focus-within+ #:set-target-element #:*quirks-mode* #:*scope-element*
                #:*shadow-host* #:compound #:compound-tag #:compound-id #:compound-classes
                #:compound-tests #:compound-combinator #:csel-p #:copy-csel #:csel-compounds
                #:csel-specificity #:csel-pseudo-element #:csel-part-names #:csel-part-tests
                #:csel-part-pseudo-element #:csel-part-copies #:make-specificity
                #:parse-selector-list #:selector-list-from-string #:rule-selectors
                #:matches-csel-p #:matches-selector-list-p #:*ancestor-filters*
                #:make-ancestor-filters #:csel-key #:query-selector-all #:query-selector
                #:element-closest #:element-directionality)
  (:import-from :clairn/css/values #:dim #:make-dim #:dim-p #:dim-value #:dim-unit #:pct
                #:make-pct #:pct-p #:pct-value #:calc #:calc-p #:calc-tree #:color #:make-color
                #:color-p #:color-r #:color-g #:color-b #:color-a #:*url-referrer*
                #:*device-pixel-ratio* #:css-url #:make-css-url #:css-url-p #:css-url-referrer
                #:css-url-string #:css-url-resolution #:gradient #:make-gradient #:gradient-p
                #:gradient-kind #:gradient-repeating #:gradient-args #:gradient-stops
                #:gradient-interpolation #:light-dark #:make-light-dark #:light-dark-p
                #:light-dark-light #:light-dark-dark #:resolve-scheme #:light-color
                #:+transparent+ #:+black+ #:+white+ #:color-equal #:*base-url* #:keyword-of
                #:value-keyword #:parse-length #:parse-length-percentage #:parse-number-value
                #:parse-integer-value #:parse-calc #:*em* #:*rem* #:*vw* #:*vh* #:*line-height-px*
                #:compute-length #:compute-value #:lp-auto-p #:resolve-lp #:resolve-lp-or-zero
                #:lp-definite-p #:parse-color #:color-string #:parse-image #:format-px
                #:serialize-value)
  (:import-from :clairn/css/properties #:prop #:prop-p #:prop-name #:prop-index #:prop-inherited
                #:prop-initial #:prop-parser #:prop-compute #:find-prop #:property-known-p
                #:+custom-properties+ #:+style-flags+ #:style-ref #:pending #:pending-p
                #:pending-values #:pending-shorthand #:pending-longhand #:pending-base-url
                #:pending-referrer #:origin-x #:origin-y #:origin-z #:aspect-ratio-number
                #:individual-transform-functions #:transformed-style-p #:parse-easing
                #:easing-string #:+display+ #:+position+ #:+top+ #:+right+ #:+bottom+ #:+left+
                #:+float+ #:+clear+ #:+z-index+ #:+box-sizing+ #:+width+ #:+height+ #:+min-width+
                #:+min-height+ #:+max-width+ #:+max-height+ #:+margin-top+ #:+margin-right+
                #:+margin-bottom+ #:+margin-left+ #:+padding-top+ #:+padding-right+
                #:+padding-bottom+ #:+padding-left+ #:+border-top-width+ #:+border-right-width+
                #:+border-bottom-width+ #:+border-left-width+ #:+border-top-style+
                #:+border-right-style+ #:+border-bottom-style+ #:+border-left-style+
                #:+border-top-color+ #:+border-right-color+ #:+border-bottom-color+
                #:+border-left-color+ #:+border-top-left-radius+ #:+border-top-right-radius+
                #:+border-bottom-right-radius+ #:+border-bottom-left-radius+ #:+overflow-x+
                #:+overflow-y+ #:+overflow-anchor+ #:+scrollbar-gutter+ #:+scrollbar-width+
                #:+visibility+ #:+opacity+ #:+aspect-ratio+ #:+color+ #:+font-family+
                #:+font-size+ #:+font-weight+ #:+font-style+ #:+font-variant-caps+
                #:+font-stretch+ #:+font-size-adjust+ #:+line-height+ #:+text-align+
                #:+text-align-last+ #:+text-indent+ #:+text-transform+ #:+text-decoration-line+
                #:+text-decoration-color+ #:+text-decoration-style+ #:+text-decoration-thickness+
                #:+text-underline-offset+ #:+letter-spacing+ #:+word-spacing+ #:+white-space+
                #:+word-break+ #:+overflow-wrap+ #:+line-break+ #:+text-spacing-trim+
                #:+text-autospace+ #:+text-overflow+ #:+text-box-trim+ #:+text-box-edge+
                #:+vertical-align+ #:+direction+ #:+unicode-bidi+ #:+writing-mode+
                #:+text-orientation+ #:+text-combine-upright+ #:+tab-size+ #:+hyphens+
                #:+font-feature-settings+ #:+font-variation-settings+ #:+text-shadow+
                #:+ruby-position+ #:+ruby-align+ #:+background-color+ #:+background-image+
                #:+background-position+ #:+background-size+ #:+background-repeat+
                #:+background-attachment+ #:+background-origin+ #:+background-clip+
                #:+list-style-type+ #:+list-style-position+ #:+list-style-image+
                #:+border-collapse+ #:+border-spacing+ #:+caption-side+ #:+table-layout+
                #:+empty-cells+ #:+flex-direction+ #:+flex-wrap+ #:+flex-grow+ #:+flex-shrink+
                #:+flex-basis+ #:+justify-content+ #:+align-items+ #:+align-self+
                #:+align-content+ #:+justify-items+ #:+justify-self+ #:+order+ #:+row-gap+
                #:+column-gap+ #:+grid-template-columns+ #:+grid-template-rows+
                #:+grid-template-areas+ #:+grid-auto-flow+ #:+grid-auto-columns+
                #:+grid-auto-rows+ #:+grid-row-start+ #:+grid-row-end+ #:+grid-column-start+
                #:+grid-column-end+ #:+cursor+ #:+outline-width+ #:+outline-style+
                #:+outline-color+ #:+outline-offset+ #:+box-shadow+ #:+transform+ #:+translate+
                #:+transform-origin+ #:+transform-style+ #:+content+ #:+counter-reset+
                #:+counter-increment+ #:+counter-set+ #:+quotes+ #:+object-fit+
                #:+object-position+ #:+pointer-events+ #:+user-select+ #:+appearance+ #:+resize+
                #:+filter+ #:+clip-path+ #:+clip+ #:+mask-image+ #:+mask-position+ #:+mask-size+
                #:+mask-repeat+ #:+mask-origin+ #:+mask-clip+ #:+mask-mode+ #:+mask-composite+
                #:+will-change+ #:+contain+ #:+perspective+ #:+perspective-origin+
                #:+backface-visibility+ #:+container-type+ #:+container-name+ #:+isolation+
                #:+mix-blend-mode+ #:+column-count+ #:+column-width+ #:+transition-property+
                #:+transition-duration+ #:+transition-delay+ #:+transition-timing-function+
                #:+transition-behavior+ #:+animation-name+ #:+animation-duration+
                #:+animation-delay+ #:+animation-iteration-count+ #:+animation-direction+
                #:+animation-fill-mode+ #:+animation-play-state+ #:+animation-timing-function+
                #:+animation-composition+ #:+animation-timeline+ #:+animation-range-start+
                #:+animation-range-end+ #:+scroll-timeline-name+ #:+scroll-timeline-axis+
                #:+view-timeline-name+ #:+view-timeline-axis+ #:+view-timeline-inset+
                #:+timeline-scope+ #:+scroll-behavior+ #:+scroll-margin-top+
                #:+scroll-margin-right+ #:+scroll-margin-bottom+ #:+scroll-margin-left+
                #:+scroll-padding-top+ #:+scroll-padding-right+ #:+scroll-padding-bottom+
                #:+scroll-padding-left+ #:+caret-color+ #:+accent-color+ #:+color-scheme+
                #:+content-visibility+ #:+contain-intrinsic-width+ #:+contain-intrinsic-height+ #:+-webkit-line-clamp+ #:+-webkit-box-orient+
                #:+text-wrap-mode+ #:+text-wrap-style+ #:+fill+ #:+stroke+ #:+stroke-width+ #:+fill-opacity+
                #:+stroke-opacity+ #:+fill-rule+ #:+stroke-linecap+ #:+stroke-linejoin+
                #:+backdrop-filter+ #:+scrollbar-color+ #:+touch-action+ #:+rotate+ #:+scale+
                #:+offset-path+ #:+paint-order+ #:+overscroll-behavior-x+
                #:+overscroll-behavior-y+ #:+scroll-snap-type+ #:+scroll-snap-align+
                #:+shape-outside+ #:+background-blend-mode+ #:+text-emphasis-style+
                #:+text-emphasis-color+ #:+text-emphasis-position+ #:+font-kerning+
                #:+font-variant-ligatures+ #:+font-variant-numeric+ #:+font-optical-sizing+
                #:+text-rendering+ #:+hyphenate-character+ #:+font-palette+
                #:+forced-color-adjust+ #:+print-color-adjust+ #:+image-rendering+ #:+zoom+
                #:+-clairn-quirky-margins+ #:+-clairn-author-decorated+ #:+-clairn-generation+
                #:+-clairn-inline-positioned+ #:+prop-count+ #:*props* #:shorthand-longhands
                #:css-wide-keyword-p #:parse-property-value #:expand-declaration)
  (:import-from :clairn/css/media #:*media-width* #:*media-height* #:media-matches-p
                #:supports-condition-p)
  (:import-from :clairn/css/vars #:registered-property-p #:registered-name
                #:build-registered-property #:style-custom-property #:style-custom-property-text
                #:style-custom-property-source-text #:style-substitute-var-text #:same-style-p)
  (:import-from :clairn/css/container #:container-query #:container-query-p #:container-query-name
                #:container-query-condition #:container-query-axes
                #:container-query-scroll-state-p #:container-size-type
                #:container-scroll-state-type-p #:vertical-writing-mode-p #:scrolls-from-the-right-p
                #:scrolls-from-the-bottom-p #:physical-axis
                #:container-known-axes #:container-supports-query-p #:parse-container-prelude
                #:container-condition-matches-p)
  (:import-from :clairn/css/ua #:*ua-stylesheet-source* #:*noscript-source*
                #:*json-document-source* #:json-mime-type-p #:*quirks-stylesheet-source*
                #:presentational-hints)
  (:import-from :clairn/css/cascade #:style-engine #:style-engine-p #:engine-document
                #:engine-anonymous-styles
                #:engine-author-sheets #:engine-containers #:engine-width #:engine-height
                #:engine-resolution #:engine-scripting #:engine-animations #:engine-animation-ids
                #:engine-animation-hook #:engine-animations-live #:engine-time-origin
                #:engine-clock #:engine-scroll-progress #:make-style-engine #:engine-sheets
                #:engine-all-sheets #:engine-invalidate #:engine-set-author-sheets #:engine-set-viewport
                #:stylesheet-import-rules #:font-face-rules #:keyframes-rules #:initial-style
                #:*minimum-logical-font-size* #:color-scheme-dark-p #:update-container-sizes
                #:update-container-scroll-states #:style-display #:style-none-p #:used-color
                #:timeline-offset-px #:computed-value-string #:property-value-string
                #:author-declarations #:principal-writing-mode)
  (:import-from :clairn/css/animation #:+forever+ #:apply-easing #:easing-from-string
                #:note-logical-pairs #:keyframes-rule-name #:keyframe-key-percentages
                #:keyframe-rule-percentages #:keyframe-rule-key-text #:set-keyframe-rule-key
                #:keyframes-rule-p #:keyframe-rule-p #:keyframe-rules #:parse-keyframe-rule
                #:interpolate-property #:anim #:anim-p #:anim-id #:anim-kind #:anim-engine
                #:anim-target #:anim-pseudo #:anim-name #:anim-frames #:anim-property #:anim-delay
                #:anim-end-delay #:anim-duration #:anim-iterations #:anim-iteration-start
                #:anim-direction #:anim-fill #:anim-easing #:anim-start-time #:anim-hold-time
                #:anim-rate #:anim-pending #:anim-time-offset #:anim-replace-state #:anim-scripted
                #:anim-markup #:anim-timing-overrides #:timeline-time #:animation-by-id
                #:animation-effect-end #:animation-current-time #:animation-play-state
                #:animation-play #:animation-pause #:animation-finish #:animation-make-pending
                #:animation-persist #:animation-cancel #:animation-reverse #:animation-set-rate
                #:animation-set-current-time #:animation-set-start-time #:animation-set-timeline
                #:animation-computed-timing #:animation-relevant-p)
  (:import-from :clairn/css/style #:restyle-containers #:compute-element-style #:pseudo-style
                #:pseudo-may-show-images-p #:pseudo-may-have-content-p
                #:*style-changes* #:paint-only-change-p #:animated-pseudo-elements
                #:style-document #:style-subtree #:element-computed-style)
  (:import-from :clairn/css/animation-api #:make-script-animation #:set-animation-frames
                #:set-animation-timing #:animation-keyframes-for-script #:animation-current-values
                #:element-animations #:document-animations #:scroll-timeline-changes
                #:update-animations)
  (:import-from :clairn/css/fontface #:font-face #:font-face-p #:font-face-family
                #:font-face-sources #:font-face-weight-min #:font-face-weight-max
                #:font-face-weight-auto #:font-face-italic #:font-face-stretch #:font-face-ranges
                #:font-face-size-adjust #:font-face-referrer #:font-stretch-percent
                #:parse-font-face #:font-face-covers-p #:engine-font-faces
                #:font-face-descriptor-entries)
  (:export #:children-structural-p #:tokenize #:ident-p #:ident-name #:ident-is #:fn-p #:fn-name #:fn-args
           #:token-number-p #:token-percentage-p #:token-dimension-p #:parse-component-values
           #:component-values-from-string #:strip-ws #:split-on-comma #:split-on-ws
           #:css-escape-ident #:serialize-component-values #:serialize-tokens #:stylesheet
           #:make-stylesheet #:stylesheet-rules #:stylesheet-url #:stylesheet-referrer
           #:stylesheet-origin #:stylesheet-tokens #:stylesheet-disabled #:stylesheet-media
           #:stylesheet-owner #:stylesheet-data #:rule #:rule-sheet #:rule-order #:decl
           #:make-decl #:decl-name #:decl-value #:decl-important #:decl-text #:decl-parsed
           #:style-rule #:style-rule-p #:style-rule-parent #:style-rule-selector-tokens
           #:style-rule-selectors #:style-rule-body #:at-rule #:at-rule-p #:at-rule-name
           #:at-rule-prelude #:at-rule-has-block #:at-rule-rules #:at-rule-body
           #:style-rule-children #:style-rule-declarations #:at-rule-declarations
           #:parse-stylesheet #:parse-declaration-list #:+state-hover+ #:+state-active+
           #:+state-focus+ #:+state-target+ #:+state-focus-visible+ #:+state-checked+
           #:+state-visited+ #:+state-focus-within+ #:set-target-element #:*quirks-mode*
           #:*scope-element* #:*shadow-host* #:compound #:compound-tag #:compound-id
           #:compound-classes #:compound-tests #:compound-combinator #:csel-p #:copy-csel
           #:csel-compounds #:csel-specificity #:csel-pseudo-element #:csel-part-names
           #:csel-part-tests #:csel-part-pseudo-element #:csel-part-copies #:make-specificity
           #:parse-selector-list #:selector-list-from-string #:rule-selectors #:matches-csel-p
           #:matches-selector-list-p #:*ancestor-filters* #:make-ancestor-filters #:csel-key
           #:query-selector-all #:query-selector #:element-closest #:element-directionality #:dim
           #:make-dim #:dim-p #:dim-value #:dim-unit #:pct #:make-pct #:pct-p #:pct-value #:calc
           #:calc-p #:calc-tree #:color #:make-color #:color-p #:color-r #:color-g #:color-b
           #:color-a #:*url-referrer* #:*device-pixel-ratio* #:css-url #:make-css-url #:css-url-p
           #:css-url-referrer #:css-url-string #:css-url-resolution #:gradient #:make-gradient
           #:gradient-p #:gradient-kind #:gradient-repeating #:gradient-args #:gradient-stops
           #:gradient-interpolation #:light-dark #:make-light-dark #:light-dark-p
           #:light-dark-light #:light-dark-dark #:resolve-scheme #:light-color #:+transparent+
           #:+black+ #:+white+ #:color-equal #:*base-url* #:keyword-of #:value-keyword
           #:parse-length #:parse-length-percentage #:parse-number-value #:parse-integer-value
           #:parse-calc #:*em* #:*rem* #:*vw* #:*vh* #:*line-height-px* #:compute-length
           #:compute-value #:lp-auto-p #:resolve-lp #:resolve-lp-or-zero #:lp-definite-p
           #:parse-color #:color-string #:parse-image #:format-px #:serialize-value #:prop
           #:prop-p #:prop-name #:prop-index #:prop-inherited #:prop-initial #:prop-parser
           #:prop-compute #:find-prop #:property-known-p #:+custom-properties+ #:+style-flags+
           #:style-ref #:pending #:pending-p #:pending-values #:pending-shorthand
           #:pending-longhand #:pending-base-url #:pending-referrer #:origin-x #:origin-y
           #:origin-z #:aspect-ratio-number #:individual-transform-functions #:transformed-style-p
           #:parse-easing #:easing-string #:+display+ #:+position+ #:+top+ #:+right+ #:+bottom+
           #:+left+ #:+float+ #:+clear+ #:+z-index+ #:+box-sizing+ #:+width+ #:+height+
           #:+min-width+ #:+min-height+ #:+max-width+ #:+max-height+ #:+margin-top+
           #:+margin-right+ #:+margin-bottom+ #:+margin-left+ #:+padding-top+ #:+padding-right+
           #:+padding-bottom+ #:+padding-left+ #:+border-top-width+ #:+border-right-width+
           #:+border-bottom-width+ #:+border-left-width+ #:+border-top-style+
           #:+border-right-style+ #:+border-bottom-style+ #:+border-left-style+
           #:+border-top-color+ #:+border-right-color+ #:+border-bottom-color+
           #:+border-left-color+ #:+border-top-left-radius+ #:+border-top-right-radius+
           #:+border-bottom-right-radius+ #:+border-bottom-left-radius+ #:+overflow-x+
           #:+overflow-y+ #:+overflow-anchor+ #:+scrollbar-gutter+ #:+scrollbar-width+
           #:+visibility+ #:+opacity+ #:+aspect-ratio+ #:+color+ #:+font-family+ #:+font-size+
           #:+font-weight+ #:+font-style+ #:+font-variant-caps+ #:+font-stretch+
           #:+font-size-adjust+ #:+line-height+ #:+text-align+ #:+text-align-last+ #:+text-indent+
           #:+text-transform+ #:+text-decoration-line+ #:+text-decoration-color+
           #:+text-decoration-style+ #:+text-decoration-thickness+ #:+text-underline-offset+
           #:+letter-spacing+ #:+word-spacing+ #:+white-space+ #:+word-break+ #:+overflow-wrap+
           #:+line-break+ #:+text-spacing-trim+ #:+text-autospace+ #:+text-overflow+
           #:+text-box-trim+ #:+text-box-edge+ #:+vertical-align+ #:+direction+ #:+unicode-bidi+
           #:+writing-mode+ #:+text-orientation+ #:+text-combine-upright+ #:+tab-size+ #:+hyphens+
           #:+font-feature-settings+ #:+font-variation-settings+ #:+text-shadow+ #:+ruby-position+
           #:+ruby-align+ #:+background-color+ #:+background-image+ #:+background-position+
           #:+background-size+ #:+background-repeat+ #:+background-attachment+
           #:+background-origin+ #:+background-clip+ #:+list-style-type+ #:+list-style-position+
           #:+list-style-image+ #:+border-collapse+ #:+border-spacing+ #:+caption-side+
           #:+table-layout+ #:+empty-cells+ #:+flex-direction+ #:+flex-wrap+ #:+flex-grow+
           #:+flex-shrink+ #:+flex-basis+ #:+justify-content+ #:+align-items+ #:+align-self+
           #:+align-content+ #:+justify-items+ #:+justify-self+ #:+order+ #:+row-gap+
           #:+column-gap+ #:+grid-template-columns+ #:+grid-template-rows+ #:+grid-template-areas+
           #:+grid-auto-flow+ #:+grid-auto-columns+ #:+grid-auto-rows+ #:+grid-row-start+
           #:+grid-row-end+ #:+grid-column-start+ #:+grid-column-end+ #:+cursor+ #:+outline-width+
           #:+outline-style+ #:+outline-color+ #:+outline-offset+ #:+box-shadow+ #:+transform+
           #:+translate+ #:+transform-origin+ #:+transform-style+ #:+content+ #:+counter-reset+
           #:+counter-increment+ #:+counter-set+ #:+quotes+ #:+object-fit+ #:+object-position+
           #:+pointer-events+ #:+user-select+ #:+appearance+ #:+resize+ #:+filter+ #:+clip-path+
           #:+clip+ #:+mask-image+ #:+mask-position+ #:+mask-size+ #:+mask-repeat+ #:+mask-origin+
           #:+mask-clip+ #:+mask-mode+ #:+mask-composite+ #:+will-change+ #:+contain+
           #:+perspective+ #:+perspective-origin+ #:+backface-visibility+ #:+container-type+
           #:+container-name+ #:+isolation+ #:+mix-blend-mode+ #:+column-count+ #:+column-width+
           #:+transition-property+ #:+transition-duration+ #:+transition-delay+
           #:+transition-timing-function+ #:+transition-behavior+ #:+animation-name+
           #:+animation-duration+ #:+animation-delay+ #:+animation-iteration-count+
           #:+animation-direction+ #:+animation-fill-mode+ #:+animation-play-state+
           #:+animation-timing-function+ #:+animation-composition+ #:+animation-timeline+
           #:+animation-range-start+ #:+animation-range-end+ #:+scroll-timeline-name+
           #:+scroll-timeline-axis+ #:+view-timeline-name+ #:+view-timeline-axis+
           #:+view-timeline-inset+ #:+timeline-scope+ #:+scroll-behavior+ #:+scroll-margin-top+
           #:+scroll-margin-right+ #:+scroll-margin-bottom+ #:+scroll-margin-left+
           #:+scroll-padding-top+ #:+scroll-padding-right+ #:+scroll-padding-bottom+
           #:+scroll-padding-left+ #:+caret-color+ #:+accent-color+ #:+color-scheme+
           #:+content-visibility+ #:+contain-intrinsic-width+ #:+contain-intrinsic-height+ #:+-webkit-line-clamp+ #:+-webkit-box-orient+ #:+text-wrap-mode+ #:+text-wrap-style+
           #:+fill+ #:+stroke+ #:+stroke-width+ #:+fill-opacity+ #:+stroke-opacity+ #:+fill-rule+
           #:+stroke-linecap+ #:+stroke-linejoin+ #:+backdrop-filter+ #:+scrollbar-color+
           #:+touch-action+ #:+rotate+ #:+scale+ #:+offset-path+ #:+paint-order+
           #:+overscroll-behavior-x+ #:+overscroll-behavior-y+ #:+scroll-snap-type+
           #:+scroll-snap-align+ #:+shape-outside+ #:+background-blend-mode+
           #:+text-emphasis-style+ #:+text-emphasis-color+ #:+text-emphasis-position+
           #:+font-kerning+ #:+font-variant-ligatures+ #:+font-variant-numeric+
           #:+font-optical-sizing+ #:+text-rendering+ #:+hyphenate-character+ #:+font-palette+
           #:+forced-color-adjust+ #:+print-color-adjust+ #:+image-rendering+ #:+zoom+
           #:+-clairn-quirky-margins+ #:+-clairn-author-decorated+ #:+-clairn-generation+
           #:+-clairn-inline-positioned+ #:+prop-count+ #:*props* #:shorthand-longhands
           #:css-wide-keyword-p #:parse-property-value #:expand-declaration #:*media-width*
           #:*media-height* #:media-matches-p #:supports-condition-p #:registered-property-p
           #:registered-name #:build-registered-property #:style-custom-property
           #:style-custom-property-text #:style-custom-property-source-text #:style-substitute-var-text #:container-query
           #:container-query-p #:container-query-name #:container-query-condition
           #:container-query-axes #:container-query-scroll-state-p #:container-size-type
           #:container-scroll-state-type-p #:vertical-writing-mode-p #:scrolls-from-the-right-p
           #:scrolls-from-the-bottom-p #:physical-axis
           #:container-known-axes #:container-supports-query-p #:parse-container-prelude
           #:container-condition-matches-p #:*ua-stylesheet-source* #:*noscript-source*
           #:*json-document-source* #:json-mime-type-p #:*quirks-stylesheet-source*
           #:presentational-hints #:style-engine #:style-engine-p #:engine-document
           #:engine-anonymous-styles
           #:engine-author-sheets #:engine-containers #:engine-width #:engine-height
           #:engine-resolution #:engine-scripting #:engine-animations #:engine-animation-ids
           #:engine-animation-hook #:engine-animations-live #:engine-time-origin #:engine-clock
           #:engine-scroll-progress #:make-style-engine #:engine-sheets #:engine-all-sheets
           #:engine-invalidate #:engine-set-author-sheets #:engine-set-viewport #:stylesheet-import-rules
           #:font-face-rules #:keyframes-rules #:initial-style #:*minimum-logical-font-size*
           #:color-scheme-dark-p #:update-container-sizes #:update-container-scroll-states
           #:style-display #:style-none-p #:used-color #:timeline-offset-px
           #:computed-value-string #:property-value-string #:author-declarations
           #:principal-writing-mode #:+forever+
           #:apply-easing #:easing-from-string #:note-logical-pairs #:keyframes-rule-name
           #:keyframe-key-percentages #:keyframe-rule-percentages #:keyframe-rule-key-text
           #:set-keyframe-rule-key #:keyframes-rule-p #:keyframe-rule-p #:keyframe-rules
           #:parse-keyframe-rule #:interpolate-property #:anim #:anim-p #:anim-id #:anim-kind
           #:anim-engine #:anim-target #:anim-pseudo #:anim-name #:anim-frames #:anim-property
           #:anim-delay #:anim-end-delay #:anim-duration #:anim-iterations #:anim-iteration-start
           #:anim-direction #:anim-fill #:anim-easing #:anim-start-time #:anim-hold-time
           #:anim-rate #:anim-pending #:anim-time-offset #:anim-replace-state #:anim-scripted
           #:anim-markup #:anim-timing-overrides #:timeline-time #:animation-by-id
           #:animation-effect-end #:animation-current-time #:animation-play-state #:animation-play
           #:animation-pause #:animation-finish #:animation-make-pending #:animation-persist
           #:animation-cancel #:animation-reverse #:animation-set-rate
           #:animation-set-current-time #:animation-set-start-time #:animation-set-timeline
           #:animation-computed-timing #:animation-relevant-p #:restyle-containers
           #:compute-element-style #:pseudo-style #:pseudo-may-show-images-p
           #:pseudo-may-have-content-p #:*style-changes*
           #:paint-only-change-p #:same-style-p
           #:animated-pseudo-elements #:style-document #:style-subtree #:element-computed-style
           #:make-script-animation #:set-animation-frames #:set-animation-timing
           #:animation-keyframes-for-script #:animation-current-values #:element-animations
           #:document-animations #:scroll-timeline-changes #:update-animations #:font-face
           #:font-face-p #:font-face-family #:font-face-sources #:font-face-weight-min
           #:font-face-weight-max #:font-face-weight-auto #:font-face-italic #:font-face-stretch
           #:font-face-ranges #:font-face-size-adjust #:font-face-referrer #:font-stretch-percent
           #:parse-font-face #:font-face-covers-p #:engine-font-faces
           #:font-face-descriptor-entries))
