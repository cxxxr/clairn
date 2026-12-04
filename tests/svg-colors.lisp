;;;; Tests of the SVG color keywords written as #rrggbb for the rasterizer
;;;; (src/platform/svg-colors.lisp).

(defpackage :clairn-tests/svg-colors
  (:use :cl :clairn/test)
  (:import-from :clairn/platform/svg-colors #:svg-with-hex-colors))

(in-package :clairn-tests/svg-colors)

(deftest svg-color-attributes-as-hex
  (is-equal "<svg><rect fill=\"#000080\" stroke='#800080'/></svg>"
            (svg-with-hex-colors "<svg><rect fill=\"navy\" stroke='Purple'/></svg>"))
  (is-equal "<stop stop-color=\"#ffa500\"/><feFlood flood-color=\"#00ff00\"/>"
            (svg-with-hex-colors "<stop stop-color=\"orange\"/><feFlood flood-color=\"lime\"/>"))
  (is-equal "<rect fill=\"none\"/>" (svg-with-hex-colors "<rect fill=\"transparent\"/>"))
  ;; a paint server with a fallback color
  (is-equal "<rect fill=\"url(#navy) #000080\"/>"
            (svg-with-hex-colors "<rect fill=\"url(#navy) navy\"/>")))

(deftest svg-color-other-text-unchanged
  (let ((text "<svg><rect id=\"navy\" class=\"orange\" fill=\"#123\" stroke=\"rgb(1,2,3)\"/><text>navy</text><!-- fill=\"navy\" --></svg>"))
    (is (eq text (svg-with-hex-colors text))))
  (is-equal "<path stroke-width=\"2\" fill=\"#808000\"/>"
            (svg-with-hex-colors "<path stroke-width=\"2\" fill=\"olive\"/>")))

(deftest svg-color-style-declarations
  (is-equal "<rect style=\"stroke-width: 2; fill: #000080 ; stroke:#ffa500\"/>"
            (svg-with-hex-colors "<rect style=\"stroke-width: 2; fill: navy ; stroke:orange\"/>"))
  (is-equal "<style>.navy { fill: #000080 } a:hover{stroke:#800080}</style><g class=\"navy\"/>"
            (svg-with-hex-colors
             "<style>.navy { fill: navy } a:hover{stroke:purple}</style><g class=\"navy\"/>"))
  (is-equal "<style><![CDATA[ rect { fill: #00ff00 } ]]></style>"
            (svg-with-hex-colors "<style><![CDATA[ rect { fill: lime } ]]></style>")))

(deftest svg-color-functions-as-hex
  ;; hsl() and the rgb() forms nanosvg does not read become #rrggbb
  (is-equal "<rect fill=\"#e61919\"/>" (svg-with-hex-colors "<rect fill=\"hsl(0,80%,50%)\"/>"))
  (is-equal "<rect fill=\"#00ff00\"/>" (svg-with-hex-colors "<rect fill=\"HSL(120deg 100% 50%)\"/>"))
  (is-equal "<rect fill=\"#0000ff\"/>" (svg-with-hex-colors "<rect fill=\"hsl(0.6666667turn, 100%, 50%)\"/>"))
  (is-equal "<rect fill=\"#ff8000\"/>" (svg-with-hex-colors "<rect fill=\"rgb(255 128 0)\"/>"))
  (is-equal "<rect stroke=\"#ff0000\"/>" (svg-with-hex-colors "<rect stroke=\"rgb(255.0,0,0)\"/>"))
  ;; with alpha: the opacity property as well
  (is-equal "<rect fill=\"#ff0000\" fill-opacity=\"0.500\"/>"
            (svg-with-hex-colors "<rect fill=\"rgba(255,0,0,0.5)\"/>"))
  (is-equal "<rect style=\"fill:#0000ff;fill-opacity:0.250\"/>"
            (svg-with-hex-colors "<rect style=\"fill:hsl(240 100% 50% / 25%)\"/>"))
  (is-equal "<rect fill=\"none\"/>" (svg-with-hex-colors "<rect fill=\"rgba(0,0,0,0)\"/>"))
  ;; what is not a color stays
  (is-equal "<rect fill=\"hsl(var(--h),50%,50%)\"/>"
            (svg-with-hex-colors "<rect fill=\"hsl(var(--h),50%,50%)\"/>")))
