;;;; Tests of the SVG color keywords written as #rrggbb for the rasterizer
;;;; (src/platform/svg-colors.lisp).

(defpackage :clairn.tests.svg-colors
  (:use :cl :clairn.test)
  (:import-from :clairn.platform #:svg-with-hex-colors))

(in-package :clairn.tests.svg-colors)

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
