;;;; Tests of the colors of inset, outset, groove and ridge borders
;;;; (src/paint/paint.lisp), as Chrome draws them.

(in-package :clairn.browser.tests)

(defun three-d (r g b)
  "The dark and the light color of a 3D border of R G B, as (r g b) lists."
  (multiple-value-bind (dark light)
      (clairn.paint::three-d-colors (clairn.css:make-color r g b))
    (flet ((rgb (c) (list (clairn.css:color-r c) (clairn.css:color-g c) (clairn.css:color-b c))))
      (list (rgb dark) (rgb light)))))

(deftest three-d-border-colors
  ;; the values Chrome draws: black is first lightened to #545454, a
  ;; color near white is the light side itself
  (is-equal '((84 84 84) (168 168 168)) (three-d 0 0 0))
  (is-equal '((44 44 44) (212 212 212)) (three-d 128 128 128))
  (is-equal '((171 171 171) (255 255 255)) (three-d 255 255 255))
  (is-equal '((166 166 166) (250 250 250)) (three-d 250 250 250))
  (is-equal '((116 116 116) (200 200 200)) (three-d 32 32 32))
  (is-equal '((0 0 0) (117 117 117)) (three-d 33 33 33))
  (is-equal '((171 0 0) (255 0 0)) (three-d 255 0 0)))

#-clysm
(deftest inset-and-outset-border-sides
  ;; inset: the top and the left dark; an iframe's border (2px inset in
  ;; currentcolor) is #EEEEEE's: #9A9A9A at the top, #EEEEEE at the bottom
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='width:20px;height:20px;border:4px inset red'></div><div style='width:20px;height:20px;border:4px outset red'></div><iframe style='display:block;width:20px;height:20px'></iframe>")))
    (is-equal #xAB0000 (page-pixel browser 14 1))
    (is-equal #xAB0000 (page-pixel browser 1 14))
    (is-equal #xFF0000 (page-pixel browser 14 26))
    (is-equal #xFF0000 (page-pixel browser 26 14))
    (is-equal #xFF0000 (page-pixel browser 14 29))
    (is-equal #xAB0000 (page-pixel browser 14 54))
    (is-equal #x9A9A9A (page-pixel browser 12 57))
    (is-equal #xEEEEEE (page-pixel browser 12 78))))

#-clysm
(deftest groove-border-halves-and-mitered-corners
  ;; a groove: the outer half of the top dark and the inner half light;
  ;; the corners are split on the diagonal
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='width:20px;height:20px;border:4px groove red;border-left-color:blue'></div>")))
    (is-equal #xAB0000 (page-pixel browser 14 0))
    (is-equal #xFF0000 (page-pixel browser 14 3))
    (is-equal #xAB0000 (page-pixel browser 3 0))
    (is-equal #x0000AB (page-pixel browser 0 14))
    (is-equal #x0000AB (page-pixel browser 0 3))))
