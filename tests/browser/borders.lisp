;;;; Tests of the colors of inset, outset, groove and ridge borders
;;;; (src/paint/paint.lisp), as Chrome draws them.

(defpackage :clairn-tests/browser/borders
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:open-test-browser #:page-pixel)
  (:import-from :clairn/css)
  (:import-from :clairn/paint/paint))

(in-package :clairn-tests/browser/borders)

(defun three-d (r g b)
  "The dark and the light color of a 3D border of R G B, as (r g b) lists."
  (multiple-value-bind (dark light)
      (clairn/paint/paint::three-d-colors (clairn/css:make-color r g b))
    (flet ((rgb (c) (list (clairn/css:color-r c) (clairn/css:color-g c) (clairn/css:color-b c))))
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

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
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

(deftest dashes-fit-the-side
  ;; as Chrome: a dash at each end, the gaps stretched or shrunk to fit
  (is-equal '((0d0 . 12d0) (20d0 . 32d0) (40d0 . 52d0))
            (clairn/paint/paint::dash-intervals 52d0 12d0 6d0))
  (is-equal '((0d0 . 16d0) (32d0 . 48d0)) (clairn/paint/paint::dash-intervals 48d0 16d0 8d0))
  (let ((dots (clairn/paint/paint::dash-intervals 50d0 5d0 5d0)))
    (is-equal 6 (length dots))
    (is-equal '(9d0 . 14d0) (second dots))
    (is-equal '(45d0 . 50d0) (car (last dots))))
  ;; too short for two dashes: solid
  (is-equal nil (clairn/paint/paint::dash-intervals 10d0 6d0 3d0)))

#-(and clysm (not clysm-native))
(deftest dotted-dashed-and-double-borders
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0'>
<div style='width:40px;height:40px;border:5px dotted black'></div>
<div style='width:40px;height:40px;border:7px double green'></div>
<div style='width:40px;height:40px;border:6px dashed red;border-left:6px solid blue'></div>")))
    ;; round dots: the center of the corner dot, not its corner; a gap
    (is-equal 0 (page-pixel browser 2 2))
    (is (> (page-pixel browser 0 0) #x808080))
    (is-equal #xFFFFFF (page-pixel browser 7 2))
    (is-equal 0 (page-pixel browser 11 2))
    ;; double: two lines of 2px with 3px between
    (is-equal '(#x008000 #x008000 #xFFFFFF #xFFFFFF #xFFFFFF #x008000 #x008000 #xFFFFFF)
              (loop for y from 50 below 58 collect (page-pixel browser 25 y)))
    ;; the inner line is a square inside the outer one
    (is-equal #xFFFFFF (page-pixel browser 5 53))
    ;; dashes of 12px with gaps of 8px from corner to corner; the
    ;; corner split on the diagonal with the left side
    (is-equal '(#xFF0000 #xFFFFFF #xFF0000 #xFFFFFF #xFF0000)
              (loop for x in '(10 16 25 36 46) collect (page-pixel browser x 106)))
    (is-equal #x0000FF (page-pixel browser 1 109))
    (is-equal #xFF0000 (page-pixel browser 4 105))))

(deftest closed-dashes-fit-the-path
  ;; round a closed path: as many gaps as dashes, the count whose gaps
  ;; are nearest the wanted one
  (is-equal '(10 4d0) (multiple-value-list (clairn/paint/paint::closed-dash-gap 100d0 6d0 4d0)))
  (is-equal 11 (clairn/paint/paint::closed-dash-gap 105d0 6d0 4d0))
  (is-equal 0 (clairn/paint/paint::closed-dash-gap 10d0 12d0 6d0)))

#-(and clysm (not clysm-native))
(deftest rounded-dotted-and-dashed-borders
  ;; the dots and the dashes go round the curves of the corners (not the
  ;; square corners of the box), starting where the top leaves the
  ;; top-left corner, as Chrome
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0'>
<div style='width:300px;height:80px;border:2px dashed black;border-radius:18px'></div>
<div style='width:200px;height:60px;border:6px dotted black;border-radius:30px'></div>")))
    ;; dashed: nothing at the corner of the box; a dash from x 18; a gap
    ;; after 6px; a dash on the curve of the top-left corner
    (is-equal #xFFFFFF (page-pixel browser 1 1))
    (is-equal #xFFFFFF (page-pixel browser 302 82))
    (is-equal 0 (page-pixel browser 19 1))
    (is-equal #xFFFFFF (page-pixel browser 25 1))
    (is (< (page-pixel browser 12 1) #x808080))
    ;; dotted: round dots centered on the middle line, the first where
    ;; the top leaves the corner; none at the corner of the box
    (is-equal #xFFFFFF (page-pixel browser 1 85))
    (is-equal 0 (page-pixel browser 30 87))
    (is-equal #xFFFFFF (page-pixel browser 36 87))))

#-(and clysm (not clysm-native))
(deftest transparent-borders-make-a-triangle
  ;; a transparent side has its width: the colored one meets it on a slant
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0'>
<div style='width:0;height:0;border:20px solid transparent;border-top-color:#000'></div>")))
    (is-equal 0 (page-pixel browser 20 3))
    (is-equal 0 (page-pixel browser 20 15))
    (is-equal #xFFFFFF (page-pixel browser 2 15))
    (is-equal #xFFFFFF (page-pixel browser 37 15))
    (is-equal #xFFFFFF (page-pixel browser 20 25))))
