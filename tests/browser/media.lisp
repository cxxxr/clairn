;;;; Tests of <video> and <audio>: the poster frame and the controls.
;;;; SBCL only (the pixels come from the SBCL canvas; page-pixel is in
;;;; stacking.lisp).

(in-package :clairn.browser.tests)

#-clysm
(defparameter +red-poster+
  "data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 width=%22160%22 height=%2290%22%3E%3Crect width=%22160%22 height=%2290%22 fill=%22red%22/%3E%3C/svg%3E")

#-clysm
(deftest video-shows-its-poster-at-its-size
  ;; the poster is the video's natural size and is painted in its box
  (let ((browser (open-test-browser
                  (format nil "<body style='margin:0'><video id=v poster='~A'></video>"
                          +red-poster+))))
    (is-equal "160x90"
              (browser-js browser "var r = v.getBoundingClientRect(); r.width + 'x' + r.height"))
    (is-equal #xFF0000 (page-pixel browser 80 45))
    (is-equal #xFFFFFF (page-pixel browser 200 45))))

#-clysm
(deftest video-poster-is-contained-and-controls-darken-the-bottom
  ;; object-fit: contain letterboxes the poster; with controls the
  ;; bottom of the frame is shaded and a timeline is drawn
  (let ((browser (open-test-browser
                  (format nil "<body style='margin:0'><video poster='~A' width=320 height=240 controls></video>"
                          +red-poster+))))
    ;; above the poster: the page shows through
    (is-equal #xFFFFFF (page-pixel browser 160 10))
    (is-equal #xFF0000 (page-pixel browser 160 60))
    ;; the bottom (under the poster) is dark
    (is (< (logand (page-pixel browser 160 236) #xFF) 40))))

#-clysm
(deftest video-without-poster-and-audio-controls
  ;; a video with a source but no poster is black (its frames are not
  ;; decoded); audio with controls is Chrome's gray pill, without them
  ;; it is not shown
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div><video src=x.mp4 width=200 height=100></video></div>
<div><video width=200 height=100></video></div>
<div><audio id=a controls src=x.mp3></audio></div><div><audio id=b src=x.mp3></audio></div>")))
    (is-equal #x000000 (page-pixel browser 100 50))
    (is-equal #xFFFFFF (page-pixel browser 100 150))
    (is-equal "300x54"
              (browser-js browser "var r = a.getBoundingClientRect(); r.width + 'x' + r.height"))
    (is-equal #xF1F3F4 (page-pixel browser 150 (+ 200 4 10)))
    (is-equal "0" (browser-js browser "String(b.getBoundingClientRect().height)"))))
