;;;; Tests of <video> and <audio>: the poster frame and the controls.
;;;; SBCL only (the pixels come from the SBCL canvas; page-pixel is in
;;;; stacking.lisp).

(defpackage :clairn-tests/browser/media
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:browser-js #:open-test-browser #:page-pixel)
  (:import-from :clairn/browser)
  (:import-from :clairn/canvas)
  (:import-from :clairn/media)
  (:import-from :clairn/platform))

(in-package :clairn-tests/browser/media)

(defparameter +blue-poster+
  "data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 width=%22100%22 height=%22100%22%3E%3Crect width=%22100%22 height=%22100%22 fill=%22blue%22/%3E%3C/svg%3E")

(defparameter +red-poster+
  "data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 width=%22160%22 height=%2290%22%3E%3Crect width=%22160%22 height=%2290%22 fill=%22red%22/%3E%3C/svg%3E")

#-(and clysm (not clysm-native))
(deftest video-shows-its-poster-at-its-size
  ;; the poster is the video's natural size and is painted in its box
  (let ((browser (open-test-browser
                  (format nil "<body style='margin:0'><video id=v poster='~A'></video>"
                          +red-poster+))))
    (is-equal "160x90"
              (browser-js browser "var r = v.getBoundingClientRect(); r.width + 'x' + r.height"))
    (is-equal #xFF0000 (page-pixel browser 80 45))
    (is-equal #xFFFFFF (page-pixel browser 200 45))))

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
(deftest video-controls-show-whether-the-data-are-read
  ;; as Chrome: the controls of a video whose data are not read are on
  ;; dark gray, their icons dim; once read, the icons are white and the
  ;; time is the position and the duration, when there is room for it
  (let* ((webm (media-data-url "2x2-green.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<body style='margin:0'><div><video src=nosuch.webm width=320 height=100 controls></video></div>
<div><video src='~A' width=320 height=100 controls></video></div>
<div><video src='~A' width=270 height=100 controls></video></div>" webm webm))))
    (clairn/browser::browser-run-loop browser)
    (flet ((level (x y) (logand (page-pixel browser x y) #xFF)))
      ;; not read: dark gray at the top, a dim play button
      (is (<= 40 (level 160 2) 56))
      (is (< 60 (level 24 51) 130))
      ;; read: a white play button; "0:00 / 0:00" reaches past x 80
      (is (> (level 24 (+ 100 51)) 230))
      (is (loop for x from 82 to 110 thereis
                (loop for y from (+ 100 44) to (+ 100 58) thereis (> (level x y) 200))))
      ;; too narrow for the duration: "0:00" only
      (is (not (loop for x from 82 to 110 thereis
                     (loop for y from (+ 200 44) to (+ 200 58) thereis (> (level x y) 200))))))))

#-(and clysm (not clysm-native))
(deftest video-without-poster-and-audio-controls
  ;; a video whose data are not read (here x.mp4 is not found) and that
  ;; has no controls shows nothing (as Chrome); audio with controls is
  ;; Chrome's gray pill, without them it is not shown
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div><video src=x.mp4 width=200 height=100></video></div>
<div><video width=200 height=100></video></div>
<div><audio id=a controls src=x.mp3></audio></div><div><audio id=b src=x.mp3></audio></div>")))
    (is-equal #xFFFFFF (page-pixel browser 100 50))
    (is-equal #xFFFFFF (page-pixel browser 100 150))
    (is-equal "300x54"
              (browser-js browser "var r = a.getBoundingClientRect(); r.width + 'x' + r.height"))
    (is-equal #xF1F3F4 (page-pixel browser 150 (+ 200 4 10)))
    (is-equal "0" (browser-js browser "String(b.getBoundingClientRect().height)"))))

(defun media-data-url (name type)
  "tests/data/media/NAME as a data: URL."
  (format nil "data:~A;base64,~A" type
          (clairn/canvas:base64-encode
           (clairn/platform:read-file-octets (concatenate 'string "tests/data/media/" name)))))

(deftest video-takes-the-size-of-its-video
  ;; before the metadata: 300x150 without a ratio; then the video's size
  ;; (100x100), and a poster frame that shows keeps its own (as Chrome)
  (let* ((webm (media-data-url "rgb100.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<style>body { margin: 0 } video { display: block }</style>
<video id=a src='~A'></video><video id=b src='~A' style='height: 40px'></video>
<video id=c src='~A' width=50></video><video id=d src='~A' poster='~A'></video>
<video id=e style='height: 40px'></video>"
                           webm webm webm webm +red-poster+))))
    (is-equal "100x100 40x40 50x50 300x40"
              (browser-js browser "[a, b, c, e].map((v) => { const r = v.getBoundingClientRect(); return r.width + 'x' + r.height }).join(' ')"))
    ;; (the SVG poster is decoded on SBCL)
    #-(and clysm (not clysm-native))
    (is-equal "160x90" (browser-js browser "var rd = d.getBoundingClientRect(); rd.width + 'x' + rd.height"))
    ;; load() forgets the video until its metadata come again
    (is-equal "300x150"
              (browser-js browser "a.removeAttribute('src'); a.load(); var ra = a.getBoundingClientRect(); ra.width + 'x' + ra.height"))))

#-clysm
(defun pixel-near-p (pixel r g b)
  (and (<= (abs (- (ldb (byte 8 16) pixel) r)) 8)
       (<= (abs (- (ldb (byte 8 8) pixel) g)) 8)
       (<= (abs (- (ldb (byte 8 0) pixel) b)) 8)))

#-clysm
(deftest video-paints-its-frame
  ;; a video without a poster shows its first frame (red); with a poster,
  ;; the poster until it plays or seeks
  (let* ((webm (media-data-url "rgb100.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<style>body { margin: 0 } video { display: block }</style>
<video id=a src='~A'></video><video id=b src='~A' poster='~A' width=100 height=100></video>"
                           webm webm +blue-poster+))))
    (is (pixel-near-p (page-pixel browser 50 50) 255 0 0))
    (is-equal #x0000FF (page-pixel browser 50 150))
    ;; the codec name of white.webm is padded with a zero octet
    (browser-js browser (format nil "b.insertAdjacentHTML('afterend', \"<video src='~A'></video>\"); 'x'"
                                (media-data-url "white.webm" "video/webm")))
    (clairn/browser::browser-run-loop browser)
    (is (pixel-near-p (page-pixel browser 150 300) 255 255 255))
    (browser-js browser "b.currentTime = 0.1; 'x'")
    (clairn/browser::browser-run-loop browser)
    (is (pixel-near-p (page-pixel browser 50 150) 255 0 0))))

#-clysm
(deftest video-paints-a-vp9-frame
  ;; a VP9 WebM takes its size and paints the pixels its decoder makes
  (let* ((browser (open-test-browser
                   (format nil "<style>body { margin: 0 } video { display: block }</style>
<video id=a src='~A'></video>" (media-data-url "vp9-170x126.webm" "video/webm"))))
         (octets (clairn/platform:read-file-octets "tests/data/media/vp9-170x126.ivf"))
         ;; the first frame: after the header of the file (32 octets) and of
         ;; the frame (12, its size first)
         (size (logior (aref octets 32) (ash (aref octets 33) 8) (ash (aref octets 34) 16)))
         (rgba (clairn/media:vp9-decode-frame (clairn/media:make-vp9-decoder) octets
                                              :start 44 :end (+ 44 size))))
    (is-equal "170x126" (browser-js browser "var r = a.getBoundingClientRect(); r.width + 'x' + r.height"))
    (dolist (p '((20 20) (85 63) (150 100)))
      (let ((o (* 4 (+ (first p) (* 170 (second p))))))
        (is (pixel-near-p (page-pixel browser (first p) (second p))
                          (aref rgba o) (aref rgba (+ o 1)) (aref rgba (+ o 2))))))))

#-clysm
(deftest video-paints-an-h264-frame
  ;; an MP4 of H.264 paints the frames its decoder makes: the first frame of
  ;; 400x300-red-resize-200x150-green.mp4 is red, 2x2-green.mp4 is green
  (let ((browser (open-test-browser
                  (format nil "<style>body { margin: 0 } video { display: block }</style>
<video id=a src='~A'></video><video id=b src='~A' width=100 height=100></video>"
                          (media-data-url "400x300-red-resize-200x150-green.mp4" "video/mp4")
                          (media-data-url "2x2-green.mp4" "video/mp4")))))
    (clairn/browser::browser-run-loop browser)
    (is (pixel-near-p (page-pixel browser 200 150) 255 0 0))
    (is (pixel-near-p (page-pixel browser 50 350) 0 128 0))))

(defun av1-ivf-pixel (index x y)
  "The colour (r g b) of the pixel X, Y of the frame INDEX of
av1-inter-170x126.ivf, which av1-170x126.webm holds, as the decoder makes it."
  (let ((octets (clairn/platform:read-file-octets "tests/data/media/av1-inter-170x126.ivf"))
        (decoder (clairn/media:make-av1-decoder))
        (rgba nil))
    (let ((p 32))
      (dotimes (i (1+ index))
        (let ((size (logior (aref octets p) (ash (aref octets (+ p 1)) 8)
                            (ash (aref octets (+ p 2)) 16) (ash (aref octets (+ p 3)) 24))))
          (setf rgba (clairn/media:av1-decode-frame decoder octets :start (+ p 12)
                                                                   :end (+ p 12 size))
                p (+ p 12 size)))))
    (let ((o (* 4 (+ x (* y 170)))))
      (list (aref rgba o) (aref rgba (+ o 1)) (aref rgba (+ o 2))))))

#-clysm
(deftest video-paints-an-av1-frame
  ;; av1-170x126.webm: the frames of av1-inter-170x126.ivf, a key frame and
  ;; 9 inter frames at 30 fps; the first frame shows, then the one at the
  ;; time it seeks to, decoded on from the key frame
  (let* ((webm (media-data-url "av1-170x126.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<style>body { margin: 0 } video { display: block }</style>
<video id=v src='~A'></video>" webm))))
    (clairn/browser::browser-run-loop browser)
    (is-equal "170x126" (browser-js browser "v.videoWidth + 'x' + v.videoHeight"))
    (dolist (point '((20 20) (85 63) (150 110)))
      (is (apply #'pixel-near-p (page-pixel browser (first point) (second point))
                 (av1-ivf-pixel 0 (first point) (second point)))))
    (browser-js browser "v.currentTime = 0.2; 'x'")
    (clairn/browser::browser-run-loop browser)
    (dolist (point '((20 20) (85 63) (150 110)))
      (is (apply #'pixel-near-p (page-pixel browser (first point) (second point))
                 (av1-ivf-pixel 6 (first point) (second point)))))))

(deftest video-follows-a-change-of-its-size
  ;; a key frame of another size in the stream (400x300, then 200x150 from
  ;; about 1.5 s): videoWidth and videoHeight follow, resize fires, and the
  ;; box takes the new natural size (as Chrome)
  (let* ((webm (media-data-url "400x300-red-resize-200x150-green.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<style>body { margin: 0 } video { display: block }</style>
<video id=v src='~A'></video>
<script>var resizes = 0; v.addEventListener('resize', () => resizes++);</script>" webm))))
    (clairn/browser::browser-run-loop browser)
    (is-equal "400x300 400x300 1"
              (browser-js browser "var r = v.getBoundingClientRect(); [v.videoWidth + 'x' + v.videoHeight, r.width + 'x' + r.height, resizes].join(' ')"))
    (browser-js browser "v.currentTime = 3; 'x'")
    (clairn/browser::browser-run-loop browser)
    (is-equal "200x150 200x150 2"
              (browser-js browser "var r = v.getBoundingClientRect(); [v.videoWidth + 'x' + v.videoHeight, r.width + 'x' + r.height, resizes].join(' ')"))
    ;; and back at the start
    (browser-js browser "v.currentTime = 0; 'x'")
    (clairn/browser::browser-run-loop browser)
    (is-equal "400x300 400x300 3"
              (browser-js browser "var r = v.getBoundingClientRect(); [v.videoWidth + 'x' + v.videoHeight, r.width + 'x' + r.height, resizes].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest video-controls-draw-volume-and-fullscreen
  ;; the buttons right of the time: volume, fullscreen and the menu, 48
  ;; px each from the right; a narrow video puts fullscreen in the menu
  ;; and volume takes its place
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div><video src=x.mp4 width=320 height=240 controls></video></div>
<div><video src=x.mp4 width=180 height=100 controls></video></div>")))
    ;; (dim: the data of x.mp4 are not read)
    (flet ((lit-p (x y) (> (logand (page-pixel browser x y) #xFF) 60)))
      ;; volume: the speaker left of 200, the waves right of it
      (is (lit-p 196 192))
      (is (lit-p 206 192))
      ;; fullscreen: the corners of a square about 248, its middle empty
      (is (lit-p 243 187))
      (is (lit-p 253 197))
      (is (not (lit-p 248 192)))
      ;; the narrow video: volume about 108, no fullscreen
      (is (lit-p 104 (+ 240 52)))
      (is (not (lit-p 60 (+ 240 52)))))))

#-(and clysm (not clysm-native))
(deftest audio-controls-draw-volume-when-wide-enough
  ;; audio's volume button is 58 px from the right; under 144 px it goes
  ;; into the menu
  (let ((browser (open-test-browser
                  "<body style='margin:0'><audio src=x.mp3 controls style='display: block'></audio>
<audio src=x.mp3 controls style='display: block; width: 140px'></audio>")))
    (flet ((inked-p (x y) (< (logand (page-pixel browser x y) #xFF) 200)))
      ;; the speaker left of 242
      (is (inked-p 240 24))
      ;; the narrow one: nothing about 82 (140 less 58) above the timeline
      (is (not (inked-p 78 (+ 54 24)))))))

#-(and clysm (not clysm-native))
(deftest showing-cues-are-painted-over-the-video
  ;; the active cue of a showing subtitles track: white text on dark at the
  ;; bottom of the video; once the track is hidden, the frame only
  (let* ((webm (media-data-url "2x2-green.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<body style='margin:0'><video id=v src='~A' width=400 height=400></video>
<script>var t = v.addTextTrack('subtitles'); t.mode = 'showing';
t.addCue(new VTTCue(0, 100, 'MMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMM'));
v.currentTime = 0.01;</script>" webm))))
    (clairn/browser::browser-run-loop browser)
    (flet ((white-near-p (y0 y1)
             (loop for y from y0 below y1 thereis
                   (loop for x from 150 to 250 thereis (= (page-pixel browser x y) #xFFFFFF))))
           (dark-p (x y) (< (logand (ash (page-pixel browser x y) -8) #xFF) 60)))
      ;; the line wraps: the last rows at the bottom, on black at 80%
      (is (white-near-p 370 400))
      (is (dark-p 2 395))
      (is (not (white-near-p 100 200)))
      (browser-js browser "t.mode = 'hidden'; 'x'")
      (clairn/browser::browser-run-loop browser)
      (is (not (white-near-p 370 400)))
      (is (not (dark-p 2 395))))))

#-(and clysm (not clysm-native))
(deftest vertical-cues-are-painted-in-columns
  ;; vertical:rl with line auto: a column at the left edge (as Chrome), its
  ;; text from the middle of the height; a yellow ::cue rule colors it
  (let* ((webm (media-data-url "2x2-green.webm" "video/webm"))
         (browser (open-test-browser
                   (format nil "<style>::cue { color: rgb(255, 255, 0) }</style><body style='margin:0'><video id=v src='~A' width=400 height=400></video>
<script>var t = v.addTextTrack('subtitles'); t.mode = 'showing';
var c = new VTTCue(0, 100, '縦書きの字幕'); c.vertical = 'rl'; t.addCue(c);
v.currentTime = 0.01;</script>" webm))))
    (clairn/browser::browser-run-loop browser)
    (flet ((yellow-p (x y) (= (page-pixel browser x y) #xFFFF00)))
      (is (loop for y from 140 below 260 thereis (loop for x from 0 below 22 thereis (yellow-p x y))))
      (is (not (loop for y from 140 below 260 thereis (loop for x from 30 below 400 thereis (yellow-p x y)))))
      (is (not (loop for y from 360 below 400 thereis (loop for x from 0 below 400 thereis (yellow-p x y))))))))
