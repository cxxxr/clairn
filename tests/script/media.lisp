;;;; HTMLMediaElement: its state, the playing and the order of its events
;;;; (as Chrome).

(defpackage :clairn-tests/script/media
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:make-test-window))

(in-package :clairn-tests/script/media)

(defparameter *rgb100-webm*
  ;; tests/data/media/rgb100.webm: VP8, 100x100, three frames, 0.6 s
  (concatenate 'string "data:video/webm;base64,"
               "GkXfo59ChoEBQveBAULygQRC84EIQoKEd2VibUKHgQJChYECGFOAZ0IcEU2bdMRNu45Tq4QVSalmU6yEAAAASU27jlOrhBZUrmtTrIQAAACtTbuOU6uEHFO7a1OshAAAAOJNu45Tq4QfQ7Z1U6yEAAAA9hVJqWbfRImIQILAAAAAAAAq17GDD0JAe6mGcmdiMTAwTYCfaHR0cHM6Ly9zdG9wLWFjdGlvbi5hcHBzcG90LmNvbVdBn2h0dHBzOi8vc3RvcC1hY3Rpb24uYXBwc3BvdC5jb20WVK5rsK6u14EBc8WBAYOBAVWqgQG5gQGIgQGcgCWGiINWUDiGhVZfVlA44IiagLqBZLCBZBxTu2uPu42zgLeJ94EB8YQAAAD2H0O2dUEg54CnhAAAAPaj3oEAAIAQBgCdASpkAGQAPm02mUmkIyKhIKgAgA2JaW7hc+lwH4AAAY2upvcReWAa6m9xF5YBrqb3EXlgGngA/v5Rff//kFywuuRr//8gP+QH/ID/+PimRpUqdCAAAACj3IEAyIAQBgCdASpkAGQAPm02mUmkIyKhIKgAgA2JaW7hc+lwH4AAAY2upvcReWAa6m9xF5YBrqb3EXlgGngA/v4fx///NgQM0Ppg//+jD+NI8aR8RwdIcSEAAAAAo9iBAZCA0AUAnQEqZABkAD5tNplJpCMioSCoAIANiWlu4XPpcAABPe4i8sA11N7iLywDXU3uIvLANdTeiAD+/z4H///ID//ID//ID/+QH//ELvZAYAAAAAAA"))

(defun media-test-window ()
  (let ((w (make-test-window
            "<!doctype html><body><script>
var log = [];
var types = ['loadstart','durationchange','resize','loadedmetadata','progress','suspend','loadeddata','canplay',
  'canplaythrough','play','playing','pause','seeking','seeked','ended','error','emptied','abort','ratechange',
  'volumechange','waiting','timeupdate'];
var watch = (v) => { for (const t of types) v.addEventListener(t, () => log.push(t)); return v; };
</script></body>")))
    (js w (format nil "var W = '~A'; 'x'" *rgb100-webm*))
    w))

(deftest media-element-loads-and-plays
  (let ((w (media-test-window)))
    (js w "var v = watch(document.createElement('video')); v.muted = true; v.src = W; 'x'")
    (is-equal "loadstart,durationchange,resize,loadedmetadata,progress,suspend,loadeddata,canplay,canplaythrough"
              (js w "log.join()"))
    (is-equal "0.6 100 100 4 1 1 0.6 true"
              (js w "[v.duration, v.videoWidth, v.videoHeight, v.readyState, v.networkState, v.buffered.length, v.seekable.end(0), v.paused].join(' ')"))
    ;; seeking near the end and playing: the seek ends after play's events,
    ;; and playing to the end pauses and ends
    (js w "log = []; v.currentTime = 0.5; v.play().then(() => log.push('resolved')); 'x'")
    (is-equal "seeking,play,waiting,timeupdate,seeked,canplay,playing,resolved,canplaythrough,timeupdate,pause,ended"
              (js w "log.join()"))
    (is-equal "0.6 true true 1"
              (js w "[v.currentTime, v.paused, v.ended, v.played.length].join(' ')"))
    ;; load() again starts over (the position goes back to 0: timeupdate)
    (is-equal "3 0 NaN true"
              (js w "log = []; v.load(); [v.networkState, v.readyState, v.duration, v.paused].join(' ')"))
    (is-equal "abort,emptied,timeupdate,loadstart,durationchange,resize,loadedmetadata,progress,suspend,loadeddata,canplay,canplaythrough"
              (js w "log.join()"))))

(deftest media-element-errors-and-sources
  (let ((w (media-test-window)))
    ;; a resource that is not media
    (js w "var r = ''; var v = watch(document.createElement('video')); v.src = 'data:text/plain,x'; v.play().catch((x) => r = x.name); 'x'")
    (is-equal "play,waiting,loadstart,error 4 3 0 NotSupportedError"
              (js w "[log.join(), v.error.code, v.networkState, v.readyState, r].join(' ')"))
    (js w "log = []; v = watch(document.createElement('video')); v.setAttribute('src', ''); 'x'")
    (is-equal "loadstart,error 4 3"
              (js w "[log.join(), v.error.code, v.networkState].join(' ')"))
    ;; <source> children: an unknown type and a failing resource fire error
    ;; at the source, and the next one is tried
    (js w "log = []; v = watch(document.createElement('video'));
var s1 = document.createElement('source'); s1.type = 'video/x-new'; s1.src = W; s1.onerror = () => log.push('s1error');
var s2 = document.createElement('source'); s2.src = 'data:text/plain,x'; s2.onerror = () => log.push('s2error');
var s3 = document.createElement('source'); s3.src = W; s3.type = 'video/webm';
v.append(s1, s2, s3); document.body.append(v); 'x'")
    (is-equal "loadstart,s1error,s2error,durationchange,resize,loadedmetadata,progress,suspend,loadeddata,canplay,canplaythrough 1 4 true null"
              (js w "[log.join(), v.networkState, v.readyState, v.currentSrc === s3.src, String(v.error)].join(' ')"))))

(deftest media-element-properties
  (let ((w (media-test-window)))
    (js w "var v = watch(document.createElement('video')); v.muted = true; v.src = W; 'x'")
    ;; pause() right after play(): play's promise was already settled by the
    ;; task that fires playing (as Chrome)
    (js w "log = []; var r = ''; v.play().then(() => r = 'resolved', (x) => r = x.name); v.pause(); 'x'")
    (is-equal "play,playing,timeupdate,pause resolved"
              (js w "log.join() + ' ' + r"))
    (is-equal "IndexSizeError,NotSupportedError,TypeError,TypeError,IndexSizeError"
              (js w "var tries = [];
for (const f of [() => v.volume = 2, () => v.playbackRate = 100, () => v.playbackRate = NaN, () => v.currentTime = Infinity, () => v.buffered.start(1)])
  try { f(); tries.push('ok'); } catch (x) { tries.push(x.name); }
tries.join()"))
    (js w "log = []; v.volume = 0.5; v.playbackRate = 2; v.defaultPlaybackRate = 0.5; 'x'")
    (is-equal "volumechange,ratechange,ratechange 0.5 2 0.5"
              (js w "[log.join(), v.volume, v.playbackRate, v.defaultPlaybackRate].join(' ')"))
    (is-equal "maybe,probably,probably,probably,-,probably,maybe,probably,maybe,-,maybe,probably,probably,maybe"
              (js w "['video/webm', 'video/webm; codecs=\"vp8, vorbis\"', 'video/webm; codecs=\"vp9\"', 'video/mp4; codecs=\"avc1.42E01E\"', 'video/mp4; codecs=\"hvc1\"',
'audio/mpeg', 'audio/ogg', 'audio/ogg; codecs=\"opus\"', 'audio/wav', 'audio/x-new', 'video/ogg', 'audio/mp4; codecs=\"mp4a.40.2\"', 'audio/flac', 'application/ogg'].map((t) => v.canPlayType(t) || '-').join()"))
    (is-equal "function 4 constructor,end,length,start auto none x NaN"
              (js w "[typeof MediaError, MediaError.MEDIA_ERR_SRC_NOT_SUPPORTED, String(Object.getOwnPropertyNames(TimeRanges.prototype).sort()), new Audio().preload, (() => { const a = new Audio(); a.preload = 'NONE'; return a.preload })(), new Audio('x').getAttribute('src'), document.createElement('video').duration].join(' ')"))))

;;; ---- the sound

(defun data-url (type file)
  "FILE of tests/data/media/ as a data URL of TYPE."
  (let ((octets (clairn/platform:read-file-octets
                 (concatenate 'string "tests/data/media/" file)))
        (chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (format out "data:~A;base64," type)
      (loop for i from 0 below (length octets) by 3
            do (let* ((n (min 3 (- (length octets) i)))
                      (bits (loop for k below 3
                                  sum (ash (if (< k n) (aref octets (+ i k)) 0) (* 8 (- 2 k))))))
                 (dotimes (k 4)
                   (write-char (if (<= k n) (char chars (ldb (byte 6 (* 6 (- 3 k))) bits)) #\=)
                               out)))))))

(defun play-end-of-sound-5 ()
  "Play the end of sound_5.oga (5.0 s of Vorbis); its events and state."
  (let ((w (media-test-window)))
    (js w (format nil "var v = watch(document.createElement('audio')); v.src = '~A'; 'x'"
                  (data-url "audio/ogg" "sound_5.oga")))
    (js w "log = []; v.volume = 0.5; v.currentTime = 4.8; v.play(); 'x'")
    ;; (the clock waits for the output to start playing: the timeupdate
    ;; events of the wait count as one)
    (list (js w "log.filter((t, i) => t !== 'timeupdate' || log[i - 1] !== t).join()")
          (js w "[v.currentTime === v.duration, v.paused, v.ended].join(' ')"))))

(deftest media-element-plays-its-sound
  ;; with sound (when there is an audio device) or without, the end comes
  ;; at the end, with the same events
  (dolist (sound '(nil t))
    (let ((clairn/script/media:*play-sound* sound))
      (is-equal '("volumechange,seeking,play,waiting,timeupdate,seeked,canplay,playing,canplaythrough,timeupdate,pause,ended"
                  "true true true")
                (play-end-of-sound-5)))))

(deftest media-element-plays-opus
  ;; an Ogg Opus file (0.2135 s: 11 packets of 20 ms less the pre-skip)
  ;; plays to its end; without sound, so that the tests do not sound
  (let ((clairn/script/media:*play-sound* nil)
        (w (media-test-window)))
    (js w (format nil "var v = watch(document.createElement('audio')); v.src = '~A'; 'x'"
                  (data-url "audio/ogg" "opus-hybrid-stereo.opus")))
    (js w "log = []; v.play(); 'x'")
    (is-equal "0.2135 true true"
              (js w "[v.duration.toFixed(4), v.currentTime === v.duration, v.ended].join(' ')"))
    (is (search "playing" (js w "log.join()")))))

#-(and clysm (not clysm-native))
(deftest video-drawn-on-a-canvas
  ;; drawImage of a <video> draws the frame of its current position; one
  ;; whose data came opaque (another origin without CORS) taints the canvas.
  ;; (Not on clysm without the Electron shell: it has no images.)
  (let ((w (media-test-window)))
    (js w "var v = document.createElement('video'); v.muted = true; v.src = W;
var c = document.createElement('canvas'); c.width = 100; c.height = 100; var x = c.getContext('2d');
var px = () => Array.from(x.getImageData(50, 50, 1, 1).data).join(':'); 'x'")
    (let ((first (js w "x.drawImage(v, 0, 0); px()")))
      (is (string/= "0:0:0:0" first))
      (is-equal "255" (js w "x.getImageData(50, 50, 1, 1).data[3]"))
      (is (string/= first (js w "v.currentTime = 0.5; x.clearRect(0, 0, 100, 100); x.drawImage(v, 0, 0); px()"))))
    (js w "v.id = 'v'; document.body.append(v); 'x'")
    (setf (getf (clairn/dom:node-plist
                 (clairn/dom:get-element-by-id (clairn/script:window-document w) "v"))
                :image-tainted)
          t)
    (is-equal "SecurityError" (js w "x.drawImage(v, 0, 0); try { px(); 'no' } catch (e) { e.name }"))))

;;; ---- text tracks and the ranges of a resource

(defun served-window (html serve)
  "A window at https://example.com/ for HTML whose requests SERVE answers:
it gets the URL, the Range header and the mode, and returns status,
headers and a string or octets.  -> the window and a function that gives
the requests, (url range mode) each."
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/")))
         (requests '())
         (host (clairn/script:make-host
                :fetch (lambda (url &key headers mode &allow-other-keys)
                         (let ((range (cdr (assoc "Range" headers :test #'string-equal))))
                           (push (list url range mode) requests)
                           (multiple-value-bind (status response-headers body)
                               (funcall serve url range)
                             (values status "" response-headers
                                     (if (stringp body) (clairn/util:string-to-utf8 body) body)
                                     url))))))
         (window (clairn/script:make-window document :host host))
         (clairn/script:*console-to-stderr* nil))
    (clairn/script:load-document-with-scripts window html)
    (clairn/loop:run-until-idle (clairn/script:window-loop window) :max-ms 2000)
    (values window (lambda () (reverse requests)))))

(deftest track-loads-its-webvtt-file
  ;; the file is fetched (same-origin, the media element has no
  ;; crossorigin) once the mode is not disabled, and again when src changes
  (multiple-value-bind (w requests)
      (served-window
       "<!doctype html><body><video><track id=t kind=captions srclang=ja label=L></video></body>"
       (lambda (url range)
         (declare (ignore range))
         (if (search "good" url)
             (values 200 '(("content-type" . "text/vtt"))
                     (format nil "WEBVTT~%~%1~%00:00:01.000 --> 00:00:02.500 align:start size:50%~%One~%~%00:00.000 --> 00:01.000~%Zero~%"))
             (values 200 '(("content-type" . "text/vtt")) "not WebVTT"))))
    (is-equal "0 captions ja L 1 true disabled null"
              (js w "var log = []; var t = document.getElementById('t'), tt = t.track, v = t.parentNode;
t.onload = () => log.push('load'); t.onerror = () => log.push('error');
[t.readyState, tt.kind, tt.language, tt.label, v.textTracks.length, v.textTracks[0] === tt, tt.mode, String(tt.cues)].join(' ')"))
    (js w "t.src = 'good.vtt'; tt.mode = 'hidden'; 'x'")
    (is-equal "load 2 2 Zero,One 0,1 2.5 start 50 1"
              (js w "var c = tt.cues; [log.join(), t.readyState, c.length, [c[0].text, c[1].text].join(), [c[0].startTime, c[1].startTime].join(), c[1].endTime, c[1].align, c[1].size, c.getCueById('1') === c[1] ? 1 : 0].join(' ')"))
    (js w "t.src = 'bad.vtt'; 'x'")
    (is-equal "load,error 3 0" (js w "[log.join(), t.readyState, tt.cues.length].join(' ')"))
    (is-equal '(("https://example.com/good.vtt" nil :same-origin)
                ("https://example.com/bad.vtt" nil :same-origin))
              (funcall requests))
    ;; src changes while the file loads: that load ends in an error (as
    ;; Chrome and Firefox), the new one loads
    (js w "log = []; t.src = 'other.vtt'; Promise.resolve().then(() => { t.src = 'good.vtt'; }); 'x'")
    (is-equal "error,load 2 2" (js w "[log.join(), t.readyState, tt.cues.length].join(' ')"))
    ;; src removed while it loads: one error, the empty URL's
    (js w "log = []; t.src = 'other.vtt'; Promise.resolve().then(() => { t.removeAttribute('src'); }); 'x'")
    (is-equal "error 3 0" (js w "[log.join(), t.readyState, tt.cues.length].join(' ')"))
    ;; addTextTrack (an addtrack event follows) and VTTCue
    (is-equal "2 hidden 1 x TypeError TypeError"
              (js w "var added = []; v.textTracks.onaddtrack = (ev) => added.push(ev instanceof TrackEvent && ev.track === v.textTracks[1]);
var a = v.addTextTrack('metadata'); a.addCue(new VTTCue(0, 1, 'x'));
var e1, e2; try { v.addTextTrack('bogus'); } catch (x) { e1 = x.name; } try { new TextTrack(); } catch (x) { e2 = x.name; }
[v.textTracks.length, a.mode, a.cues.length, a.cues[0].text, e1, e2].join(' ')"))
    (is-equal "true" (js w "added.join()"))))

(deftest text-track-cues-follow-the-clock
  ;; time marches on: enter and exit as the position moves (a cue that
  ;; playing went past too), then cuechange; activeCues as it last ran
  (let ((w (media-test-window)))
    (js w "var v = document.createElement('video'); v.muted = true; v.src = W;
var t = v.addTextTrack('captions'), cl = [];
var a = new VTTCue(0, 0.2, 'a'), b = new VTTCue(0.3, 0.4, 'b'), c = new VTTCue(0.45, 0.45, 'c');
for (const q of [a, b, c]) { q.onenter = () => cl.push('enter ' + q.text); q.onexit = () => cl.push('exit ' + q.text); t.addCue(q); }
t.oncuechange = () => cl.push('change ' + t.activeCues.length); 'x'")
    ;; (the poster is shown: nothing is active before playing)
    (is-equal "/0" (js w "cl.join() + '/' + t.activeCues.length"))
    (js w "v.play(); 'x'")
    (is-equal "enter a,change 1,exit a,change 0,enter b,change 1,exit b,change 0,enter c,exit c,change 0"
              (js w "cl.join()"))
    ;; seeking into a cue; a cue whose track is disabled is not active
    (js w "cl = []; v.currentTime = 0.1; 'x'")
    (is-equal "enter a,change 1/1 a"
              (js w "cl.join() + '/' + t.activeCues.length + ' ' + t.activeCues[0].text"))
    ;; pauseOnExit pauses where the cue ends
    (js w "cl = []; b.pauseOnExit = true; v.currentTime = 0.35; v.play(); 'x'")
    (is-equal "exit a,enter b,change 1,exit b,change 0 true true"
              (js w "[cl.join(), v.paused, v.currentTime < 0.5].join(' ')"))
    ;; the load algorithm: no cue is active
    (js w "v.currentTime = 0.1; 'x'")
    (is-equal "1 0" (js w "var n = t.activeCues.length; v.src = ''; n + ' ' + t.activeCues.length"))))

(deftest showing-cues-go-to-paint
  ;; the active cues of a video's showing subtitles, as paint draws them:
  ;; the text without its tags, the box, the alignment and the line
  (let ((w (media-test-window)))
    (js w "var v = document.createElement('video'); v.id = 'v'; v.muted = true; v.src = W;
document.body.appendChild(v);
var t = v.addTextTrack('subtitles'), m = v.addTextTrack('metadata');
t.mode = 'showing'; m.mode = 'showing';
var a = new VTTCue(0, 0.2, '<b>one</b> &amp; two'), b = new VTTCue(0, 0.2, 'b');
b.line = -2; b.position = 30; b.size = 40; b.align = 'start';
t.addCue(a); t.addCue(b); m.addCue(new VTTCue(0, 0.2, 'not shown'));
v.currentTime = 0.1; 'x'")
    (flet ((cues ()
             (getf (clairn/dom:node-plist
                    (clairn/dom:get-element-by-id (clairn/script:window-document w) "v"))
                   :cues)))
      (is-equal '(((("one" (255 255 255 1d0) (0 0 0 0.8d0) t nil nil "")
                    (" & two" (255 255 255 1d0) (0 0 0 0.8d0) nil nil nil ""))
                   0d0 100d0 1d0 0d0 100d0 0d0 0d0 0d0 100d0 3d0 0d0 100d0 0d0 100d0 0d0)
                  ((("b" (255 255 255 1d0) (0 0 0 0.8d0) nil nil nil ""))
                   30d0 40d0 0d0 1d0 -2d0 0d0 0d0 0d0 100d0 3d0 0d0 100d0 0d0 100d0 0d0))
                (cues))
      ;; hidden: nothing to show
      (js w "t.mode = 'hidden'; 'x'")
      (is-equal nil (cues)))))

(deftest webvtt-regions-and-cue-markup
  ;; the REGION blocks of the header, a cue's region:, the cue text's DOM
  ;; (tags, classes, voices, entities, timestamps) and the cues of a <track>
  ;; in a video out of the document
  (let ((w (served-window
            "<!doctype html><body></body>"
            (lambda (url range)
              (declare (ignore url range))
              (values 200 '(("content-type" . "text/vtt"))
                      (format nil "WEBVTT~%~%REGION~%id:r1 width:40% lines:2 regionanchor:10%,90% scroll:up~%~%STYLE~%::cue { color: red }~%~%NOTE a note~%NOTE~%00:00.000-->00:01.000 region:r1~%<v.loud Ann>Hi</v> <c.a.b>x</c> &amp; <b>y<00:00.500>z</b>~%~%00:02.000 --> 00:03.000 region:r1 line:0~%Two~%~%REGION~%id:late~%"))))))
    (js w "var v = document.createElement('video'), t = document.createElement('track'), log = [];
t.src = 'x.vtt'; t.default = true; v.appendChild(t); t.onload = () => log.push('load');
v.textTracks.onremovetrack = (e) => log.push('removetrack ' + (e.track === t.track)); 'x'")
    (is-equal "2 r1 40 2 10 90 up true null"
              (js w "var c = t.track.cues, r = c[0].region;
[c.length, r.id, r.width, r.lines, r.regionAnchorX, r.regionAnchorY, r.scroll, r instanceof VTTRegion, String(c[1].region)].join(' ')"))
    (is-equal "<span class=\"loud\" title=\"Ann\">Hi</span> <span class=\"a b\">x</span> &amp; <b>y<?timestamp 00:00.500>z</b>"
              (js w "var d = document.createElement('div'); d.appendChild(c[0].getCueAsHTML()); d.innerHTML"))
    (js w "v.removeChild(t); 'x'")
    (is-equal "load,removetrack true" (js w "log.join()"))
    ;; VTTRegion checks its values
    (is-equal "IndexSizeError TypeError 3"
              (js w "var e1, e2, q = new VTTRegion(); try { q.width = 101; } catch (x) { e1 = x.name; }
try { c[0].region = {}; } catch (x) { e2 = x.name; } [e1, e2, q.lines].join(' ')"))
    ;; an empty cue: one empty Text (as Chrome)
    (is-equal "1 #text" (js w "var f = new VTTCue(0, 0, '').getCueAsHTML(); f.childNodes.length + ' ' + f.firstChild.nodeName"))))

;; the white and the 80% black of a cue
(defparameter +cue-white+ '(255 255 255 1d0))
(defparameter +cue-black+ '(0 0 0 0.8d0))

(deftest cue-markup-and-styles-go-to-paint
  ;; b, i, u, a ruby and the ::cue rules of the STYLE blocks and of the
  ;; document (by class, voice, element and the cue's id); a cue in a
  ;; region with the region's box
  (let ((w (served-window
            "<!doctype html><style>video::cue(i) { font-weight: bold } audio::cue { color: red }
::cue(#c1) { background-color: rgb(0, 0, 255) }</style><body></body>"
            (lambda (url range)
              (declare (ignore range))
              (if (search ".webm" url)
                  (values 200 '(("content-type" . "video/webm"))
                          (clairn/platform:read-file-octets "tests/data/media/rgb100.webm"))
                  (values 200 '(("content-type" . "text/vtt"))
                          (format nil "WEBVTT~%~%REGION~%id:r width:40% lines:2 regionanchor:10%,90% viewportanchor:20%,80%~%~%STYLE~%::cue(.y) { color: rgb(255, 255, 0) }~%::cue(v[voice=\"Bob\"]) { text-decoration: underline }~%~%c1~%00:00.000 --> 00:01.000 region:r~%<i>a</i><u>b</u><c.y>c</c><v Bob>d</v><ruby>e<rt>f</rt></ruby>~%")))))))
    (js w "var v = document.createElement('video'), t = document.createElement('track');
v.id = 'v'; v.muted = true; v.src = 'v.webm'; t.src = 'x.vtt'; t.kind = 'captions'; v.appendChild(t); document.body.appendChild(v);
t.track.mode = 'showing'; 'x'")
    (js w "v.currentTime = 0.5; 'x'")
    (is-equal `(((("a" ,+cue-white+ (0 0 255 1d0) t t nil "")
                  ("b" ,+cue-white+ (0 0 255 1d0) nil nil t "")
                  ("c" (255 255 0 1d0) (0 0 255 1d0) nil nil nil "")
                  ("d" ,+cue-white+ (0 0 255 1d0) nil nil t "")
                  ("e" ,+cue-white+ (0 0 255 1d0) nil nil nil "f"))
                 0d0 100d0 1d0 0d0 100d0 0d0 0d0 1d0 40d0 2d0 10d0 90d0 20d0 80d0 0d0))
              (getf (clairn/dom:node-plist
                     (clairn/dom:get-element-by-id (clairn/script:window-document w) "v"))
                    :cues))))

(deftest media-data-come-in-ranges
  ;; a server that answers 206 with a part is asked for the rest
  (let ((data (clairn/platform:read-file-octets "tests/data/media/rgb100.webm")))
    (multiple-value-bind (w requests)
        (served-window
         "<!doctype html><body></body>"
         (lambda (url range)
           (declare (ignore url))
           (let ((start (if range (parse-integer range :start 6 :junk-allowed t) 0))
                 (end (if range (1- (length data)) 9)))
             (values 206 (list (cons "content-type" "video/webm")
                               (cons "content-range" (format nil "bytes ~D-~D/~D" start end (length data))))
                     (subseq data start (1+ end))))))
      (js w "var v = document.createElement('video'); v.src = 'v.webm'; 'x'")
      (is-equal "4 0.6 100" (js w "[v.readyState, v.duration, v.videoWidth].join(' ')"))
      (is-equal '(nil "bytes=10-") (mapcar #'second (funcall requests))))))
