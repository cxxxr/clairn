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
