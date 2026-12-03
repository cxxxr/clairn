;;;; Loaded into the image of `clysm build` (its --load) by scripts/ui-build,
;;;; scripts/test-native and bin/clairn-ui build: CLYSM_UI, another directory
;;;; of clysm's ui (a branch's), is found before clysm's own ui/.

(let ((dir (uiop:getenv "CLYSM_UI")))
  (when (and dir (plusp (length dir)))
    (push (uiop:ensure-directory-pathname dir) asdf:*central-registry*)))
