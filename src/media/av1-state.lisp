;;;; The variables of the AV1 decoding process, named after the variables
;;;; and the syntax elements of the AV1 specification (MiRow is *mi-row*,
;;;; use_intrabc is *use-intrabc*).  The list was taken from the text of
;;;; the specification once; this file is the source now and is edited by
;;;; hand (there is no generator).  The decoder binds them all while it
;;;; decodes a frame and keeps their values between frames in the decoder
;;;; object.

(defpackage :clairn/media/av1-state
  (:use :cl)
  (:export #:+av1-state-variables+
           #:*above-dc-context*
           #:*above-intra*
           #:*above-level-context*
           #:*above-ref-frame*
           #:*above-row*
           #:*above-seg-pred-context*
           #:*above-single*
           #:*additional-frame-id-length-minus-1*
           #:*all-lossless*
           #:*all-zero*
           #:*allow-high-precision-mv*
           #:*allow-intrabc*
           #:*allow-screen-content-tools*
           #:*allow-warped-motion*
           #:*anchor-frame-idx*
           #:*anchor-frames*
           #:*anchor-tile-col*
           #:*anchor-tile-row*
           #:*angle-delta-uv*
           #:*angle-delta-y*
           #:*apply-grain*
           #:*ar-coeff-lag*
           #:*ar-coeff-shift-minus-6*
           #:*ar-coeffs-cb-plus-128*
           #:*ar-coeffs-cr-plus-128*
           #:*ar-coeffs-y-plus-128*
           #:*avail-l*
           #:*avail-l-chroma*
           #:*avail-u*
           #:*avail-u-chroma*
           #:*base-q-idx*
           #:*bck-weight*
           #:*bit-depth*
           #:*block-decoded*
           #:*buffer-delay-length-minus-1*
           #:*buffer-removal-time*
           #:*buffer-removal-time-length-minus-1*
           #:*buffer-removal-time-present-flag*
           #:*bx*
           #:*by*
           #:*cand-list*
           #:*cb-grain*
           #:*cb-luma-mult*
           #:*cb-mult*
           #:*cb-offset*
           #:*cdef-available*
           #:*cdef-bits*
           #:*cdef-damping*
           #:*cdef-damping-minus-3*
           #:*cdef-frame*
           #:*cdef-idx*
           #:*cdef-uv-pri-strength*
           #:*cdef-uv-sec-strength*
           #:*cdef-y-pri-strength*
           #:*cdef-y-sec-strength*
           #:*cfl-alpha-signs*
           #:*cfl-alpha-u*
           #:*cfl-alpha-v*
           #:*chroma-sample-position*
           #:*chroma-scaling-from-luma*
           #:*clip-to-restricted-range*
           #:*close-matches*
           #:*cnt-dropped-flag*
           #:*coded-denom*
           #:*coded-lossless*
           #:*coded-tile-data*
           #:*coeff-base*
           #:*coeff-base-eob*
           #:*coeff-br*
           #:*color-context-hash*
           #:*color-description-present-flag*
           #:*color-index-map-uv*
           #:*color-index-map-y*
           #:*color-map-uv*
           #:*color-map-y*
           #:*color-order*
           #:*color-primaries*
           #:*color-range*
           #:*comp-bwdref*
           #:*comp-bwdref-p1*
           #:*comp-group-idx*
           #:*comp-group-idxs*
           #:*comp-mode*
           #:*comp-ref*
           #:*comp-ref-p1*
           #:*comp-ref-p2*
           #:*comp-ref-type*
           #:*compound-idx*
           #:*compound-idxs*
           #:*compound-mode*
           #:*compound-type*
           #:*context-update-tile-id*
           #:*counting-type*
           #:*cr-grain*
           #:*cr-luma-mult*
           #:*cr-mult*
           #:*cr-offset*
           #:*curr-frame*
           #:*current-frame-id*
           #:*current-q-index*
           #:*dc-sign*
           #:*dec-ct*
           #:*decoder-buffer-delay*
           #:*decoder-model-info-present-flag*
           #:*decoder-model-present-for-this-op*
           #:*delta-coded*
           #:*delta-encode-palette-colors-v*
           #:*delta-frame-id*
           #:*delta-frame-id-length-minus-2*
           #:*delta-frame-id-minus-1*
           #:*delta-l-fs*
           #:*delta-lf*
           #:*delta-lf-abs*
           #:*delta-lf-abs-bits*
           #:*delta-lf-multi*
           #:*delta-lf-present*
           #:*delta-lf-rem-bits*
           #:*delta-lf-res*
           #:*delta-lf-sign-bit*
           #:*delta-q*
           #:*delta-q-abs*
           #:*delta-q-abs-bits*
           #:*delta-q-present*
           #:*delta-q-rem-bits*
           #:*delta-q-res*
           #:*delta-q-sign-bit*
           #:*delta-qu-ac*
           #:*delta-qu-dc*
           #:*delta-qv-ac*
           #:*delta-qv-dc*
           #:*delta-qy-dc*
           #:*dequant*
           #:*diff-uv-delta*
           #:*disable-cdf-update*
           #:*disable-frame-end-update-cdf*
           #:*discontinuity-flag*
           #:*disp-ct*
           #:*display-frame-id*
           #:*drl-ctx-stack*
           #:*drl-mode*
           #:*enable-cdef*
           #:*enable-dual-filter*
           #:*enable-filter-intra*
           #:*enable-interintra-compound*
           #:*enable-intra-edge-filter*
           #:*enable-jnt-comp*
           #:*enable-masked-compound*
           #:*enable-order-hint*
           #:*enable-ref-frame-mvs*
           #:*enable-restoration*
           #:*enable-superres*
           #:*enable-warped-motion*
           #:*encoder-buffer-delay*
           #:*eob-extra*
           #:*eob-extra-bit*
           #:*eob-pt-1024*
           #:*eob-pt-128*
           #:*eob-pt-16*
           #:*eob-pt-256*
           #:*eob-pt-32*
           #:*eob-pt-512*
           #:*eob-pt-64*
           #:*equal-picture-interval*
           #:*error-resilient-mode*
           #:*extension-header-reserved-3bits*
           #:*feature-data*
           #:*feature-enabled*
           #:*feature-value*
           #:*film-grain-params-present*
           #:*film-grain-params-ref-idx*
           #:*filter-intra-mode*
           #:*force-integer-mv*
           #:*found-match*
           #:*found-ref*
           #:*frame-height*
           #:*frame-height-bits-minus-1*
           #:*frame-height-minus-1*
           #:*frame-id-numbers-present-flag*
           #:*frame-is-intra*
           #:*frame-presentation-time*
           #:*frame-presentation-time-length-minus-1*
           #:*frame-refs-short-signaling*
           #:*frame-restoration-type*
           #:*frame-size-override-flag*
           #:*frame-store*
           #:*frame-to-show-map-idx*
           #:*frame-type*
           #:*frame-width*
           #:*frame-width-bits-minus-1*
           #:*frame-width-minus-1*
           #:*full-timestamp-flag*
           #:*fwd-weight*
           #:*global-mvs*
           #:*gm-params*
           #:*gm-type*
           #:*gold-frame-idx*
           #:*golomb-data-bit*
           #:*golomb-length-bit*
           #:*grain-center*
           #:*grain-max*
           #:*grain-min*
           #:*grain-scale-shift*
           #:*grain-scaling-minus-8*
           #:*grain-seed*
           #:*has-chroma*
           #:*has-palette-uv*
           #:*has-palette-y*
           #:*height-in-sbs-minus-1*
           #:*high-bitdepth*
           #:*hours-flag*
           #:*hours-value*
           #:*increment-tile-cols-log2*
           #:*increment-tile-rows-log2*
           #:*initial-display-delay-minus-1*
           #:*initial-display-delay-present-flag*
           #:*initial-display-delay-present-for-this-op*
           #:*inter-post-round*
           #:*inter-round0*
           #:*inter-round1*
           #:*inter-tx-sizes*
           #:*inter-tx-type*
           #:*interintra*
           #:*interintra-mode*
           #:*interp-filter*
           #:*interp-filters*
           #:*interpolation-filter*
           #:*intra-frame-y-mode*
           #:*intra-tx-type*
           #:*is-filter-switchable*
           #:*is-global*
           #:*is-inter*
           #:*is-inter-intra*
           #:*is-inters*
           #:*is-motion-mode-switchable*
           #:*is-rot-zoom*
           #:*is-translation*
           #:*itu-t-t35-country-code*
           #:*itu-t-t35-country-code-extension-byte*
           #:*itu-t-t35-payload-bytes*
           #:*last-active-seg-id*
           #:*last-frame-idx*
           #:*left-col*
           #:*left-dc-context*
           #:*left-intra*
           #:*left-level-context*
           #:*left-ref-frame*
           #:*left-seg-pred-context*
           #:*left-single*
           #:*local-valid*
           #:*local-warp-params*
           #:*loop-filter-delta-enabled*
           #:*loop-filter-delta-update*
           #:*loop-filter-level*
           #:*loop-filter-mode-deltas*
           #:*loop-filter-ref-deltas*
           #:*loop-filter-sharpness*
           #:*loop-restoration-size*
           #:*loopfilter-tx-sizes*
           #:*lossless*
           #:*lossless-array*
           #:*low-delay-mode-flag*
           #:*lr-frame*
           #:*lr-sgr-set*
           #:*lr-sgr-xqd*
           #:*lr-type*
           #:*lr-unit-extra-shift*
           #:*lr-unit-shift*
           #:*lr-uv-shift*
           #:*lr-wiener*
           #:*luma-grain*
           #:*luminance-max*
           #:*luminance-min*
           #:*mask*
           #:*mask-type*
           #:*master-mask*
           #:*matrix-coefficients*
           #:*max-cll*
           #:*max-fall*
           #:*max-frame-height-minus-1*
           #:*max-frame-width-minus-1*
           #:*max-luma-h*
           #:*max-luma-w*
           #:*metadata-type*
           #:*mf-mvs*
           #:*mf-ref-frames*
           #:*mi-col*
           #:*mi-col-end*
           #:*mi-col-start*
           #:*mi-col-starts*
           #:*mi-cols*
           #:*mi-row*
           #:*mi-row-end*
           #:*mi-row-start*
           #:*mi-row-starts*
           #:*mi-rows*
           #:*mi-size*
           #:*mi-sizes*
           #:*minutes-flag*
           #:*minutes-value*
           #:*mono-chrome*
           #:*motion-field-mvs*
           #:*motion-mode*
           #:*mv*
           #:*mv-bit*
           #:*mv-class*
           #:*mv-class0-bit*
           #:*mv-class0-fr*
           #:*mv-class0-hp*
           #:*mv-ctx*
           #:*mv-fr*
           #:*mv-hp*
           #:*mv-joint*
           #:*mv-sign*
           #:*mvs*
           #:*n-frames*
           #:*new-mv*
           #:*new-mv-context*
           #:*new-mv-count*
           #:*num-cb-points*
           #:*num-cr-points*
           #:*num-mv-found*
           #:*num-planes*
           #:*num-samples*
           #:*num-samples-scanned*
           #:*num-ticks-per-picture-minus-1*
           #:*num-tiles*
           #:*num-units-in-decoding-tick*
           #:*num-units-in-display-tick*
           #:*num-y-points*
           #:*obu-extension-flag*
           #:*obu-forbidden-bit*
           #:*obu-has-size-field*
           #:*obu-padding-byte*
           #:*obu-reserved-1bit*
           #:*obu-size*
           #:*obu-type*
           #:*operating-point-idc*
           #:*operating-points-cnt-minus-1*
           #:*order-hint*
           #:*order-hint-bits*
           #:*order-hint-bits-minus-1*
           #:*order-hints*
           #:*out-u*
           #:*out-v*
           #:*out-y*
           #:*output-frame-height-in-tiles-minus-1*
           #:*output-frame-u*
           #:*output-frame-v*
           #:*output-frame-width-in-tiles-minus-1*
           #:*output-frame-y*
           #:*overlap-flag*
           #:*palette-cache*
           #:*palette-color-idx-uv*
           #:*palette-color-idx-y*
           #:*palette-colors*
           #:*palette-colors-u*
           #:*palette-colors-v*
           #:*palette-colors-y*
           #:*palette-delta-sign-bit-v*
           #:*palette-delta-u*
           #:*palette-delta-v*
           #:*palette-delta-y*
           #:*palette-num-extra-bits-u*
           #:*palette-num-extra-bits-v*
           #:*palette-num-extra-bits-y*
           #:*palette-size-uv*
           #:*palette-size-uv-minus-2*
           #:*palette-size-y*
           #:*palette-size-y-minus-2*
           #:*palette-sizes*
           #:*partition*
           #:*plane-end-x*
           #:*plane-end-y*
           #:*plane-tx-type*
           #:*point-cb-scaling*
           #:*point-cb-value*
           #:*point-cr-scaling*
           #:*point-cr-value*
           #:*point-y-scaling*
           #:*point-y-value*
           #:*pos-x8*
           #:*pos-y8*
           #:*pred-mv*
           #:*prev-frame-id*
           #:*prev-gm-params*
           #:*prev-segment-ids*
           #:*primary-chromaticity-x*
           #:*primary-chromaticity-y*
           #:*primary-ref-frame*
           #:*qm-u*
           #:*qm-v*
           #:*qm-y*
           #:*quant*
           #:*random-register*
           #:*read-deltas*
           #:*reduced-still-picture-header*
           #:*reduced-tx-set*
           #:*ref-bit-depth*
           #:*ref-diff-count*
           #:*ref-diff-mvs*
           #:*ref-frame*
           #:*ref-frame-height*
           #:*ref-frame-id*
           #:*ref-frame-idx*
           #:*ref-frame-sign-bias*
           #:*ref-frame-type*
           #:*ref-frame-width*
           #:*ref-frames*
           #:*ref-id-count*
           #:*ref-id-mvs*
           #:*ref-lr-wiener*
           #:*ref-mi-cols*
           #:*ref-mi-rows*
           #:*ref-mv*
           #:*ref-mv-context*
           #:*ref-mv-idx*
           #:*ref-order-hint*
           #:*ref-render-height*
           #:*ref-render-width*
           #:*ref-sgr-xqd*
           #:*ref-stack-mv*
           #:*ref-subsampling-x*
           #:*ref-subsampling-y*
           #:*ref-upscaled-width*
           #:*ref-valid*
           #:*reference-select*
           #:*refresh-frame-flags*
           #:*render-and-frame-size-different*
           #:*render-height*
           #:*render-height-minus-1*
           #:*render-width*
           #:*render-width-minus-1*
           #:*residual*
           #:*restoration-type*
           #:*saved-gm-params*
           #:*saved-mvs*
           #:*saved-order-hints*
           #:*saved-ref-frames*
           #:*saved-segment-ids*
           #:*scalability-mode-idc*
           #:*scalability-structure-reserved-3bits*
           #:*scaling-lut*
           #:*scaling-shift*
           #:*seconds-flag*
           #:*seconds-value*
           #:*seen-frame-header*
           #:*seg-id-pre-skip*
           #:*seg-id-predicted*
           #:*seg-qm-level*
           #:*segment-id*
           #:*segment-ids*
           #:*segmentation-enabled*
           #:*segmentation-temporal-update*
           #:*segmentation-update-data*
           #:*segmentation-update-map*
           #:*separate-uv-delta-q*
           #:*seq-choose-integer-mv*
           #:*seq-choose-screen-content-tools*
           #:*seq-force-integer-mv*
           #:*seq-force-screen-content-tools*
           #:*seq-level-idx*
           #:*seq-profile*
           #:*seq-tier*
           #:*show-existing-frame*
           #:*show-frame*
           #:*showable-frame*
           #:*sign-bit*
           #:*single-ref-p1*
           #:*single-ref-p2*
           #:*single-ref-p3*
           #:*single-ref-p4*
           #:*single-ref-p5*
           #:*single-ref-p6*
           #:*skip*
           #:*skip-mode*
           #:*skip-mode-frame*
           #:*skip-mode-present*
           #:*skip-modes*
           #:*skips*
           #:*spatial-id*
           #:*spatial-layer-description-present-flag*
           #:*spatial-layer-dimensions-present-flag*
           #:*spatial-layer-max-height*
           #:*spatial-layer-max-width*
           #:*spatial-layer-ref-id*
           #:*spatial-layers-cnt-minus-1*
           #:*split-or-horz*
           #:*split-or-vert*
           #:*still-picture*
           #:*stripe-end-y*
           #:*stripe-start-y*
           #:*subexp-bits*
           #:*subexp-bools*
           #:*subexp-final-bits*
           #:*subexp-more-bits*
           #:*subexp-more-bools*
           #:*subexp-unif-bools*
           #:*subsampling-x*
           #:*subsampling-y*
           #:*superres-denom*
           #:*symbol-range*
           #:*symbol-value*
           #:*temporal-group-description-present-flag*
           #:*temporal-group-ref-cnt*
           #:*temporal-group-ref-pic-diff*
           #:*temporal-group-size*
           #:*temporal-group-spatial-switching-up-point-flag*
           #:*temporal-group-temporal-id*
           #:*temporal-group-temporal-switching-up-point-flag*
           #:*temporal-id*
           #:*tg-end*
           #:*tg-start*
           #:*tile-cols*
           #:*tile-cols-log2*
           #:*tile-count-minus-1*
           #:*tile-data-size-minus-1*
           #:*tile-height*
           #:*tile-num*
           #:*tile-rows*
           #:*tile-rows-log2*
           #:*tile-size-bytes*
           #:*tile-size-bytes-minus-1*
           #:*tile-size-minus-1*
           #:*tile-start-and-end-present-flag*
           #:*tile-width*
           #:*time-offset-length*
           #:*time-offset-value*
           #:*time-scale*
           #:*timing-info-present-flag*
           #:*total-matches*
           #:*trailing-one-bit*
           #:*trailing-zero-bit*
           #:*transfer-characteristics*
           #:*twelve-bit*
           #:*tx-depth*
           #:*tx-mode*
           #:*tx-mode-select*
           #:*tx-size*
           #:*tx-sizes*
           #:*tx-type*
           #:*tx-types*
           #:*txfm-split*
           #:*uni-comp-ref*
           #:*uni-comp-ref-p1*
           #:*uni-comp-ref-p2*
           #:*uniform-tile-spacing-flag*
           #:*update-grain*
           #:*update-mode-delta*
           #:*update-ref-delta*
           #:*upscaled-cdef-frame*
           #:*upscaled-curr-frame*
           #:*upscaled-width*
           #:*use-128x128-superblock*
           #:*use-filter-intra*
           #:*use-intrabc*
           #:*use-obmc*
           #:*use-palette-color-cache-u*
           #:*use-palette-color-cache-y*
           #:*use-ref-frame-mvs*
           #:*use-sgrproj*
           #:*use-superres*
           #:*use-wiener*
           #:*uses-lr*
           #:*using-qmatrix*
           #:*uv-mode*
           #:*uv-modes*
           #:*wedge-index*
           #:*wedge-interintra*
           #:*wedge-masks*
           #:*wedge-sign*
           #:*weight-stack*
           #:*white-point-chromaticity-x*
           #:*white-point-chromaticity-y*
           #:*width-in-sbs-minus-1*
           #:*y-mode*
           #:*y-modes*
           #:*zero-bit*
           #:*zero-mv*
           #:*zero-mv-context*))
(in-package :clairn/media/av1-state)

(defvar *above-dc-context* nil) ; AboveDcContext
(defvar *above-intra* nil) ; AboveIntra
(defvar *above-level-context* nil) ; AboveLevelContext
(defvar *above-ref-frame* nil) ; AboveRefFrame
(defvar *above-row* nil) ; AboveRow
(defvar *above-seg-pred-context* nil) ; AboveSegPredContext
(defvar *above-single* nil) ; AboveSingle
(defvar *additional-frame-id-length-minus-1* nil) ; additional_frame_id_length_minus_1
(defvar *all-lossless* nil) ; AllLossless
(defvar *all-zero* nil) ; all_zero
(defvar *allow-high-precision-mv* nil) ; allow_high_precision_mv
(defvar *allow-intrabc* nil) ; allow_intrabc
(defvar *allow-screen-content-tools* nil) ; allow_screen_content_tools
(defvar *allow-warped-motion* nil) ; allow_warped_motion
(defvar *anchor-frame-idx* nil) ; anchor_frame_idx
(defvar *anchor-frames* nil) ; AnchorFrames
(defvar *anchor-tile-col* nil) ; anchor_tile_col
(defvar *anchor-tile-row* nil) ; anchor_tile_row
(defvar *angle-delta-uv* nil) ; AngleDeltaUV angle_delta_uv
(defvar *angle-delta-y* nil) ; AngleDeltaY angle_delta_y
(defvar *apply-grain* nil) ; apply_grain
(defvar *ar-coeff-lag* nil) ; ar_coeff_lag
(defvar *ar-coeff-shift-minus-6* nil) ; ar_coeff_shift_minus_6
(defvar *ar-coeffs-cb-plus-128* nil) ; ar_coeffs_cb_plus_128
(defvar *ar-coeffs-cr-plus-128* nil) ; ar_coeffs_cr_plus_128
(defvar *ar-coeffs-y-plus-128* nil) ; ar_coeffs_y_plus_128
(defvar *avail-l* nil) ; AvailL
(defvar *avail-l-chroma* nil) ; AvailLChroma
(defvar *avail-u* nil) ; AvailU
(defvar *avail-u-chroma* nil) ; AvailUChroma
(defvar *base-q-idx* nil) ; base_q_idx
(defvar *bck-weight* nil) ; BckWeight
(defvar *bit-depth* nil) ; BitDepth
(defvar *block-decoded* nil) ; BlockDecoded
(defvar *buffer-delay-length-minus-1* nil) ; buffer_delay_length_minus_1
(defvar *buffer-removal-time* nil) ; buffer_removal_time
(defvar *buffer-removal-time-length-minus-1* nil) ; buffer_removal_time_length_minus_1
(defvar *buffer-removal-time-present-flag* nil) ; buffer_removal_time_present_flag
(defvar *bx* nil) ; Bx
(defvar *by* nil) ; By
(defvar *cand-list* nil) ; CandList
(defvar *cb-grain* nil) ; CbGrain
(defvar *cb-luma-mult* nil) ; cb_luma_mult
(defvar *cb-mult* nil) ; cb_mult
(defvar *cb-offset* nil) ; cb_offset
(defvar *cdef-available* nil) ; CdefAvailable
(defvar *cdef-bits* nil) ; cdef_bits
(defvar *cdef-damping* nil) ; CdefDamping
(defvar *cdef-damping-minus-3* nil) ; cdef_damping_minus_3
(defvar *cdef-frame* nil) ; CdefFrame
(defvar *cdef-idx* nil) ; cdef_idx
(defvar *cdef-uv-pri-strength* nil) ; cdef_uv_pri_strength
(defvar *cdef-uv-sec-strength* nil) ; cdef_uv_sec_strength
(defvar *cdef-y-pri-strength* nil) ; cdef_y_pri_strength
(defvar *cdef-y-sec-strength* nil) ; cdef_y_sec_strength
(defvar *cfl-alpha-signs* nil) ; cfl_alpha_signs
(defvar *cfl-alpha-u* nil) ; CflAlphaU cfl_alpha_u
(defvar *cfl-alpha-v* nil) ; CflAlphaV cfl_alpha_v
(defvar *chroma-sample-position* nil) ; chroma_sample_position
(defvar *chroma-scaling-from-luma* nil) ; chroma_scaling_from_luma
(defvar *clip-to-restricted-range* nil) ; clip_to_restricted_range
(defvar *close-matches* nil) ; CloseMatches
(defvar *cnt-dropped-flag* nil) ; cnt_dropped_flag
(defvar *coded-denom* nil) ; coded_denom
(defvar *coded-lossless* nil) ; CodedLossless
(defvar *coded-tile-data* nil) ; coded_tile_data
(defvar *coeff-base* nil) ; coeff_base
(defvar *coeff-base-eob* nil) ; coeff_base_eob
(defvar *coeff-br* nil) ; coeff_br
(defvar *color-context-hash* nil) ; ColorContextHash
(defvar *color-description-present-flag* nil) ; color_description_present_flag
(defvar *color-index-map-uv* nil) ; color_index_map_uv
(defvar *color-index-map-y* nil) ; color_index_map_y
(defvar *color-map-uv* nil) ; ColorMapUV
(defvar *color-map-y* nil) ; ColorMapY
(defvar *color-order* nil) ; ColorOrder
(defvar *color-primaries* nil) ; color_primaries
(defvar *color-range* nil) ; color_range
(defvar *comp-bwdref* nil) ; comp_bwdref
(defvar *comp-bwdref-p1* nil) ; comp_bwdref_p1
(defvar *comp-group-idx* nil) ; comp_group_idx
(defvar *comp-group-idxs* nil) ; CompGroupIdxs
(defvar *comp-mode* nil) ; comp_mode
(defvar *comp-ref* nil) ; comp_ref
(defvar *comp-ref-p1* nil) ; comp_ref_p1
(defvar *comp-ref-p2* nil) ; comp_ref_p2
(defvar *comp-ref-type* nil) ; comp_ref_type
(defvar *compound-idx* nil) ; compound_idx
(defvar *compound-idxs* nil) ; CompoundIdxs
(defvar *compound-mode* nil) ; compound_mode
(defvar *compound-type* nil) ; compound_type
(defvar *context-update-tile-id* nil) ; context_update_tile_id
(defvar *counting-type* nil) ; counting_type
(defvar *cr-grain* nil) ; CrGrain
(defvar *cr-luma-mult* nil) ; cr_luma_mult
(defvar *cr-mult* nil) ; cr_mult
(defvar *cr-offset* nil) ; cr_offset
(defvar *curr-frame* nil) ; CurrFrame
(defvar *current-frame-id* nil) ; current_frame_id
(defvar *current-q-index* nil) ; CurrentQIndex
(defvar *dc-sign* nil) ; dc_sign
(defvar *dec-ct* nil) ; DecCT
(defvar *decoder-buffer-delay* nil) ; decoder_buffer_delay
(defvar *decoder-model-info-present-flag* nil) ; decoder_model_info_present_flag
(defvar *decoder-model-present-for-this-op* nil) ; decoder_model_present_for_this_op
(defvar *delta-coded* nil) ; delta_coded
(defvar *delta-encode-palette-colors-v* nil) ; delta_encode_palette_colors_v
(defvar *delta-frame-id* nil) ; DeltaFrameId
(defvar *delta-frame-id-length-minus-2* nil) ; delta_frame_id_length_minus_2
(defvar *delta-frame-id-minus-1* nil) ; delta_frame_id_minus_1
(defvar *delta-l-fs* nil) ; DeltaLFs
(defvar *delta-lf* nil) ; DeltaLF
(defvar *delta-lf-abs* nil) ; delta_lf_abs
(defvar *delta-lf-abs-bits* nil) ; delta_lf_abs_bits
(defvar *delta-lf-multi* nil) ; delta_lf_multi
(defvar *delta-lf-present* nil) ; delta_lf_present
(defvar *delta-lf-rem-bits* nil) ; delta_lf_rem_bits
(defvar *delta-lf-res* nil) ; delta_lf_res
(defvar *delta-lf-sign-bit* nil) ; delta_lf_sign_bit
(defvar *delta-q* nil) ; delta_q
(defvar *delta-q-abs* nil) ; delta_q_abs
(defvar *delta-q-abs-bits* nil) ; delta_q_abs_bits
(defvar *delta-q-present* nil) ; delta_q_present
(defvar *delta-q-rem-bits* nil) ; delta_q_rem_bits
(defvar *delta-q-res* nil) ; delta_q_res
(defvar *delta-q-sign-bit* nil) ; delta_q_sign_bit
(defvar *delta-qu-ac* nil) ; DeltaQUAc
(defvar *delta-qu-dc* nil) ; DeltaQUDc
(defvar *delta-qv-ac* nil) ; DeltaQVAc
(defvar *delta-qv-dc* nil) ; DeltaQVDc
(defvar *delta-qy-dc* nil) ; DeltaQYDc
(defvar *dequant* nil) ; Dequant
(defvar *diff-uv-delta* nil) ; diff_uv_delta
(defvar *disable-cdf-update* nil) ; disable_cdf_update
(defvar *disable-frame-end-update-cdf* nil) ; disable_frame_end_update_cdf
(defvar *discontinuity-flag* nil) ; discontinuity_flag
(defvar *disp-ct* nil) ; DispCT
(defvar *display-frame-id* nil) ; display_frame_id
(defvar *drl-ctx-stack* nil) ; DrlCtxStack
(defvar *drl-mode* nil) ; drl_mode
(defvar *enable-cdef* nil) ; enable_cdef
(defvar *enable-dual-filter* nil) ; enable_dual_filter
(defvar *enable-filter-intra* nil) ; enable_filter_intra
(defvar *enable-interintra-compound* nil) ; enable_interintra_compound
(defvar *enable-intra-edge-filter* nil) ; enable_intra_edge_filter
(defvar *enable-jnt-comp* nil) ; enable_jnt_comp
(defvar *enable-masked-compound* nil) ; enable_masked_compound
(defvar *enable-order-hint* nil) ; enable_order_hint
(defvar *enable-ref-frame-mvs* nil) ; enable_ref_frame_mvs
(defvar *enable-restoration* nil) ; enable_restoration
(defvar *enable-superres* nil) ; enable_superres
(defvar *enable-warped-motion* nil) ; enable_warped_motion
(defvar *encoder-buffer-delay* nil) ; encoder_buffer_delay
(defvar *eob-extra* nil) ; eob_extra
(defvar *eob-extra-bit* nil) ; eob_extra_bit
(defvar *eob-pt-1024* nil) ; eob_pt_1024
(defvar *eob-pt-128* nil) ; eob_pt_128
(defvar *eob-pt-16* nil) ; eob_pt_16
(defvar *eob-pt-256* nil) ; eob_pt_256
(defvar *eob-pt-32* nil) ; eob_pt_32
(defvar *eob-pt-512* nil) ; eob_pt_512
(defvar *eob-pt-64* nil) ; eob_pt_64
(defvar *equal-picture-interval* nil) ; equal_picture_interval
(defvar *error-resilient-mode* nil) ; error_resilient_mode
(defvar *extension-header-reserved-3bits* nil) ; extension_header_reserved_3bits
(defvar *feature-data* nil) ; FeatureData
(defvar *feature-enabled* nil) ; FeatureEnabled feature_enabled
(defvar *feature-value* nil) ; feature_value
(defvar *film-grain-params-present* nil) ; film_grain_params_present
(defvar *film-grain-params-ref-idx* nil) ; film_grain_params_ref_idx
(defvar *filter-intra-mode* nil) ; filter_intra_mode
(defvar *force-integer-mv* nil) ; force_integer_mv
(defvar *found-match* nil) ; FoundMatch
(defvar *found-ref* nil) ; found_ref
(defvar *frame-height* nil) ; FrameHeight
(defvar *frame-height-bits-minus-1* nil) ; frame_height_bits_minus_1
(defvar *frame-height-minus-1* nil) ; frame_height_minus_1
(defvar *frame-id-numbers-present-flag* nil) ; frame_id_numbers_present_flag
(defvar *frame-is-intra* nil) ; FrameIsIntra
(defvar *frame-presentation-time* nil) ; frame_presentation_time
(defvar *frame-presentation-time-length-minus-1* nil) ; frame_presentation_time_length_minus_1
(defvar *frame-refs-short-signaling* nil) ; frame_refs_short_signaling
(defvar *frame-restoration-type* nil) ; FrameRestorationType
(defvar *frame-size-override-flag* nil) ; frame_size_override_flag
(defvar *frame-store* nil) ; FrameStore
(defvar *frame-to-show-map-idx* nil) ; frame_to_show_map_idx
(defvar *frame-type* nil) ; frame_type
(defvar *frame-width* nil) ; FrameWidth
(defvar *frame-width-bits-minus-1* nil) ; frame_width_bits_minus_1
(defvar *frame-width-minus-1* nil) ; frame_width_minus_1
(defvar *full-timestamp-flag* nil) ; full_timestamp_flag
(defvar *fwd-weight* nil) ; FwdWeight
(defvar *global-mvs* nil) ; GlobalMvs
(defvar *gm-params* nil) ; gm_params
(defvar *gm-type* nil) ; GmType
(defvar *gold-frame-idx* nil) ; gold_frame_idx
(defvar *golomb-data-bit* nil) ; golomb_data_bit
(defvar *golomb-length-bit* nil) ; golomb_length_bit
(defvar *grain-center* nil) ; GrainCenter
(defvar *grain-max* nil) ; GrainMax
(defvar *grain-min* nil) ; GrainMin
(defvar *grain-scale-shift* nil) ; grain_scale_shift
(defvar *grain-scaling-minus-8* nil) ; grain_scaling_minus_8
(defvar *grain-seed* nil) ; grain_seed
(defvar *has-chroma* nil) ; HasChroma
(defvar *has-palette-uv* nil) ; has_palette_uv
(defvar *has-palette-y* nil) ; has_palette_y
(defvar *height-in-sbs-minus-1* nil) ; height_in_sbs_minus_1
(defvar *high-bitdepth* nil) ; high_bitdepth
(defvar *hours-flag* nil) ; hours_flag
(defvar *hours-value* nil) ; hours_value
(defvar *increment-tile-cols-log2* nil) ; increment_tile_cols_log2
(defvar *increment-tile-rows-log2* nil) ; increment_tile_rows_log2
(defvar *initial-display-delay-minus-1* nil) ; initial_display_delay_minus_1
(defvar *initial-display-delay-present-flag* nil) ; initial_display_delay_present_flag
(defvar *initial-display-delay-present-for-this-op* nil) ; initial_display_delay_present_for_this_op
(defvar *inter-post-round* nil) ; InterPostRound
(defvar *inter-round0* nil) ; InterRound0
(defvar *inter-round1* nil) ; InterRound1
(defvar *inter-tx-sizes* nil) ; InterTxSizes
(defvar *inter-tx-type* nil) ; inter_tx_type
(defvar *interintra* nil) ; interintra
(defvar *interintra-mode* nil) ; interintra_mode
(defvar *interp-filter* nil) ; interp_filter
(defvar *interp-filters* nil) ; InterpFilters
(defvar *interpolation-filter* nil) ; interpolation_filter
(defvar *intra-frame-y-mode* nil) ; intra_frame_y_mode
(defvar *intra-tx-type* nil) ; intra_tx_type
(defvar *is-filter-switchable* nil) ; is_filter_switchable
(defvar *is-global* nil) ; is_global
(defvar *is-inter* nil) ; is_inter
(defvar *is-inter-intra* nil) ; IsInterIntra
(defvar *is-inters* nil) ; IsInters
(defvar *is-motion-mode-switchable* nil) ; is_motion_mode_switchable
(defvar *is-rot-zoom* nil) ; is_rot_zoom
(defvar *is-translation* nil) ; is_translation
(defvar *itu-t-t35-country-code* nil) ; itu_t_t35_country_code
(defvar *itu-t-t35-country-code-extension-byte* nil) ; itu_t_t35_country_code_extension_byte
(defvar *itu-t-t35-payload-bytes* nil) ; itu_t_t35_payload_bytes
(defvar *last-active-seg-id* nil) ; LastActiveSegId
(defvar *last-frame-idx* nil) ; last_frame_idx
(defvar *left-col* nil) ; LeftCol
(defvar *left-dc-context* nil) ; LeftDcContext
(defvar *left-intra* nil) ; LeftIntra
(defvar *left-level-context* nil) ; LeftLevelContext
(defvar *left-ref-frame* nil) ; LeftRefFrame
(defvar *left-seg-pred-context* nil) ; LeftSegPredContext
(defvar *left-single* nil) ; LeftSingle
(defvar *local-valid* nil) ; LocalValid
(defvar *local-warp-params* nil) ; LocalWarpParams
(defvar *loop-filter-delta-enabled* nil) ; loop_filter_delta_enabled
(defvar *loop-filter-delta-update* nil) ; loop_filter_delta_update
(defvar *loop-filter-level* nil) ; loop_filter_level
(defvar *loop-filter-mode-deltas* nil) ; loop_filter_mode_deltas
(defvar *loop-filter-ref-deltas* nil) ; loop_filter_ref_deltas
(defvar *loop-filter-sharpness* nil) ; loop_filter_sharpness
(defvar *loop-restoration-size* nil) ; LoopRestorationSize
(defvar *loopfilter-tx-sizes* nil) ; LoopfilterTxSizes
(defvar *lossless* nil) ; Lossless
(defvar *lossless-array* nil) ; LosslessArray
(defvar *low-delay-mode-flag* nil) ; low_delay_mode_flag
(defvar *lr-frame* nil) ; LrFrame
(defvar *lr-sgr-set* nil) ; LrSgrSet lr_sgr_set
(defvar *lr-sgr-xqd* nil) ; LrSgrXqd
(defvar *lr-type* nil) ; LrType lr_type
(defvar *lr-unit-extra-shift* nil) ; lr_unit_extra_shift
(defvar *lr-unit-shift* nil) ; lr_unit_shift
(defvar *lr-uv-shift* nil) ; lr_uv_shift
(defvar *lr-wiener* nil) ; LrWiener
(defvar *luma-grain* nil) ; LumaGrain
(defvar *luminance-max* nil) ; luminance_max
(defvar *luminance-min* nil) ; luminance_min
(defvar *mask* nil) ; Mask
(defvar *mask-type* nil) ; mask_type
(defvar *master-mask* nil) ; MasterMask
(defvar *matrix-coefficients* nil) ; matrix_coefficients
(defvar *max-cll* nil) ; max_cll
(defvar *max-fall* nil) ; max_fall
(defvar *max-frame-height-minus-1* nil) ; max_frame_height_minus_1
(defvar *max-frame-width-minus-1* nil) ; max_frame_width_minus_1
(defvar *max-luma-h* nil) ; MaxLumaH
(defvar *max-luma-w* nil) ; MaxLumaW
(defvar *metadata-type* nil) ; metadata_type
(defvar *mf-mvs* nil) ; MfMvs
(defvar *mf-ref-frames* nil) ; MfRefFrames
(defvar *mi-col* nil) ; MiCol
(defvar *mi-col-end* nil) ; MiColEnd
(defvar *mi-col-start* nil) ; MiColStart
(defvar *mi-col-starts* nil) ; MiColStarts
(defvar *mi-cols* nil) ; MiCols
(defvar *mi-row* nil) ; MiRow
(defvar *mi-row-end* nil) ; MiRowEnd
(defvar *mi-row-start* nil) ; MiRowStart
(defvar *mi-row-starts* nil) ; MiRowStarts
(defvar *mi-rows* nil) ; MiRows
(defvar *mi-size* nil) ; MiSize
(defvar *mi-sizes* nil) ; MiSizes
(defvar *minutes-flag* nil) ; minutes_flag
(defvar *minutes-value* nil) ; minutes_value
(defvar *mono-chrome* nil) ; mono_chrome
(defvar *motion-field-mvs* nil) ; MotionFieldMvs
(defvar *motion-mode* nil) ; motion_mode
(defvar *mv* nil) ; Mv
(defvar *mv-bit* nil) ; mv_bit
(defvar *mv-class* nil) ; mv_class
(defvar *mv-class0-bit* nil) ; mv_class0_bit
(defvar *mv-class0-fr* nil) ; mv_class0_fr
(defvar *mv-class0-hp* nil) ; mv_class0_hp
(defvar *mv-ctx* nil) ; MvCtx
(defvar *mv-fr* nil) ; mv_fr
(defvar *mv-hp* nil) ; mv_hp
(defvar *mv-joint* nil) ; mv_joint
(defvar *mv-sign* nil) ; mv_sign
(defvar *mvs* nil) ; Mvs
(defvar *n-frames* nil) ; n_frames
(defvar *new-mv* nil) ; new_mv
(defvar *new-mv-context* nil) ; NewMvContext
(defvar *new-mv-count* nil) ; NewMvCount
(defvar *num-cb-points* nil) ; num_cb_points
(defvar *num-cr-points* nil) ; num_cr_points
(defvar *num-mv-found* nil) ; NumMvFound
(defvar *num-planes* nil) ; NumPlanes
(defvar *num-samples* nil) ; NumSamples
(defvar *num-samples-scanned* nil) ; NumSamplesScanned
(defvar *num-ticks-per-picture-minus-1* nil) ; num_ticks_per_picture_minus_1
(defvar *num-tiles* nil) ; NumTiles
(defvar *num-units-in-decoding-tick* nil) ; num_units_in_decoding_tick
(defvar *num-units-in-display-tick* nil) ; num_units_in_display_tick
(defvar *num-y-points* nil) ; num_y_points
(defvar *obu-extension-flag* nil) ; obu_extension_flag
(defvar *obu-forbidden-bit* nil) ; obu_forbidden_bit
(defvar *obu-has-size-field* nil) ; obu_has_size_field
(defvar *obu-padding-byte* nil) ; obu_padding_byte
(defvar *obu-reserved-1bit* nil) ; obu_reserved_1bit
(defvar *obu-size* nil) ; obu_size
(defvar *obu-type* nil) ; obu_type
(defvar *operating-point-idc* nil) ; OperatingPointIdc operating_point_idc
(defvar *operating-points-cnt-minus-1* nil) ; operating_points_cnt_minus_1
(defvar *order-hint* nil) ; OrderHint order_hint
(defvar *order-hint-bits* nil) ; OrderHintBits
(defvar *order-hint-bits-minus-1* nil) ; order_hint_bits_minus_1
(defvar *order-hints* nil) ; OrderHints
(defvar *out-u* nil) ; OutU
(defvar *out-v* nil) ; OutV
(defvar *out-y* nil) ; OutY
(defvar *output-frame-height-in-tiles-minus-1* nil) ; output_frame_height_in_tiles_minus_1
(defvar *output-frame-u* nil) ; OutputFrameU
(defvar *output-frame-v* nil) ; OutputFrameV
(defvar *output-frame-width-in-tiles-minus-1* nil) ; output_frame_width_in_tiles_minus_1
(defvar *output-frame-y* nil) ; OutputFrameY
(defvar *overlap-flag* nil) ; overlap_flag
(defvar *palette-cache* nil) ; PaletteCache
(defvar *palette-color-idx-uv* nil) ; palette_color_idx_uv
(defvar *palette-color-idx-y* nil) ; palette_color_idx_y
(defvar *palette-colors* nil) ; PaletteColors
(defvar *palette-colors-u* nil) ; palette_colors_u
(defvar *palette-colors-v* nil) ; palette_colors_v
(defvar *palette-colors-y* nil) ; palette_colors_y
(defvar *palette-delta-sign-bit-v* nil) ; palette_delta_sign_bit_v
(defvar *palette-delta-u* nil) ; palette_delta_u
(defvar *palette-delta-v* nil) ; palette_delta_v
(defvar *palette-delta-y* nil) ; palette_delta_y
(defvar *palette-num-extra-bits-u* nil) ; palette_num_extra_bits_u
(defvar *palette-num-extra-bits-v* nil) ; palette_num_extra_bits_v
(defvar *palette-num-extra-bits-y* nil) ; palette_num_extra_bits_y
(defvar *palette-size-uv* nil) ; PaletteSizeUV
(defvar *palette-size-uv-minus-2* nil) ; palette_size_uv_minus_2
(defvar *palette-size-y* nil) ; PaletteSizeY
(defvar *palette-size-y-minus-2* nil) ; palette_size_y_minus_2
(defvar *palette-sizes* nil) ; PaletteSizes
(defvar *partition* nil) ; partition
(defvar *plane-end-x* nil) ; PlaneEndX
(defvar *plane-end-y* nil) ; PlaneEndY
(defvar *plane-tx-type* nil) ; PlaneTxType
(defvar *point-cb-scaling* nil) ; point_cb_scaling
(defvar *point-cb-value* nil) ; point_cb_value
(defvar *point-cr-scaling* nil) ; point_cr_scaling
(defvar *point-cr-value* nil) ; point_cr_value
(defvar *point-y-scaling* nil) ; point_y_scaling
(defvar *point-y-value* nil) ; point_y_value
(defvar *pos-x8* nil) ; PosX8
(defvar *pos-y8* nil) ; PosY8
(defvar *pred-mv* nil) ; PredMv
(defvar *prev-frame-id* nil) ; PrevFrameID
(defvar *prev-gm-params* nil) ; PrevGmParams
(defvar *prev-segment-ids* nil) ; PrevSegmentIds
(defvar *primary-chromaticity-x* nil) ; primary_chromaticity_x
(defvar *primary-chromaticity-y* nil) ; primary_chromaticity_y
(defvar *primary-ref-frame* nil) ; primary_ref_frame
(defvar *qm-u* nil) ; qm_u
(defvar *qm-v* nil) ; qm_v
(defvar *qm-y* nil) ; qm_y
(defvar *quant* nil) ; Quant
(defvar *random-register* nil) ; RandomRegister
(defvar *read-deltas* nil) ; ReadDeltas
(defvar *reduced-still-picture-header* nil) ; reduced_still_picture_header
(defvar *reduced-tx-set* nil) ; reduced_tx_set
(defvar *ref-bit-depth* nil) ; RefBitDepth
(defvar *ref-diff-count* nil) ; RefDiffCount
(defvar *ref-diff-mvs* nil) ; RefDiffMvs
(defvar *ref-frame* nil) ; RefFrame
(defvar *ref-frame-height* nil) ; RefFrameHeight
(defvar *ref-frame-id* nil) ; RefFrameId
(defvar *ref-frame-idx* nil) ; ref_frame_idx
(defvar *ref-frame-sign-bias* nil) ; RefFrameSignBias
(defvar *ref-frame-type* nil) ; RefFrameType
(defvar *ref-frame-width* nil) ; RefFrameWidth
(defvar *ref-frames* nil) ; RefFrames
(defvar *ref-id-count* nil) ; RefIdCount
(defvar *ref-id-mvs* nil) ; RefIdMvs
(defvar *ref-lr-wiener* nil) ; RefLrWiener
(defvar *ref-mi-cols* nil) ; RefMiCols
(defvar *ref-mi-rows* nil) ; RefMiRows
(defvar *ref-mv* nil) ; ref_mv
(defvar *ref-mv-context* nil) ; RefMvContext
(defvar *ref-mv-idx* nil) ; RefMvIdx
(defvar *ref-order-hint* nil) ; RefOrderHint ref_order_hint
(defvar *ref-render-height* nil) ; RefRenderHeight
(defvar *ref-render-width* nil) ; RefRenderWidth
(defvar *ref-sgr-xqd* nil) ; RefSgrXqd
(defvar *ref-stack-mv* nil) ; RefStackMv
(defvar *ref-subsampling-x* nil) ; RefSubsamplingX
(defvar *ref-subsampling-y* nil) ; RefSubsamplingY
(defvar *ref-upscaled-width* nil) ; RefUpscaledWidth
(defvar *ref-valid* nil) ; RefValid
(defvar *reference-select* nil) ; reference_select
(defvar *refresh-frame-flags* nil) ; refresh_frame_flags
(defvar *render-and-frame-size-different* nil) ; render_and_frame_size_different
(defvar *render-height* nil) ; RenderHeight
(defvar *render-height-minus-1* nil) ; render_height_minus_1
(defvar *render-width* nil) ; RenderWidth
(defvar *render-width-minus-1* nil) ; render_width_minus_1
(defvar *residual* nil) ; Residual
(defvar *restoration-type* nil) ; restoration_type
(defvar *saved-gm-params* nil) ; SavedGmParams
(defvar *saved-mvs* nil) ; SavedMvs
(defvar *saved-order-hints* nil) ; SavedOrderHints
(defvar *saved-ref-frames* nil) ; SavedRefFrames
(defvar *saved-segment-ids* nil) ; SavedSegmentIds
(defvar *scalability-mode-idc* nil) ; scalability_mode_idc
(defvar *scalability-structure-reserved-3bits* nil) ; scalability_structure_reserved_3bits
(defvar *scaling-lut* nil) ; ScalingLut
(defvar *scaling-shift* nil) ; ScalingShift
(defvar *seconds-flag* nil) ; seconds_flag
(defvar *seconds-value* nil) ; seconds_value
(defvar *seen-frame-header* nil) ; SeenFrameHeader
(defvar *seg-id-pre-skip* nil) ; SegIdPreSkip
(defvar *seg-id-predicted* nil) ; seg_id_predicted
(defvar *seg-qm-level* nil) ; SegQMLevel
(defvar *segment-id* nil) ; segment_id
(defvar *segment-ids* nil) ; SegmentIds
(defvar *segmentation-enabled* nil) ; segmentation_enabled
(defvar *segmentation-temporal-update* nil) ; segmentation_temporal_update
(defvar *segmentation-update-data* nil) ; segmentation_update_data
(defvar *segmentation-update-map* nil) ; segmentation_update_map
(defvar *separate-uv-delta-q* nil) ; separate_uv_delta_q
(defvar *seq-choose-integer-mv* nil) ; seq_choose_integer_mv
(defvar *seq-choose-screen-content-tools* nil) ; seq_choose_screen_content_tools
(defvar *seq-force-integer-mv* nil) ; seq_force_integer_mv
(defvar *seq-force-screen-content-tools* nil) ; seq_force_screen_content_tools
(defvar *seq-level-idx* nil) ; seq_level_idx
(defvar *seq-profile* nil) ; seq_profile
(defvar *seq-tier* nil) ; seq_tier
(defvar *show-existing-frame* nil) ; show_existing_frame
(defvar *show-frame* nil) ; show_frame
(defvar *showable-frame* nil) ; showable_frame
(defvar *sign-bit* nil) ; sign_bit
(defvar *single-ref-p1* nil) ; single_ref_p1
(defvar *single-ref-p2* nil) ; single_ref_p2
(defvar *single-ref-p3* nil) ; single_ref_p3
(defvar *single-ref-p4* nil) ; single_ref_p4
(defvar *single-ref-p5* nil) ; single_ref_p5
(defvar *single-ref-p6* nil) ; single_ref_p6
(defvar *skip* nil) ; skip
(defvar *skip-mode* nil) ; skip_mode
(defvar *skip-mode-frame* nil) ; SkipModeFrame
(defvar *skip-mode-present* nil) ; skip_mode_present
(defvar *skip-modes* nil) ; SkipModes
(defvar *skips* nil) ; Skips
(defvar *spatial-id* nil) ; spatial_id
(defvar *spatial-layer-description-present-flag* nil) ; spatial_layer_description_present_flag
(defvar *spatial-layer-dimensions-present-flag* nil) ; spatial_layer_dimensions_present_flag
(defvar *spatial-layer-max-height* nil) ; spatial_layer_max_height
(defvar *spatial-layer-max-width* nil) ; spatial_layer_max_width
(defvar *spatial-layer-ref-id* nil) ; spatial_layer_ref_id
(defvar *spatial-layers-cnt-minus-1* nil) ; spatial_layers_cnt_minus_1
(defvar *split-or-horz* nil) ; split_or_horz
(defvar *split-or-vert* nil) ; split_or_vert
(defvar *still-picture* nil) ; still_picture
(defvar *stripe-end-y* nil) ; StripeEndY
(defvar *stripe-start-y* nil) ; StripeStartY
(defvar *subexp-bits* nil) ; subexp_bits
(defvar *subexp-bools* nil) ; subexp_bools
(defvar *subexp-final-bits* nil) ; subexp_final_bits
(defvar *subexp-more-bits* nil) ; subexp_more_bits
(defvar *subexp-more-bools* nil) ; subexp_more_bools
(defvar *subexp-unif-bools* nil) ; subexp_unif_bools
(defvar *subsampling-x* nil) ; subsampling_x
(defvar *subsampling-y* nil) ; subsampling_y
(defvar *superres-denom* nil) ; SuperresDenom
(defvar *symbol-range* nil) ; SymbolRange
(defvar *symbol-value* nil) ; SymbolValue
(defvar *temporal-group-description-present-flag* nil) ; temporal_group_description_present_flag
(defvar *temporal-group-ref-cnt* nil) ; temporal_group_ref_cnt
(defvar *temporal-group-ref-pic-diff* nil) ; temporal_group_ref_pic_diff
(defvar *temporal-group-size* nil) ; temporal_group_size
(defvar *temporal-group-spatial-switching-up-point-flag* nil) ; temporal_group_spatial_switching_up_point_flag
(defvar *temporal-group-temporal-id* nil) ; temporal_group_temporal_id
(defvar *temporal-group-temporal-switching-up-point-flag* nil) ; temporal_group_temporal_switching_up_point_flag
(defvar *temporal-id* nil) ; temporal_id
(defvar *tg-end* nil) ; tg_end
(defvar *tg-start* nil) ; tg_start
(defvar *tile-cols* nil) ; TileCols
(defvar *tile-cols-log2* nil) ; TileColsLog2
(defvar *tile-count-minus-1* nil) ; tile_count_minus_1
(defvar *tile-data-size-minus-1* nil) ; tile_data_size_minus_1
(defvar *tile-height* nil) ; TileHeight
(defvar *tile-num* nil) ; TileNum
(defvar *tile-rows* nil) ; TileRows
(defvar *tile-rows-log2* nil) ; TileRowsLog2
(defvar *tile-size-bytes* nil) ; TileSizeBytes
(defvar *tile-size-bytes-minus-1* nil) ; tile_size_bytes_minus_1
(defvar *tile-size-minus-1* nil) ; tile_size_minus_1
(defvar *tile-start-and-end-present-flag* nil) ; tile_start_and_end_present_flag
(defvar *tile-width* nil) ; TileWidth
(defvar *time-offset-length* nil) ; time_offset_length
(defvar *time-offset-value* nil) ; time_offset_value
(defvar *time-scale* nil) ; time_scale
(defvar *timing-info-present-flag* nil) ; timing_info_present_flag
(defvar *total-matches* nil) ; TotalMatches
(defvar *trailing-one-bit* nil) ; trailing_one_bit
(defvar *trailing-zero-bit* nil) ; trailing_zero_bit
(defvar *transfer-characteristics* nil) ; transfer_characteristics
(defvar *twelve-bit* nil) ; twelve_bit
(defvar *tx-depth* nil) ; tx_depth
(defvar *tx-mode* nil) ; TxMode
(defvar *tx-mode-select* nil) ; tx_mode_select
(defvar *tx-size* nil) ; TxSize
(defvar *tx-sizes* nil) ; TxSizes
(defvar *tx-type* nil) ; TxType
(defvar *tx-types* nil) ; TxTypes
(defvar *txfm-split* nil) ; txfm_split
(defvar *uni-comp-ref* nil) ; uni_comp_ref
(defvar *uni-comp-ref-p1* nil) ; uni_comp_ref_p1
(defvar *uni-comp-ref-p2* nil) ; uni_comp_ref_p2
(defvar *uniform-tile-spacing-flag* nil) ; uniform_tile_spacing_flag
(defvar *update-grain* nil) ; update_grain
(defvar *update-mode-delta* nil) ; update_mode_delta
(defvar *update-ref-delta* nil) ; update_ref_delta
(defvar *upscaled-cdef-frame* nil) ; UpscaledCdefFrame
(defvar *upscaled-curr-frame* nil) ; UpscaledCurrFrame
(defvar *upscaled-width* nil) ; UpscaledWidth
(defvar *use-128x128-superblock* nil) ; use_128x128_superblock
(defvar *use-filter-intra* nil) ; use_filter_intra
(defvar *use-intrabc* nil) ; use_intrabc
(defvar *use-obmc* nil) ; use_obmc
(defvar *use-palette-color-cache-u* nil) ; use_palette_color_cache_u
(defvar *use-palette-color-cache-y* nil) ; use_palette_color_cache_y
(defvar *use-ref-frame-mvs* nil) ; use_ref_frame_mvs
(defvar *use-sgrproj* nil) ; use_sgrproj
(defvar *use-superres* nil) ; use_superres
(defvar *use-wiener* nil) ; use_wiener
(defvar *uses-lr* nil) ; UsesLr
(defvar *using-qmatrix* nil) ; using_qmatrix
(defvar *uv-mode* nil) ; UVMode uv_mode
(defvar *uv-modes* nil) ; UVModes
(defvar *wedge-index* nil) ; wedge_index
(defvar *wedge-interintra* nil) ; wedge_interintra
(defvar *wedge-masks* nil) ; WedgeMasks
(defvar *wedge-sign* nil) ; wedge_sign
(defvar *weight-stack* nil) ; WeightStack
(defvar *white-point-chromaticity-x* nil) ; white_point_chromaticity_x
(defvar *white-point-chromaticity-y* nil) ; white_point_chromaticity_y
(defvar *width-in-sbs-minus-1* nil) ; width_in_sbs_minus_1
(defvar *y-mode* nil) ; YMode y_mode
(defvar *y-modes* nil) ; YModes
(defvar *zero-bit* nil) ; zero_bit
(defvar *zero-mv* nil) ; zero_mv
(defvar *zero-mv-context* nil) ; ZeroMvContext

(defparameter +av1-state-variables+
  '(*above-dc-context*
    *above-intra*
    *above-level-context*
    *above-ref-frame*
    *above-row*
    *above-seg-pred-context*
    *above-single*
    *additional-frame-id-length-minus-1*
    *all-lossless*
    *all-zero*
    *allow-high-precision-mv*
    *allow-intrabc*
    *allow-screen-content-tools*
    *allow-warped-motion*
    *anchor-frame-idx*
    *anchor-frames*
    *anchor-tile-col*
    *anchor-tile-row*
    *angle-delta-uv*
    *angle-delta-y*
    *apply-grain*
    *ar-coeff-lag*
    *ar-coeff-shift-minus-6*
    *ar-coeffs-cb-plus-128*
    *ar-coeffs-cr-plus-128*
    *ar-coeffs-y-plus-128*
    *avail-l*
    *avail-l-chroma*
    *avail-u*
    *avail-u-chroma*
    *base-q-idx*
    *bck-weight*
    *bit-depth*
    *block-decoded*
    *buffer-delay-length-minus-1*
    *buffer-removal-time*
    *buffer-removal-time-length-minus-1*
    *buffer-removal-time-present-flag*
    *bx*
    *by*
    *cand-list*
    *cb-grain*
    *cb-luma-mult*
    *cb-mult*
    *cb-offset*
    *cdef-available*
    *cdef-bits*
    *cdef-damping*
    *cdef-damping-minus-3*
    *cdef-frame*
    *cdef-idx*
    *cdef-uv-pri-strength*
    *cdef-uv-sec-strength*
    *cdef-y-pri-strength*
    *cdef-y-sec-strength*
    *cfl-alpha-signs*
    *cfl-alpha-u*
    *cfl-alpha-v*
    *chroma-sample-position*
    *chroma-scaling-from-luma*
    *clip-to-restricted-range*
    *close-matches*
    *cnt-dropped-flag*
    *coded-denom*
    *coded-lossless*
    *coded-tile-data*
    *coeff-base*
    *coeff-base-eob*
    *coeff-br*
    *color-context-hash*
    *color-description-present-flag*
    *color-index-map-uv*
    *color-index-map-y*
    *color-map-uv*
    *color-map-y*
    *color-order*
    *color-primaries*
    *color-range*
    *comp-bwdref*
    *comp-bwdref-p1*
    *comp-group-idx*
    *comp-group-idxs*
    *comp-mode*
    *comp-ref*
    *comp-ref-p1*
    *comp-ref-p2*
    *comp-ref-type*
    *compound-idx*
    *compound-idxs*
    *compound-mode*
    *compound-type*
    *context-update-tile-id*
    *counting-type*
    *cr-grain*
    *cr-luma-mult*
    *cr-mult*
    *cr-offset*
    *curr-frame*
    *current-frame-id*
    *current-q-index*
    *dc-sign*
    *dec-ct*
    *decoder-buffer-delay*
    *decoder-model-info-present-flag*
    *decoder-model-present-for-this-op*
    *delta-coded*
    *delta-encode-palette-colors-v*
    *delta-frame-id*
    *delta-frame-id-length-minus-2*
    *delta-frame-id-minus-1*
    *delta-l-fs*
    *delta-lf*
    *delta-lf-abs*
    *delta-lf-abs-bits*
    *delta-lf-multi*
    *delta-lf-present*
    *delta-lf-rem-bits*
    *delta-lf-res*
    *delta-lf-sign-bit*
    *delta-q*
    *delta-q-abs*
    *delta-q-abs-bits*
    *delta-q-present*
    *delta-q-rem-bits*
    *delta-q-res*
    *delta-q-sign-bit*
    *delta-qu-ac*
    *delta-qu-dc*
    *delta-qv-ac*
    *delta-qv-dc*
    *delta-qy-dc*
    *dequant*
    *diff-uv-delta*
    *disable-cdf-update*
    *disable-frame-end-update-cdf*
    *discontinuity-flag*
    *disp-ct*
    *display-frame-id*
    *drl-ctx-stack*
    *drl-mode*
    *enable-cdef*
    *enable-dual-filter*
    *enable-filter-intra*
    *enable-interintra-compound*
    *enable-intra-edge-filter*
    *enable-jnt-comp*
    *enable-masked-compound*
    *enable-order-hint*
    *enable-ref-frame-mvs*
    *enable-restoration*
    *enable-superres*
    *enable-warped-motion*
    *encoder-buffer-delay*
    *eob-extra*
    *eob-extra-bit*
    *eob-pt-1024*
    *eob-pt-128*
    *eob-pt-16*
    *eob-pt-256*
    *eob-pt-32*
    *eob-pt-512*
    *eob-pt-64*
    *equal-picture-interval*
    *error-resilient-mode*
    *extension-header-reserved-3bits*
    *feature-data*
    *feature-enabled*
    *feature-value*
    *film-grain-params-present*
    *film-grain-params-ref-idx*
    *filter-intra-mode*
    *force-integer-mv*
    *found-match*
    *found-ref*
    *frame-height*
    *frame-height-bits-minus-1*
    *frame-height-minus-1*
    *frame-id-numbers-present-flag*
    *frame-is-intra*
    *frame-presentation-time*
    *frame-presentation-time-length-minus-1*
    *frame-refs-short-signaling*
    *frame-restoration-type*
    *frame-size-override-flag*
    *frame-store*
    *frame-to-show-map-idx*
    *frame-type*
    *frame-width*
    *frame-width-bits-minus-1*
    *frame-width-minus-1*
    *full-timestamp-flag*
    *fwd-weight*
    *global-mvs*
    *gm-params*
    *gm-type*
    *gold-frame-idx*
    *golomb-data-bit*
    *golomb-length-bit*
    *grain-center*
    *grain-max*
    *grain-min*
    *grain-scale-shift*
    *grain-scaling-minus-8*
    *grain-seed*
    *has-chroma*
    *has-palette-uv*
    *has-palette-y*
    *height-in-sbs-minus-1*
    *high-bitdepth*
    *hours-flag*
    *hours-value*
    *increment-tile-cols-log2*
    *increment-tile-rows-log2*
    *initial-display-delay-minus-1*
    *initial-display-delay-present-flag*
    *initial-display-delay-present-for-this-op*
    *inter-post-round*
    *inter-round0*
    *inter-round1*
    *inter-tx-sizes*
    *inter-tx-type*
    *interintra*
    *interintra-mode*
    *interp-filter*
    *interp-filters*
    *interpolation-filter*
    *intra-frame-y-mode*
    *intra-tx-type*
    *is-filter-switchable*
    *is-global*
    *is-inter*
    *is-inter-intra*
    *is-inters*
    *is-motion-mode-switchable*
    *is-rot-zoom*
    *is-translation*
    *itu-t-t35-country-code*
    *itu-t-t35-country-code-extension-byte*
    *itu-t-t35-payload-bytes*
    *last-active-seg-id*
    *last-frame-idx*
    *left-col*
    *left-dc-context*
    *left-intra*
    *left-level-context*
    *left-ref-frame*
    *left-seg-pred-context*
    *left-single*
    *local-valid*
    *local-warp-params*
    *loop-filter-delta-enabled*
    *loop-filter-delta-update*
    *loop-filter-level*
    *loop-filter-mode-deltas*
    *loop-filter-ref-deltas*
    *loop-filter-sharpness*
    *loop-restoration-size*
    *loopfilter-tx-sizes*
    *lossless*
    *lossless-array*
    *low-delay-mode-flag*
    *lr-frame*
    *lr-sgr-set*
    *lr-sgr-xqd*
    *lr-type*
    *lr-unit-extra-shift*
    *lr-unit-shift*
    *lr-uv-shift*
    *lr-wiener*
    *luma-grain*
    *luminance-max*
    *luminance-min*
    *mask*
    *mask-type*
    *master-mask*
    *matrix-coefficients*
    *max-cll*
    *max-fall*
    *max-frame-height-minus-1*
    *max-frame-width-minus-1*
    *max-luma-h*
    *max-luma-w*
    *metadata-type*
    *mf-mvs*
    *mf-ref-frames*
    *mi-col*
    *mi-col-end*
    *mi-col-start*
    *mi-col-starts*
    *mi-cols*
    *mi-row*
    *mi-row-end*
    *mi-row-start*
    *mi-row-starts*
    *mi-rows*
    *mi-size*
    *mi-sizes*
    *minutes-flag*
    *minutes-value*
    *mono-chrome*
    *motion-field-mvs*
    *motion-mode*
    *mv*
    *mv-bit*
    *mv-class*
    *mv-class0-bit*
    *mv-class0-fr*
    *mv-class0-hp*
    *mv-ctx*
    *mv-fr*
    *mv-hp*
    *mv-joint*
    *mv-sign*
    *mvs*
    *n-frames*
    *new-mv*
    *new-mv-context*
    *new-mv-count*
    *num-cb-points*
    *num-cr-points*
    *num-mv-found*
    *num-planes*
    *num-samples*
    *num-samples-scanned*
    *num-ticks-per-picture-minus-1*
    *num-tiles*
    *num-units-in-decoding-tick*
    *num-units-in-display-tick*
    *num-y-points*
    *obu-extension-flag*
    *obu-forbidden-bit*
    *obu-has-size-field*
    *obu-padding-byte*
    *obu-reserved-1bit*
    *obu-size*
    *obu-type*
    *operating-point-idc*
    *operating-points-cnt-minus-1*
    *order-hint*
    *order-hint-bits*
    *order-hint-bits-minus-1*
    *order-hints*
    *out-u*
    *out-v*
    *out-y*
    *output-frame-height-in-tiles-minus-1*
    *output-frame-u*
    *output-frame-v*
    *output-frame-width-in-tiles-minus-1*
    *output-frame-y*
    *overlap-flag*
    *palette-cache*
    *palette-color-idx-uv*
    *palette-color-idx-y*
    *palette-colors*
    *palette-colors-u*
    *palette-colors-v*
    *palette-colors-y*
    *palette-delta-sign-bit-v*
    *palette-delta-u*
    *palette-delta-v*
    *palette-delta-y*
    *palette-num-extra-bits-u*
    *palette-num-extra-bits-v*
    *palette-num-extra-bits-y*
    *palette-size-uv*
    *palette-size-uv-minus-2*
    *palette-size-y*
    *palette-size-y-minus-2*
    *palette-sizes*
    *partition*
    *plane-end-x*
    *plane-end-y*
    *plane-tx-type*
    *point-cb-scaling*
    *point-cb-value*
    *point-cr-scaling*
    *point-cr-value*
    *point-y-scaling*
    *point-y-value*
    *pos-x8*
    *pos-y8*
    *pred-mv*
    *prev-frame-id*
    *prev-gm-params*
    *prev-segment-ids*
    *primary-chromaticity-x*
    *primary-chromaticity-y*
    *primary-ref-frame*
    *qm-u*
    *qm-v*
    *qm-y*
    *quant*
    *random-register*
    *read-deltas*
    *reduced-still-picture-header*
    *reduced-tx-set*
    *ref-bit-depth*
    *ref-diff-count*
    *ref-diff-mvs*
    *ref-frame*
    *ref-frame-height*
    *ref-frame-id*
    *ref-frame-idx*
    *ref-frame-sign-bias*
    *ref-frame-type*
    *ref-frame-width*
    *ref-frames*
    *ref-id-count*
    *ref-id-mvs*
    *ref-lr-wiener*
    *ref-mi-cols*
    *ref-mi-rows*
    *ref-mv*
    *ref-mv-context*
    *ref-mv-idx*
    *ref-order-hint*
    *ref-render-height*
    *ref-render-width*
    *ref-sgr-xqd*
    *ref-stack-mv*
    *ref-subsampling-x*
    *ref-subsampling-y*
    *ref-upscaled-width*
    *ref-valid*
    *reference-select*
    *refresh-frame-flags*
    *render-and-frame-size-different*
    *render-height*
    *render-height-minus-1*
    *render-width*
    *render-width-minus-1*
    *residual*
    *restoration-type*
    *saved-gm-params*
    *saved-mvs*
    *saved-order-hints*
    *saved-ref-frames*
    *saved-segment-ids*
    *scalability-mode-idc*
    *scalability-structure-reserved-3bits*
    *scaling-lut*
    *scaling-shift*
    *seconds-flag*
    *seconds-value*
    *seen-frame-header*
    *seg-id-pre-skip*
    *seg-id-predicted*
    *seg-qm-level*
    *segment-id*
    *segment-ids*
    *segmentation-enabled*
    *segmentation-temporal-update*
    *segmentation-update-data*
    *segmentation-update-map*
    *separate-uv-delta-q*
    *seq-choose-integer-mv*
    *seq-choose-screen-content-tools*
    *seq-force-integer-mv*
    *seq-force-screen-content-tools*
    *seq-level-idx*
    *seq-profile*
    *seq-tier*
    *show-existing-frame*
    *show-frame*
    *showable-frame*
    *sign-bit*
    *single-ref-p1*
    *single-ref-p2*
    *single-ref-p3*
    *single-ref-p4*
    *single-ref-p5*
    *single-ref-p6*
    *skip*
    *skip-mode*
    *skip-mode-frame*
    *skip-mode-present*
    *skip-modes*
    *skips*
    *spatial-id*
    *spatial-layer-description-present-flag*
    *spatial-layer-dimensions-present-flag*
    *spatial-layer-max-height*
    *spatial-layer-max-width*
    *spatial-layer-ref-id*
    *spatial-layers-cnt-minus-1*
    *split-or-horz*
    *split-or-vert*
    *still-picture*
    *stripe-end-y*
    *stripe-start-y*
    *subexp-bits*
    *subexp-bools*
    *subexp-final-bits*
    *subexp-more-bits*
    *subexp-more-bools*
    *subexp-unif-bools*
    *subsampling-x*
    *subsampling-y*
    *superres-denom*
    *symbol-range*
    *symbol-value*
    *temporal-group-description-present-flag*
    *temporal-group-ref-cnt*
    *temporal-group-ref-pic-diff*
    *temporal-group-size*
    *temporal-group-spatial-switching-up-point-flag*
    *temporal-group-temporal-id*
    *temporal-group-temporal-switching-up-point-flag*
    *temporal-id*
    *tg-end*
    *tg-start*
    *tile-cols*
    *tile-cols-log2*
    *tile-count-minus-1*
    *tile-data-size-minus-1*
    *tile-height*
    *tile-num*
    *tile-rows*
    *tile-rows-log2*
    *tile-size-bytes*
    *tile-size-bytes-minus-1*
    *tile-size-minus-1*
    *tile-start-and-end-present-flag*
    *tile-width*
    *time-offset-length*
    *time-offset-value*
    *time-scale*
    *timing-info-present-flag*
    *total-matches*
    *trailing-one-bit*
    *trailing-zero-bit*
    *transfer-characteristics*
    *twelve-bit*
    *tx-depth*
    *tx-mode*
    *tx-mode-select*
    *tx-size*
    *tx-sizes*
    *tx-type*
    *tx-types*
    *txfm-split*
    *uni-comp-ref*
    *uni-comp-ref-p1*
    *uni-comp-ref-p2*
    *uniform-tile-spacing-flag*
    *update-grain*
    *update-mode-delta*
    *update-ref-delta*
    *upscaled-cdef-frame*
    *upscaled-curr-frame*
    *upscaled-width*
    *use-128x128-superblock*
    *use-filter-intra*
    *use-intrabc*
    *use-obmc*
    *use-palette-color-cache-u*
    *use-palette-color-cache-y*
    *use-ref-frame-mvs*
    *use-sgrproj*
    *use-superres*
    *use-wiener*
    *uses-lr*
    *using-qmatrix*
    *uv-mode*
    *uv-modes*
    *wedge-index*
    *wedge-interintra*
    *wedge-masks*
    *wedge-sign*
    *weight-stack*
    *white-point-chromaticity-x*
    *white-point-chromaticity-y*
    *width-in-sbs-minus-1*
    *y-mode*
    *y-modes*
    *zero-bit*
    *zero-mv*
    *zero-mv-context*)
  "Every variable above, for the decoder to save and restore.")
