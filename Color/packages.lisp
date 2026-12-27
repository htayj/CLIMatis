(defpackage #:clim3-color
    (:use #:common-lisp)
  (:export
   #:make-pixel
   #:compose-over
   #:ink-components
   #:ink-rgb
   #:ink-appearance
   #:solid-ink-p
   #:even-ink-p
   #:solid-image-p
   #:tile-hpos
   #:tile-vpos
   #:image-array
   #:copy-image-array
   #:ensure-image-array
   #:scale-image-array
   #:image-key
   #:tile-part #:tile-period))
