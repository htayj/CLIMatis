(defpackage #:clim3-truetype
  (:use #:common-lisp)
  (:export
   #:ascender
   #:descender
   #:font-instance
   #:glyph-instance
   #:instantiate-font
   #:find-glyph-instance
   #:x-offset
   #:y-offset
   #:kerning
   #:advance-width
   #:mask
   #:ink-bounds
   #:font-loader
   #:pixel-size
   #:+points-per-inch+
   #:*screen-resolution*
   ))

