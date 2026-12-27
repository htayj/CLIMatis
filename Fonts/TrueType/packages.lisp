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
   #:glyph
   #:hshift
   #:vshift
   #:shifted-glyph
   #:composed
   #:has-character-p
   #:known-characters
   #:relative-extent
   #:foreign-glyph-instance
   #:instantiate-foreign-glyph
   #:font
   #:index
   #:outline
   #:kerned-p
   #:kerning
   #:advance-width
   #:mask
   #:ink-bounds
   #:font-loader
   #:postscript-name
   #:pixel-size
   #:+points-per-inch+
   #:*screen-resolution*
   ))

