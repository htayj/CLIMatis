(defpackage #:clim3-fonts
  (:use #:common-lisp)
  (:export #:text-style-to-font
           #:ascent
           #:descent
           #:find-glyph
           #:glyph-advance
           #:kerning
           #:glyph-x-offset
           #:glyph-y-offset
           #:glyph-mask
           #:map-over-glyphs
           #:text-positions
           #:text-width
           #:text-ink-extents
           #:text-prefix-length
           #:glyphs-string))
