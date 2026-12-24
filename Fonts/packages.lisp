(defpackage #:clim3-fonts
  (:use #:common-lisp)
  (:export #:text-style-to-font
           #:register-font-family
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
           #:font-metrics
           #:metrics-ascent
           #:metrics-depth
           #:space-width
           #:next-space-width
           #:character-metrics
           #:character-metrics-at
           #:space-between
           #:foreign-p
           #:has-character-p
           #:word-metrics
           #:word-lead
           #:word-width
           #:word-trail
           #:word-left-overhang
           #:word-right-overhang
           #:glyphs-string))
