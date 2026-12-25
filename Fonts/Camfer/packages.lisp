(defpackage #:camfer
    (:use #:common-lisp #:mf)
  (:export #:ascent #:descent #:width
	   #:font #:make-font
	   #:glyph #:make-glyph
	   #:has-character-p #:known-characters
	   #:find-glyph #:x-offset #:y-offset #:kerning #:mask
	   #:draw-text))
