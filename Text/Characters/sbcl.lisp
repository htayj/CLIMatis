(cl:in-package #:clim3-characters)

(declaim (inline general-category line-break-class east-asian-width
		 default-ignorable-p combining-class
		 bidi-class mirrored-p bidi-mirroring-glyph))

(defun bidi-class (char)
  (sb-unicode:bidi-class char))

(defun mirrored-p (char)
  (sb-unicode:mirrored-p char))

(defun bidi-mirroring-glyph (char)
  (sb-unicode:bidi-mirroring-glyph char))

(defun general-category (char)
  (sb-unicode:general-category char))

(defun line-break-class (char)
  (sb-unicode:line-break-class char))

(defun east-asian-width (char)
  (sb-unicode:east-asian-width char))

(defun default-ignorable-p (char)
  (sb-unicode:default-ignorable-p char))

(defun combining-class (char)
  (sb-unicode:combining-class char))

(defun normalized-pair (char mark)
  (sb-unicode:normalize-string (coerce (list char mark) 'string) :nfc))
