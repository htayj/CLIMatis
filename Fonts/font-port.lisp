(cl:in-package #:clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts.  All these ports have the same font families.

(defmethod clim3-ext:text-style-font ((port clim3-port:clipping-port) text-style)
  (text-style-to-font text-style))

(defmethod clim3-ext:register-font-family
    ((port clim3-port:clipping-port) name &key files generic)
  (register-font-family name :files files :generic generic))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text dimensions.

(defmethod clim3:text-style-ascent ((port clim3-port:clipping-port) text-style)
  (ascent (clim3-ext:text-style-font port text-style)))

(defmethod clim3:text-style-descent ((port clim3-port:clipping-port) text-style)
  (descent (clim3-ext:text-style-font port text-style)))

(defmethod clim3:text-positions ((port clim3-port:clipping-port) text-style string)
  (text-positions
   (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-ink-extents ((port clim3-port:clipping-port) text-style string)
  (text-ink-extents
   (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-width ((port clim3-port:clipping-port) text-style string)
  (text-width (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-prefix-length
    ((port clim3-port:clipping-port) text-style string width)
  (text-prefix-length
   (clim3-ext:text-style-font port text-style) string width))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint text

(defun font-instance-paint-text (port text font ink)
  (let ((ascent (ascent font)))
    (map-over-glyphs
     (lambda (glyph origin pen)
       (declare (ignore pen))
       (clim3:with-position ((+ origin (glyph-x-offset glyph))
			     (+ ascent (glyph-y-offset glyph)))
	 (clim3-ext:paint-mask port (glyph-mask glyph) ink)))
     font text)))

(defmethod clim3-ext:paint-text
    ((port clim3-port:clipping-port) text text-style ink)
  (font-instance-paint-text
   port text (clim3-ext:text-style-font port text-style) ink))
