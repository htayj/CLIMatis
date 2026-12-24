(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Composing an ink over pixels.

(deftype unit () '(double-float 0d0 1d0))

(deftype pixel-array () '(simple-array (unsigned-byte 32) (* *)))

;;; Return the value of a pixel with the given components.
(declaim (inline pack))
(defun pack (r g b)
  (declare (type unit r g b))
  (logior (ash (round (* 255 r)) 16)
	  (ash (round (* 255 g)) 8)
	  (round (* 255 b))))

;;; Return the value of a pixel with the value OLD after a color with
;;; the given components and the opacity ALPHA has been painted on it.
(declaim (inline blend))
(defun blend (old r g b alpha)
  (declare (type (unsigned-byte 32) old)
	   (type unit r g b alpha))
  (flet ((channel (new position)
	   (declare (type unit new))
	   (+ (* new alpha)
	      (* (/ (ldb (byte 8 position) old) 255d0) (- 1d0 alpha)))))
    (declare (inline channel))
    (flet ((unit (x)
	     (declare (type double-float x))
	     (max 0d0 (min 1d0 x))))
      (declare (inline unit))
      (pack (unit (channel r 16)) (unit (channel g 8)) (unit (channel b 0))))))

;;; An opacity that is almost 0 or 1 is taken to be 0 or 1.
(defparameter *invisible* 0.002d0)

(defparameter *solid* 0.998d0)

(defmacro with-ink ((r g b alpha) ink &body body)
  `(destructuring-bind (,r ,g ,b ,alpha) (clim3-color:ink-components ,ink)
     (declare (type unit ,r ,g ,b ,alpha))
     ,@body))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint a single pixel.

;;; Paint a pixel at *hpos* *vpos* provided that that
;;; pixel is in the clipping region.
(defmethod clim3-ext:paint-pixel
    ((port framebuffer-port) r g b alpha)
  (when (and (>= *hpos* *hstart*)
	     (>= *vpos* *vstart*)
	     (< *hpos* *hend*)
	     (< *vpos* *vend*))
    (setf (aref *pixel-array* *vpos* *hpos*)
	  (blend (aref *pixel-array* *vpos* *hpos*)
		 (coerce r 'double-float) (coerce g 'double-float)
		 (coerce b 'double-float) (coerce alpha 'double-float)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint the entire clipping region.

;;; Return a vector that contains, for each possible value OLD of an
;;; 8-bit color channel, the value of that channel after painting
;;; COMPONENT with OPACITY on top of it.
(defun blending-table (component opacity)
  (let ((table (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (old 256 table)
      (setf (aref table old)
	    (round (* 255 (+ (* component opacity)
			     (* (/ old 255d0) (- 1d0 opacity)))))))))

(defun fill-clipping-region (pa value hstart vstart hend vend)
  (declare (type pixel-array pa)
	   (type (unsigned-byte 32) value hstart vstart hend vend))
  (let ((width (array-dimension pa 1))
	(vector (sb-ext:array-storage-vector pa)))
    (loop for vpos from vstart below vend
	  do (fill vector value :start (+ (* vpos width) hstart)
				:end (+ (* vpos width) hend)))))

(defun blend-clipping-region (pa r g b hstart vstart hend vend)
  (declare (type (simple-array (unsigned-byte 8) (256)) r g b)
	   (type pixel-array pa)
	   (type (unsigned-byte 32) hstart vstart hend vend))
  (loop for vpos of-type (unsigned-byte 32) from vstart below vend
	do (loop for hpos of-type (unsigned-byte 32) from hstart below hend
		 for pixel of-type (unsigned-byte 32) = (aref pa vpos hpos)
		 do (setf (aref pa vpos hpos)
			  (logior (ash (aref r (ldb (byte 8 16) pixel)) 16)
				  (ash (aref g (ldb (byte 8 8) pixel)) 8)
				  (aref b (ldb (byte 8 0) pixel)))))))

(defmethod clim3-ext:paint-rectangle ((port framebuffer-port) ink)
  (with-ink (r g b opacity) ink
    (cond ((= opacity 1d0)
	   (fill-clipping-region *pixel-array* (clim3-color:ink-rgb ink)
				 *hstart* *vstart* *hend* *vend*))
	  ((plusp opacity)
	   (blend-clipping-region *pixel-array*
				  (blending-table r opacity)
				  (blending-table g opacity)
				  (blending-table b opacity)
				  *hstart* *vstart* *hend* *vend*)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint a mask.

(defmethod clim3-ext:paint-mask ((port framebuffer-port) mask ink)
  (with-ink (r g b opacity) ink
    (let ((height (array-dimension mask 0))
	  (width (array-dimension mask 1))
	  (solid (clim3-color:ink-rgb ink))
	  (hpos *hpos*)
	  (vpos *vpos*)
	  (pa *pixel-array*))
      (declare (type pixel-array pa))
      (loop for vp from (max *vstart* vpos) below (min *vend* (+ vpos height))
	    do (loop for hp from (max *hstart* hpos)
		       below (min *hend* (+ hpos width))
		     for alpha = (* opacity (coerce (aref mask (- vp vpos)
							  (- hp hpos))
						    'double-float))
		     do (cond ((> alpha *solid*)
			       (setf (aref pa vp hp) solid))
			      ((>= alpha *invisible*)
			       (setf (aref pa vp hp)
				     (blend (aref pa vp hp) r g b alpha)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint an image, which is a two-dimensional array of pixels.  The
;;; upper-left corner of the image is at *hpos* *vpos*.

;;; Return the value of a pixel with the value OLD after the element ARGB
;;; of an image has been painted on it.
(declaim (inline blend-argb))
(defun blend-argb (old argb)
  (declare (type (unsigned-byte 32) old argb))
  (let* ((alpha (ldb (byte 8 24) argb))
	 (rest (- 255 alpha)))
    (flet ((channel (position)
	     (ash (floor (+ (* alpha (ldb (byte 8 position) argb))
			    (* rest (ldb (byte 8 position) old))
			    127)
			 255)
		  position)))
      (declare (inline channel))
      (cond ((= alpha 255) (ldb (byte 24 0) argb))
	    ((= alpha 0) old)
	    (t (logior (channel 16) (channel 8) (channel 0)))))))

(defun blend-image (pa pixels hpos vpos hstart vstart hend vend)
  (declare (type pixel-array pa pixels)
	   (type fixnum hpos vpos)
	   (type (unsigned-byte 32) hstart vstart hend vend))
  (loop for vp of-type (unsigned-byte 32) from vstart below vend
	do (loop for hp of-type (unsigned-byte 32) from hstart below hend
		 do (setf (aref pa vp hp)
			  (blend-argb (aref pa vp hp)
				      (aref pixels (- vp vpos) (- hp hpos)))))))

(defmethod clim3-ext:paint-image ((port framebuffer-port) pixels)
  (let ((hstart (max *hstart* *hpos*))
	(vstart (max *vstart* *vpos*))
	(hend (min *hend* (+ *hpos* (array-dimension pixels 1))))
	(vend (min *vend* (+ *vpos* (array-dimension pixels 0)))))
    (when (and (< hstart hend) (< vstart vend))
      (blend-image *pixel-array* pixels *hpos* *vpos*
		   hstart vstart hend vend))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint text

(defun font-instance-paint-text (port text font ink)
  (unless (zerop (length text))
    (let ((ascent (clim3-fonts:ascent font)))
      (flet ((y-pos (glyph)
               (+ ascent (clim3-fonts:glyph-y-offset glyph))))
        ;; paint the first character
        (let ((glyph (clim3-fonts:find-glyph font (char text 0))))
          (clim3:with-position (0 (y-pos glyph))
            (clim3-ext:paint-mask port (clim3-fonts:glyph-mask glyph) ink)))
        (loop with x = 0
              for i from 1 below (length text)
              do (let* ((curr (char text i))
                        (prev (char text (1- i)))
                        (glyph (clim3-fonts:find-glyph font curr)))
                   ;; compute the new x position
                   (incf x (+ (clim3-fonts:glyph-width font prev)
                              (clim3-fonts:glyph-space font prev curr)))
                   (clim3:with-position (x (y-pos glyph))
                     (clim3-ext:paint-mask port (clim3-fonts:glyph-mask glyph) ink))))))))

(defmethod clim3-ext:paint-text
    ((port framebuffer-port) text text-style ink)
  (font-instance-paint-text
   port text (clim3-fonts:text-style-to-font text-style) ink))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint the inside of an outline.

;;; Paint one row of pixels, using the opacities that are in the vector
;;; COVERAGE.  Element 0 of that vector corresponds to the position
;;; ORIGIN.
(defun paint-coverage (pa vpos coverage origin start end solid
		       r g b opacity)
  (declare (type pixel-array pa)
	   (type (simple-array double-float (*)) coverage)
	   (type (unsigned-byte 32) vpos start end solid)
	   (type fixnum origin)
	   (type unit r g b opacity))
  (loop with solid-limit of-type double-float = *solid*
	with invisible-limit of-type double-float = *invisible*
	for hpos of-type (unsigned-byte 32) from start below end
	for alpha of-type unit = (* opacity
				    (the unit (aref coverage (- hpos origin))))
	do (cond ((> alpha solid-limit)
		  (setf (aref pa vpos hpos) solid))
		 ((>= alpha invisible-limit)
		  (setf (aref pa vpos hpos)
			(blend (aref pa vpos hpos) r g b alpha))))))

(defun paint-outline (outline ink rule)
  (let ((pa *pixel-array*)
	(hpos *hpos*)
	(vpos *vpos*)
	(origin *hstart*)
	(solid (clim3-color:ink-rgb ink)))
    (with-ink (r g b opacity) ink
      (clim3-rendering:map-coverage
       (lambda (row coverage start end)
	 (paint-coverage pa (+ row vpos) coverage origin
			 (+ start hpos) (+ end hpos) solid
			 r g b opacity))
       outline
       (- origin hpos) (- *vstart* vpos) (- *hend* hpos) (- *vend* vpos)
       :rule rule))))

(defmethod clim3-ext:paint-trapezoids
    ((port framebuffer-port) trapezoids ink)
  (paint-outline (clim3-rendering:trapezoids-outline trapezoids)
		 ink :nonzero))

(defmethod clim3-ext:paint-polygons
    ((port framebuffer-port) polygons ink)
  (paint-outline (clim3-rendering:polygons-outline polygons)
		 ink :even-odd))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint path.

(defmethod clim3-ext:paint-paths
    ((port framebuffer-port) paths ink stroke-width)
  (paint-outline (clim3-rendering:strokes-outline paths stroke-width)
		 ink :nonzero))
