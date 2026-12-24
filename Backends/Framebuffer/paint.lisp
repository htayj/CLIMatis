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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint with a tile.

;;; Call COVERAGE with each position in the given part of the pixel array,
;;; and paint the pixel that TILE has there with the opacity that is
;;; returned.
(declaim (inline paint-tile))
(defun paint-tile (pa tile coverage hstart vstart hend vend)
  (declare (type pixel-array pa)
	   (type fixnum hstart vstart hend vend))
  (let* ((pixels (clim3:pixels tile))
	 (height (array-dimension pixels 0))
	 (width (array-dimension pixels 1))
	 (left (mod (- hstart *zone-hpos* (clim3-color:tile-hpos tile)) width))
	 (top (+ *zone-vpos* (clim3-color:tile-vpos tile)))
	 (solid-limit *solid*)
	 (invisible-limit *invisible*))
    (declare (type pixel-array pixels)
	     (type fixnum height width left top)
	     (type double-float solid-limit invisible-limit))
    (loop for vp of-type fixnum from vstart below vend
	  for row of-type fixnum = (mod (- vp top) height)
	  do (loop with column of-type fixnum = left
		   for hp of-type fixnum from hstart below hend
		   for alpha of-type unit = (funcall coverage vp hp)
		   for argb = (aref pixels row column)
		   do (cond ((< alpha invisible-limit)
			     nil)
			    ((> alpha solid-limit)
			     (setf (aref pa vp hp)
				   (blend-argb (aref pa vp hp) argb)))
			    (t
			     (flet ((component (position)
				      (/ (ldb (byte 8 position) argb) 255d0)))
			       (declare (inline component))
			       (setf (aref pa vp hp)
				     (blend (aref pa vp hp)
					    (component 16) (component 8)
					    (component 0)
					    (* alpha (component 24)))))))
		      (incf column)
		      (when (= column width)
			(setf column 0))))))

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

(defmethod clim3-ext:paint-rectangle
    ((port framebuffer-port) (ink clim3:tile))
  (paint-tile *pixel-array* ink
	      (lambda (vpos hpos) (declare (ignore vpos hpos)) 1d0)
	      *hstart* *vstart* *hend* *vend*))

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

;;; Glyphs have masks of double floats, and most of the time needed for
;;; painting a window is spent here.  The function is inline so that the
;;; compiler generates code for each of the types of masks that the
;;; caller distinguishes.
(declaim (inline mask-opacity))
(defun mask-opacity (mask row column)
  ;; Where the strokes of a Camfer glyph overlap, the mask has values
  ;; greater than 1.
  (max 0d0 (min 1d0 (coerce (aref mask row column) 'double-float))))

(declaim (inline paint-mask-pixels))
(defun paint-mask-pixels (pa mask ink)
  (declare (type pixel-array pa))
  (with-ink (r g b opacity) ink
    (let* ((solid (clim3-color:ink-rgb ink))
	   (solid-limit *solid*)
	   (invisible-limit *invisible*)
	   (hpos *hpos*)
	   (vpos *vpos*)
	   (hstart (max *hstart* hpos))
	   (vstart (max *vstart* vpos))
	   (hend (min *hend* (+ hpos (array-dimension mask 1))))
	   (vend (min *vend* (+ vpos (array-dimension mask 0)))))
      (declare (type (unsigned-byte 32) solid hstart vstart)
	       (type double-float solid-limit invisible-limit)
	       (type (signed-byte 32) hpos vpos hend vend))
      (loop for vp of-type (signed-byte 33) from vstart below vend
	    do (loop for hp of-type (signed-byte 33) from hstart below hend
		     for alpha of-type unit
		       = (* opacity
			    (mask-opacity mask (- vp vpos) (- hp hpos)))
		     do (cond ((< alpha invisible-limit)
			       nil)
			      ((> alpha solid-limit)
			       (setf (aref pa vp hp) solid))
			      (t
			       (setf (aref pa vp hp)
				     (blend (aref pa vp hp) r g b alpha)))))))))

(defmethod clim3-ext:paint-mask
    ((port framebuffer-port) mask (ink clim3:tile))
  (let ((hpos *hpos*)
	(vpos *vpos*))
    (paint-tile *pixel-array* ink
		(lambda (vp hp) (mask-opacity mask (- vp vpos) (- hp hpos)))
		(max *hstart* hpos) (max *vstart* vpos)
		(min *hend* (+ hpos (array-dimension mask 1)))
		(min *vend* (+ vpos (array-dimension mask 0))))))

(defmethod clim3-ext:paint-mask ((port framebuffer-port) mask ink)
  (if (typep mask '(simple-array double-float (* *)))
      (paint-mask-pixels *pixel-array* mask ink)
      (paint-mask-pixels *pixel-array* mask ink)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint an image, which is a two-dimensional array of pixels.  The
;;; upper-left corner of the image is at *hpos* *vpos*.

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
  (let ((ascent (clim3-fonts:ascent font)))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph origin pen)
       (declare (ignore pen))
       (clim3:with-position ((+ origin (clim3-fonts:glyph-x-offset glyph))
			     (+ ascent (clim3-fonts:glyph-y-offset glyph)))
	 (clim3-ext:paint-mask port (clim3-fonts:glyph-mask glyph) ink)))
     font text)))

(defmethod clim3-ext:paint-text
    ((port framebuffer-port) text text-style ink)
  (font-instance-paint-text
   port text (clim3-ext:text-style-font port text-style) ink))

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

;;; Return a function that paints a part of one row of pixels.  Its
;;; arguments are those that PAINT-COVERAGE has in the same places.
(defun coverage-painter (pa ink)
  (if (typep ink 'clim3:tile)
      (lambda (vpos coverage origin start end)
	(declare (type (simple-array double-float (*)) coverage)
		 (type fixnum vpos origin start end))
	(paint-tile pa ink
		    (lambda (vp hp)
		      (declare (ignore vp) (type fixnum hp))
		      (aref coverage (- hp origin)))
		    start vpos end (1+ vpos)))
      (let ((solid (clim3-color:ink-rgb ink)))
	(with-ink (r g b opacity) ink
	  (lambda (vpos coverage origin start end)
	    (paint-coverage pa vpos coverage origin start end solid
			    r g b opacity))))))

(defun paint-outline (outline ink rule)
  (let ((painter (coverage-painter *pixel-array* ink))
	(hpos *hpos*)
	(vpos *vpos*)
	(origin *hstart*))
    (clim3-rendering:map-coverage
     (lambda (row coverage start end)
       (funcall painter (+ row vpos) coverage origin
		(+ start hpos) (+ end hpos)))
     outline
     (- origin hpos) (- *vstart* vpos) (- *hend* hpos) (- *vend* vpos)
     :rule rule)))

(defmethod clim3-ext:fill-path
    ((port framebuffer-port) path ink &key (rule :nonzero))
  (paint-outline (clim3-rendering:path-outline path) ink rule))

(defmethod clim3-ext:stroke-path
    ((port framebuffer-port) path ink line-style)
  (paint-outline
   (clim3-rendering:stroke-outline
    path line-style
    :alignment clim3-rendering:*line-alignment*
    :area (list (- *hstart* *hpos*) (- *vstart* *vpos*)
		(- *hend* *hpos*) (- *vend* *vpos*)))
   ink :nonzero))
