(cl:in-package #:clim3-framebuffer)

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
    (let* ((pa *pixel-array*)
	   (hp *hpos*)
	   (vp *vpos*)
	   (pixel (aref pa vp hp))
	   (old-r (/ (logand 255 (ash pixel -16)) 255d0))
	   (old-g (/ (logand 255 (ash pixel -8)) 255d0))
	   (old-b (/ (logand 255 pixel) 255d0))
	   (new-r (+ (* r alpha) (* old-r (- 1d0 alpha))))
	   (new-g (+ (* g alpha) (* old-g (- 1d0 alpha))))
	   (new-b (+ (* b alpha) (* old-b (- 1d0 alpha))))
	   (new-pixel (+ (ash (round (* 255 new-r)) 16)
			 (ash (round (* 255 new-g)) 8)
			 (ash (round (* 255 new-b)) 0))))
      (setf (aref pa vp hp) new-pixel))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint the entire clipping region with an opaque color.

(defmethod clim3-ext:paint-opaque
    ((port framebuffer-port) color)
  (let* ((pa *pixel-array*)
	 (height (array-dimension pa 0))
	 (width (array-dimension pa 1))
	 (pixel (+ (ash (round (* 255 (clim3:red color))) 16)
		   (ash (round (* 255 (clim3:green color))) 8)
		   (ash (round (* 255 (clim3:blue color))) 0)))
	 (hstart *hstart*)
	 (hend *hend*)
	 (vstart *vstart*)
	 (vend *vend*))
    (declare (type (simple-array (unsigned-byte 32) (* *)) pa)
	     (type (unsigned-byte 32) pixel)
	     (type (integer 0) hstart hend vstart vend))
    (let ((v (make-array (* height width)
			 :element-type '(unsigned-byte 32)
			 :displaced-to pa)))
      (loop for vp from vstart below vend
	    do (fill v pixel
		     :start (+ (* vp width) hstart)
		     :end (+ (* vp width) hend))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint a mask.

;;; Return the value of an 8-bit color channel after painting COMPONENT
;;; with the opacity ALPHA on top of the value OLD.
(declaim (inline blend))
(defun blend (component alpha old)
  (declare (type (double-float 0d0 1d0) component alpha)
	   (type (unsigned-byte 8) old))
  (the (unsigned-byte 8)
       (values (round (* 255 (+ (* component alpha)
				(* (/ old 255d0) (- 1d0 alpha))))))))

;;; Glyphs have masks of double floats, and most of the time needed for
;;; painting a window is spent here.  The function is inline so that the
;;; compiler generates code for each of the types of masks that the
;;; caller distinguishes.
(declaim (inline paint-mask-pixels))
(defun paint-mask-pixels (pa mask color)
  (declare (type (simple-array (unsigned-byte 32) (* *)) pa))
  (let* ((r (coerce (clim3:red color) 'double-float))
	 (g (coerce (clim3:green color) 'double-float))
	 (b (coerce (clim3:blue color) 'double-float))
	 (opaque-pixel (logior (ash (round (* 255 (clim3:red color))) 16)
			       (ash (round (* 255 (clim3:green color))) 8)
			       (round (* 255 (clim3:blue color)))))
	 (hpos *hpos*)
	 (vpos *vpos*)
	 (hstart (max *hstart* hpos))
	 (vstart (max *vstart* vpos))
	 (hend (min *hend* (+ hpos (array-dimension mask 1))))
	 (vend (min *vend* (+ vpos (array-dimension mask 0)))))
    (declare (type (double-float 0d0 1d0) r g b)
	     (type (unsigned-byte 32) opaque-pixel hstart vstart)
	     (type (signed-byte 32) hpos vpos hend vend))
    (loop for vp of-type (signed-byte 33) from vstart below vend
	  do (loop for hp of-type (signed-byte 33) from hstart below hend
		   for alpha = (aref mask (- vp vpos) (- hp hpos))
		   do (cond ((< alpha 0.002)
			     nil)
			    ((> alpha 0.998)
			     (setf (aref pa vp hp) opaque-pixel))
			    (t
			     (let ((alpha (coerce alpha 'double-float))
				   (pixel (aref pa vp hp)))
			       (setf (aref pa vp hp)
				     (logior
				      (ash (blend r alpha (ldb (byte 8 16) pixel)) 16)
				      (ash (blend g alpha (ldb (byte 8 8) pixel)) 8)
				      (blend b alpha (ldb (byte 8 0) pixel)))))))))))

(defmethod clim3-ext:paint-mask
    ((port framebuffer-port) mask color)
  (if (typep mask '(simple-array double-float (* *)))
      (paint-mask-pixels *pixel-array* mask color)
      (paint-mask-pixels *pixel-array* mask color)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint an image, which is a two-dimensional array of pixels.  The
;;; upper-left corner of the image is at *hpos* *vpos*.

(defmethod clim3-ext:paint-image ((port framebuffer-port) pixels)
  (let ((hpos *hpos*)
	(vpos *vpos*)
	(height (array-dimension pixels 0))
	(width (array-dimension pixels 1)))
    (loop for vp from (max *vstart* vpos) below (min *vend* (+ vpos height))
	  do (loop for hp from (max *hstart* hpos) below (min *hend* (+ hpos width))
		   for pixel = (aref pixels (- vp vpos) (- hp hpos))
		   for color = (clim3:color pixel)
		   do (let ((*hpos* hp)
			    (*vpos* vp))
			(clim3-ext:paint-pixel port
					       (clim3:red color)
					       (clim3:green color)
					       (clim3:blue color)
					       (clim3:opacity pixel)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint a uniformly translucent area. 

;;; Return a vector that contains, for each possible value OLD of an
;;; 8-bit color channel, the value of that channel after painting
;;; COMPONENT with OPACITY on top of it.
(defun blending-table (component opacity)
  (let ((table (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (old 256 table)
      (setf (aref table old)
	    (round (* 255 (+ (* component opacity)
			     (* (/ old 255d0) (- 1d0 opacity)))))))))

(defmethod clim3-ext:paint-translucent
    ((port framebuffer-port) color opacity)
  (let ((r (blending-table (clim3:red color) opacity))
	(g (blending-table (clim3:green color) opacity))
	(b (blending-table (clim3:blue color) opacity))
	(pa *pixel-array*)
	(hstart (max *hstart* *hpos*))
	(vstart (max *vstart* *vpos*))
	(hend *hend*)
	(vend *vend*))
    (declare (type (simple-array (unsigned-byte 8) (256)) r g b)
	     (type (simple-array (unsigned-byte 32) (* *)) pa)
	     (type (unsigned-byte 32) hstart vstart hend vend))
    (loop for vpos of-type (unsigned-byte 32) from vstart below vend
	  do (loop for hpos of-type (unsigned-byte 32) from hstart below hend
		   for pixel of-type (unsigned-byte 32) = (aref pa vpos hpos)
		   do (setf (aref pa vpos hpos)
			    (logior (ash (aref r (ldb (byte 8 16) pixel)) 16)
				    (ash (aref g (ldb (byte 8 8) pixel)) 8)
				    (aref b (ldb (byte 8 0) pixel))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint text

(defun font-instance-paint-text (port text font color)
  (unless (zerop (length text))
    (let ((ascent (clim3-fonts:ascent font)))
      (flet ((y-pos (glyph)
               (+ ascent (clim3-fonts:glyph-y-offset glyph))))
        ;; paint the first character
        (let ((glyph (clim3-fonts:find-glyph font (char text 0))))
          (clim3:with-position (0 (y-pos glyph))
            (clim3-ext:paint-mask port (clim3-fonts:glyph-mask glyph) color)))
        (loop with x = 0
              for i from 1 below (length text)
              do (let* ((curr (char text i))
                        (prev (char text (1- i)))
                        (glyph (clim3-fonts:find-glyph font curr)))
                   ;; compute the new x position
                   (incf x (+ (clim3-fonts:glyph-width font prev)
                              (clim3-fonts:glyph-space font prev curr)))
                   (clim3:with-position (x (y-pos glyph))
                     (clim3-ext:paint-mask port (clim3-fonts:glyph-mask glyph) color))))))))

(defmethod clim3-ext:paint-text
    ((port framebuffer-port) text text-style color)
  (font-instance-paint-text
   port text (clim3-fonts:text-style-to-font text-style) color))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint trapezoids.

(defmethod clim3-ext:paint-trapezoids
    ((port framebuffer-port) trapezoids color)
  (multiple-value-bind (opacities min-x min-y)
      (clim3-rendering:render-trapezoids trapezoids)
    (clim3:with-position (min-x min-y)
      (clim3-ext:paint-mask port opacities color))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint path.

(defmethod clim3-ext:paint-paths
    ((port framebuffer-port) paths color stroke-width)
  (clim3-rendering:render-paths paths *pixel-array*
                                *hpos* *vpos*
                                *hstart* *vstart*
                                *hend* *vend*
                                stroke-width color))
