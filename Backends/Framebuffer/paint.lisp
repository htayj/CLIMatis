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

(defmethod clim3-ext:paint-mask
    ((port framebuffer-port) mask color)
  (let ((width (array-dimension mask 1))
	(height (array-dimension mask 0))
	(r (clim3:red color))
	(g (clim3:green color))
	(b (clim3:blue color))
	(pa *pixel-array*))
    (flet ((do-pixel (vpos hpos row col)
	     (let  ((alpha (aref mask row col)))
	       (cond ((< alpha 0.002)
		      nil)
		     ((> alpha 0.998)
		      (setf (aref pa vpos hpos)
			    (+ (ash (round (* 255 r)) 16)
			       (ash (round (* 255 g)) 8)
			       (ash (round (* 255 b)) 0))))
		     (t
		      (let* ((pixel (aref pa vpos hpos))
			     (old-r (/ (logand 255 (ash pixel -16)) 255d0))
			     (old-g (/ (logand 255 (ash pixel -8)) 255d0))
			     (old-b (/ (logand 255 pixel) 255d0))
			     (new-r (+ (* r alpha) (* old-r (- 1d0 alpha))))
			     (new-g (+ (* g alpha) (* old-g (- 1d0 alpha))))
			     (new-b (+ (* b alpha) (* old-b (- 1d0 alpha))))
			     (new-pixel (+ (ash (round (* 255 new-r)) 16)
					   (ash (round (* 255 new-g)) 8)
					   (ash (round (* 255 new-b)) 0))))
			(setf (aref pa vpos hpos) new-pixel)))))))
      (loop for vpos from (max *vstart* *vpos*) below *vend*
	    for row from (max 0 (- *vstart* *vpos*)) below height
	    do (loop for hpos from (max *hstart* *hpos*) below *hend*
		     for col from (max 0 (- *hstart* *hpos*)) below width
		     do (do-pixel vpos hpos row col))))))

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
;;; Paint the inside of an outline.

;;; Compose the color with the components R, G, and B over one row of
;;; pixels, using the opacities that are in the vector COVERAGE.
;;; Element 0 of that vector corresponds to the position ORIGIN.
(defun paint-coverage (pa vpos coverage origin start end r g b)
  (declare (type (simple-array (unsigned-byte 32) (* *)) pa)
	   (type (simple-array double-float (*)) coverage)
	   (type (unsigned-byte 32) vpos start end)
	   (type fixnum origin)
	   (type (double-float 0d0 1d0) r g b))
  (let ((solid (logior (ash (round (* 255 r)) 16)
		       (ash (round (* 255 g)) 8)
		       (round (* 255 b)))))
    (loop for hpos of-type (unsigned-byte 32) from start below end
	  for alpha of-type (double-float 0d0 1d0)
	    = (aref coverage (- hpos origin))
	  do (cond ((> alpha 0.998d0)
		    (setf (aref pa vpos hpos) solid))
		   ((>= alpha 0.002d0)
		    (let ((old (aref pa vpos hpos)))
		      (flet ((channel (new position)
			       (declare (type (double-float 0d0 1d0) new))
			       (ash (round (* 255 (+ (* new alpha)
						     (* (/ (ldb (byte 8 position)
								old)
							   255d0)
							(- 1d0 alpha)))))
				    position)))
			(declare (inline channel))
			(setf (aref pa vpos hpos)
			      (logand #xffffff
				      (logior (channel r 16)
					      (channel g 8)
					      (channel b 0)))))))))))

(defun paint-outline (outline color rule)
  (let ((pa *pixel-array*)
	(hpos *hpos*)
	(vpos *vpos*)
	(r (coerce (clim3:red color) 'double-float))
	(g (coerce (clim3:green color) 'double-float))
	(b (coerce (clim3:blue color) 'double-float)))
    (clim3-rendering:map-coverage
     (lambda (row coverage start end)
       (paint-coverage pa (+ row vpos) coverage *hstart*
		       (+ start hpos) (+ end hpos) r g b))
     outline
     (- *hstart* hpos) (- *vstart* vpos) (- *hend* hpos) (- *vend* vpos)
     :rule rule)))

(defmethod clim3-ext:paint-trapezoids
    ((port framebuffer-port) trapezoids color)
  (paint-outline (clim3-rendering:trapezoids-outline trapezoids)
		 color :nonzero))

(defmethod clim3-ext:paint-polygons
    ((port framebuffer-port) polygons color)
  (paint-outline (clim3-rendering:polygons-outline polygons)
		 color :even-odd))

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
