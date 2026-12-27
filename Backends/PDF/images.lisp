(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Images.

(defun add-image (port pixels)
  (declare (type (simple-array (unsigned-byte 32) (* *)) pixels))
  (destructuring-bind (height width) (array-dimensions pixels)
    (let* ((count (* width height))
	   (colors (make-array (* 3 count) :element-type '(unsigned-byte 8)))
	   (opacities (make-array count :element-type '(unsigned-byte 8)))
	   (size (format nil "/Type /XObject /Subtype /Image /Width ~d ~
			      /Height ~d /BitsPerComponent 8"
			 width height)))
      (dotimes (i count)
	(let ((pixel (row-major-aref pixels i)))
	  (setf (aref colors (* 3 i)) (ldb (byte 8 16) pixel)
		(aref colors (+ 1 (* 3 i))) (ldb (byte 8 8) pixel)
		(aref colors (+ 2 (* 3 i))) (ldb (byte 8 0) pixel)
		(aref opacities i) (ldb (byte 8 24) pixel))))
      (add-stream (objects port) colors
		  "~a /ColorSpace /DeviceRGB~@[ /SMask ~d 0 R~]"
		  size
		  (if (every (lambda (opacity) (= opacity 255)) opacities)
		      nil
		      (add-stream (objects port) opacities
				  "~a /ColorSpace /DeviceGray" size))))))

;;; Return the number of an object.
(defun image-object (port pixels)
  (ensure-resource (images port) (clim3-color:image-key pixels)
		   (lambda () (add-image port pixels))))

;;; The image fills an area of WIDTH by HEIGHT units at the origin.
(defun show-image (port pixels width height)
  (let ((width (* clim3-ext:*scale* width))
	(height (* clim3-ext:*scale* height)))
    (unless (or (zerop height) (zerop width)
		(zerop (array-total-size pixels)))
      (use-clip port)
      ;; An image occupies the unit square, with its first row at the top,
      ;; where the vertical position is 1.
      (emit port "q /~a gs ~a cm /I~d Do Q"
	    (opacity-name port 1)
	    (decimals (list width 0 0 (- height)
			    *hpos* (+ *vpos* height)))
	    (image-object port pixels)))))

(defmethod clim3-ext:paint-image
    ((port pdf-port) pixels
     &key (width (array-dimension pixels 1)) (height (array-dimension pixels 0)))
  (show-image port pixels width height))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tiles.

;;; A pattern has its own matrix, which maps it to the page, no matter
;;; what the current coordinate system is.
(defun pattern-matrix (port tile element-size)
  (destructuring-bind (a b c d e f) (matrix port)
    (let* ((scale clim3-ext:*scale*)
	   (hpos (+ *zone-hpos* (* scale (clim3-color:tile-hpos tile))))
	   (vpos (+ *zone-vpos* (* scale (clim3-color:tile-vpos tile)))))
      (matrix-decimals (list (* element-size a) b c (* element-size d)
			     (+ e (* a hpos)) (+ f (* d vpos)))))))

;;; When there are more pixels in the scaled copy of a hatch than this, then
;;; the original one is enlarged.
(defparameter *maximum-pattern-size* (expt 2 18))

;;; Return the image to repeat, and the size of each of its elements.  The
;;; stripes of a hatch are computed again for the size that they have.
(defun pattern-pixels (tile)
  (let ((scale clim3-ext:*scale*))
    (multiple-value-bind (width height) (clim3-color:tile-period tile)
      (let ((width (numerator (* scale width)))
	    (height (numerator (* scale height))))
	(if (and (typep tile 'clim3:hatch)
		 (/= scale 1)
		 (<= (* width height) *maximum-pattern-size*))
	    (values (clim3-color:tile-part tile (/ scale) 0 0 width height) 1)
	    (values (clim3:pixels tile) scale))))))

(defun pattern-name (port tile)
  (multiple-value-bind (pixels element-size) (pattern-pixels tile)
   (let ((matrix (pattern-matrix port tile element-size)))
    (destructuring-bind (height width) (array-dimensions pixels)
      (format nil "P~d"
	      (ensure-resource
	       (patterns port) (list (clim3-color:image-key pixels) matrix)
	       (lambda ()
		 (let ((image (image-object port pixels)))
		   (add-stream
		    (objects port)
		    (string-octets (format nil "~d 0 0 ~d 0 ~d cm /I~d Do"
					   width (- height) height image))
		    "/Type /Pattern /PatternType 1 /PaintType 1 /TilingType 1 ~
		     /BBox [0 0 ~d ~d] /XStep ~2:*~d /YStep ~d ~
		     /Matrix [~a] /Resources << /XObject << /I~d ~:*~d 0 R >> >>"
		    width height matrix image)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Masks.

;;; Return the pixel that INK has in the unit at a position relative to the
;;; origin.
(defun ink-pixel (ink hpos vpos)
  (if (typep ink 'clim3:tile)
      (let ((pixels (clim3:pixels ink)))
	(flet ((index (origin zone-position tile-position position size)
		 (mod (floor (- (+ (/ (- origin zone-position) clim3-ext:*scale*)
				   position 1/2)
				tile-position))
		      size)))
	  (aref pixels
		(index *vpos* *zone-vpos* (clim3-color:tile-vpos ink) vpos
		       (array-dimension pixels 0))
		(index *hpos* *zone-hpos* (clim3-color:tile-hpos ink) hpos
		       (array-dimension pixels 1)))))
      (clim3:ink-argb ink)))

(defun mask-pixels (mask ink)
  (destructuring-bind (height width) (array-dimensions mask)
    (let ((pixels (make-array (list height width)
			      :element-type '(unsigned-byte 32))))
      (dotimes (row height pixels)
	(dotimes (column width)
	  (let ((pixel (ink-pixel ink column row))
		(opacity (max 0 (min 1 (aref mask row column)))))
	    (setf (aref pixels row column)
		  (dpb (round (* opacity (ldb (byte 8 24) pixel)))
		       (byte 8 24)
		       pixel))))))))

(defmethod clim3-ext:paint-mask ((port pdf-port) mask ink)
  (show-image port (mask-pixels mask ink)
	      (array-dimension mask 1) (array-dimension mask 0)))
