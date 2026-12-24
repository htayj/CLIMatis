(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Images.

;;; Return a list that identifies the contents of PIXELS.  The array
;;; itself can not be used, because client code can reuse it.
(defun image-key (pixels)
  (declare (type (simple-array (unsigned-byte 32) (* *)) pixels)
	   (optimize speed)
	   (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((a #xcbf29ce484222325)
	(b 0))
    (declare (type (unsigned-byte 64) a b))
    (dotimes (i (array-total-size pixels))
      (let ((pixel (row-major-aref pixels i)))
	(setf a (ldb (byte 64 0) (* (logxor a pixel) #x100000001b3))
	      b (ldb (byte 64 0)
		     (+ (* b #x9e3779b97f4a7c15) pixel 1)))))
    (list (array-dimensions pixels) a b)))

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
  (ensure-resource (images port) (image-key pixels)
		   (lambda () (add-image port pixels))))

(defun show-image (port pixels hpos vpos)
  (destructuring-bind (height width) (array-dimensions pixels)
    (unless (or (zerop height) (zerop width))
      (use-clip port)
      ;; An image occupies the unit square, with its first row at the top,
      ;; where the vertical position is 1.
      (emit port "q /~a gs ~a cm /I~d Do Q"
	    (opacity-name port 1)
	    (decimals (list width 0 0 (- height) hpos (+ vpos height)))
	    (image-object port pixels)))))

(defmethod clim3-ext:paint-image ((port pdf-port) pixels)
  (show-image port pixels *hpos* *vpos*))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tiles.

;;; A pattern has its own matrix, which maps it to the page, no matter
;;; what the current coordinate system is.
(defun pattern-matrix (port tile)
  (destructuring-bind (a b c d e f) (matrix port)
    (let ((hpos (+ *zone-hpos* (clim3-color:tile-hpos tile)))
	  (vpos (+ *zone-vpos* (clim3-color:tile-vpos tile))))
      (decimals (list a b c d (+ e (* a hpos)) (+ f (* d vpos)))))))

(defun pattern-name (port tile)
  (let* ((pixels (clim3:pixels tile))
	 (matrix (pattern-matrix port tile)))
    (destructuring-bind (height width) (array-dimensions pixels)
      (format nil "P~d"
	      (ensure-resource
	       (patterns port) (list (image-key pixels) matrix)
	       (lambda ()
		 (let ((image (image-object port pixels)))
		   (add-stream
		    (objects port)
		    (string-octets (format nil "~d 0 0 ~d 0 ~d cm /I~d Do"
					   width (- height) height image))
		    "/Type /Pattern /PatternType 1 /PaintType 1 /TilingType 1 ~
		     /BBox [0 0 ~d ~d] /XStep ~2:*~d /YStep ~d ~
		     /Matrix [~a] /Resources << /XObject << /I~d ~:*~d 0 R >> >>"
		    width height matrix image))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Masks.

;;; Return the pixel that INK has at a position in the coordinate system of
;;; the page.
(defun ink-pixel (ink hpos vpos)
  (if (typep ink 'clim3:tile)
      (let ((pixels (clim3:pixels ink)))
	(aref pixels
	      (mod (- vpos *zone-vpos* (clim3-color:tile-vpos ink))
		   (array-dimension pixels 0))
	      (mod (- hpos *zone-hpos* (clim3-color:tile-hpos ink))
		   (array-dimension pixels 1))))
      (clim3:ink-argb ink)))

(defun mask-pixels (mask ink)
  (destructuring-bind (height width) (array-dimensions mask)
    (let ((pixels (make-array (list height width)
			      :element-type '(unsigned-byte 32))))
      (dotimes (row height pixels)
	(dotimes (column width)
	  (let ((pixel (ink-pixel ink (+ *hpos* column) (+ *vpos* row)))
		(opacity (max 0 (min 1 (aref mask row column)))))
	    (setf (aref pixels row column)
		  (dpb (round (* opacity (ldb (byte 8 24) pixel)))
		       (byte 8 24)
		       pixel))))))))

(defmethod clim3-ext:paint-mask ((port pdf-port) mask ink)
  (show-image port (mask-pixels mask ink) *hpos* *vpos*))
