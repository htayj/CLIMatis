(cl:in-package #:clim3-color)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Images.
;;;
;;; The colors of an image are represented as integers of the form
;;; #xAARRGGBB, where AA is the opacity.  The color components are not
;;; multiplied by the opacity.

(deftype image-array () '(simple-array (unsigned-byte 32) (* *)))

(defun clim3:ink-argb (ink)
  (logior (ash (round (* 255 (clim3:opacity ink))) 24)
	  (ink-rgb ink)))

(defun clim3:argb-ink (argb)
  (check-type argb (unsigned-byte 32))
  (let ((color (clim3:make-color (/ (ldb (byte 8 16) argb) 255)
				 (/ (ldb (byte 8 8) argb) 255)
				 (/ (ldb (byte 8 0) argb) 255)))
	(alpha (ldb (byte 8 24) argb)))
    (if (= alpha 255)
	color
	(clim3:make-pixel color (/ alpha 255)))))

;;; Convert a two-dimensional array with elements that are inks or
;;; integers.
(defun copy-image-array (pixels)
  (check-type pixels (array * (* *)))
  (let ((result (make-array (array-dimensions pixels)
			    :element-type '(unsigned-byte 32))))
    (if (typep pixels 'image-array)
	(replace (clim3-runtime:storage-vector result)
		 (clim3-runtime:storage-vector pixels))
	(dotimes (i (array-total-size pixels))
	  (let ((element (row-major-aref pixels i)))
	    (setf (row-major-aref result i)
		  (if (typep element 'clim3:ink)
		      (clim3:ink-argb element)
		      element)))))
    result))

(defun ensure-image-array (pixels)
  (if (typep pixels 'image-array)
      pixels
      (copy-image-array pixels)))

;;; Return true if nothing can be seen through PIXELS.  Then this is also true
;;; of what SCALE-IMAGE-ARRAY returns for it.
(defun solid-image-p (pixels)
  (declare (type image-array pixels) (optimize speed))
  (loop for argb across (the (simple-array (unsigned-byte 32) (*))
			     (clim3-runtime:storage-vector pixels))
	always (= (ldb (byte 8 24) argb) 255)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Scaling.
;;;
;;; Each position of the result is a weighted mean of consecutive
;;; positions of the source.  When the image shrinks, the weight is the
;;; part of the source pixel that ends up in the pixel of the result.
;;; When it grows, the values are interpolated linearly between the
;;; centers of the source pixels.

;;; Return a vector with an element for each position of the result,
;;; which is a list of the first position in the source and the weights.
(defun scaling-weights (source-size size)
  (let ((ratio (/ source-size size))
	(result (make-array size)))
    (dotimes (i size result)
      (setf (aref result i)
	    (if (>= ratio 1)
		(let* ((start (* i ratio))
		       (end (+ start ratio)))
		  (cons (floor start)
			(loop for position from (floor start) below end
			      collect (coerce
				       (/ (- (min end (1+ position))
					     (max start position))
					  ratio)
				       'double-float))))
		(multiple-value-bind (position fraction)
		    (floor (- (* (+ i 1/2) ratio) 1/2))
		  (cond ((minusp position)
			 (list 0 1d0))
			((= position (1- source-size))
			 (list position 1d0))
			(t
			 (list position
			       (coerce (- 1 fraction) 'double-float)
			       (coerce fraction 'double-float))))))))))

;;; The four channels are red, green, blue, and alpha.  The first three
;;; are multiplied by the last one while computing, so that the color of
;;; a transparent pixel does not influence its neighbors.
(defun premultiplied-channels (pixels)
  (declare (type image-array pixels))
  (destructuring-bind (height width) (array-dimensions pixels)
    (let ((channels (make-array (list height width 4)
				:element-type 'double-float)))
      (dotimes (row height channels)
	(dotimes (column width)
	  (let* ((argb (aref pixels row column))
		 (alpha (/ (ldb (byte 8 24) argb) 255d0)))
	    (loop for channel from 0 below 3
		  for position of-type (integer 0 16) downfrom 16 by 8
		  do (setf (aref channels row column channel)
			   (* alpha (ldb (byte 8 position) argb))))
	    (setf (aref channels row column 3) alpha)))))))

(defun scale-rows (channels weights)
  (declare (type (simple-array double-float (* * 4)) channels)
	   (type simple-vector weights))
  (let* ((height (array-dimension channels 0))
	 (width (length weights))
	 (result (make-array (list height width 4)
			     :element-type 'double-float)))
    (dotimes (row height result)
      (dotimes (column width)
	(destructuring-bind (start . weights) (svref weights column)
	  (declare (type fixnum start))
	  (dotimes (channel 4)
	    (setf (aref result row column channel)
		  (loop for weight of-type double-float in weights
			for i of-type fixnum from start
			sum (* weight (aref channels row i channel))
			  of-type double-float))))))))

(defun transpose (channels)
  (declare (type (simple-array double-float (* * 4)) channels))
  (destructuring-bind (height width depth) (array-dimensions channels)
    (let ((result (make-array (list width height depth)
			      :element-type 'double-float)))
      (dotimes (row height result)
	(dotimes (column width)
	  (dotimes (channel depth)
	    (setf (aref result column row channel)
		  (aref channels row column channel))))))))

(defun pack-channels (channels)
  (declare (type (simple-array double-float (* * 4)) channels))
  (destructuring-bind (height width depth) (array-dimensions channels)
    (declare (ignore depth))
    (let ((result (make-array (list height width)
			      :element-type '(unsigned-byte 32))))
      (dotimes (row height result)
	(dotimes (column width)
	  (let ((alpha (min 1d0 (aref channels row column 3))))
	    (flet ((component (channel)
		     (min 255 (the fixnum
				   (round (/ (aref channels row column channel)
					     alpha))))))
	      (setf (aref result row column)
		    (if (< alpha 1d-6)
			0
			(logior (ash (the fixnum (round (* 255 alpha))) 24)
				(ash (component 0) 16)
				(ash (component 1) 8)
				(component 2)))))))))))

(defun scale-image-array (pixels width height)
  (check-type width (integer 1))
  (check-type height (integer 1))
  (cond ((equal (array-dimensions pixels) (list height width))
	 pixels)
	((zerop (array-total-size pixels))
	 (error "An image without pixels can not be scaled to ~d by ~d pixels."
		width height))
	(t
	 (destructuring-bind (source-height source-width)
	     (array-dimensions pixels)
	   ;; Choose the smaller intermediate image, especially when one
	   ;; dimension grows while the other shrinks.
	   (resample pixels
		     (scaling-weights source-width width)
		     (scaling-weights source-height height)
		     (> (* source-height width) (* source-width height)))))))

;;; Return an image with an element for each element of ROW-WEIGHTS and of
;;; COLUMN-WEIGHTS.  The order can change how a half is rounded, so whoever
;;; asks for a part of an image must use the same one for every part.
(defun resample (pixels column-weights row-weights &optional rows-first-p)
  (let ((channels (premultiplied-channels pixels)))
    (pack-channels
     (if rows-first-p
	 (scale-rows (transpose (scale-rows (transpose channels) row-weights))
		     column-weights)
	 (transpose (scale-rows (transpose (scale-rows channels column-weights))
				row-weights))))))

;;; Return a list that identifies the contents of PIXELS.  The array
;;; itself can not be used, because client code can reuse it.
(defun image-key (pixels)
  (declare (type (simple-array (unsigned-byte 32) (* *)) pixels)
	   (optimize speed))
  (let ((a #xcbf29ce484222325)
	(b 0))
    (declare (type (unsigned-byte 64) a b))
    (dotimes (i (array-total-size pixels))
      (let ((pixel (row-major-aref pixels i)))
	(setf a (ldb (byte 64 0) (* (logxor a pixel) #x100000001b3))
	      b (ldb (byte 64 0)
		     (+ (* b #x9e3779b97f4a7c15) pixel 1)))))
    (list (array-dimensions pixels) a b)))
