(cl:in-package #:clim3-image-files)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Writing image files.

(defun write-png (pixels stream)
  (declare (type (simple-array (unsigned-byte 32) (* *)) pixels))
  (destructuring-bind (height width) (array-dimensions pixels)
    (let ((data (make-array (* 4 width height)
			    :element-type '(unsigned-byte 8))))
      (dotimes (i (* width height))
	(let ((argb (row-major-aref pixels i)))
	  (loop for position in '(16 8 0 24)
		for j from (* 4 i)
		do (setf (aref data j) (ldb (byte 8 position) argb)))))
      (zpng:write-png-stream
       (make-instance 'zpng:png
	 :color-type :truecolor-alpha
	 :width width :height height :image-data data)
       stream))))

;;; Write PIXELS, which is what the function IMAGE accepts, to a file or
;;; to a binary output stream, in the PNG format.  A file that exists is
;;; replaced.
(defun clim3:write-image (pixels destination)
  (let ((pixels (clim3-color:ensure-image-array pixels)))
    (when (zerop (array-total-size pixels))
      (error "An image without pixels can not be written."))
    (cond ((streamp destination)
	   (write-png pixels destination))
	  ((string-equal (pathname-type destination) "png")
	   (with-open-file (stream destination
				   :direction :output
				   :if-exists :supersede
				   :element-type '(unsigned-byte 8))
	     (write-png pixels stream)))
	  (t
	   (error "Only PNG files can be written, but the type of ~s is not ~
		   \"png\"."
		  destination))))
  destination)
