(cl:in-package #:clim3-framebuffer)

;;; Give a header that MAKE-ARRAY has made other dimensions and another
;;; vector.  MAKE-ARRAY does the same with a new header.
(defun set-header (array vector height width)
  (setf (sb-kernel:%array-data array) vector
	(sb-kernel:%array-fill-pointer array) (* height width)
	(sb-kernel:%array-available-elements array) (* height width))
  (sb-kernel:%set-array-dimension array 0 height)
  (sb-kernel:%set-array-dimension array 1 width)
  array)
