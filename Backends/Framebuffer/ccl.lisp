(cl:in-package #:clim3-framebuffer)

;;; Let HEADERS-WORK-P select the path that allocates a fresh array.
(defun set-header (array vector height width)
  (declare (ignore array vector height width))
  nil)
