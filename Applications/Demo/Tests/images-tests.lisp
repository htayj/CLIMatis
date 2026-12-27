(cl:in-package #:clim3-demo-test)

(in-suite :images)

(define-standard-tests clim3-demo-images:images)

;;; Return a list of the results of painting PIXEL on top of a
;;; background.
(defun images-expected (pixel background)
  (loop with opacity = (clim3:opacity pixel)
	with color = (clim3:color pixel)
	for new in (list (clim3:red color) (clim3:green color)
			 (clim3:blue color))
	for old in (list (clim3:red background) (clim3:green background)
			 (clim3:blue background))
	collect (* 255 (+ (* opacity new) (* (- 1 opacity) old)))))

(defun images-close-p (rgb expected)
  (loop for component in expected
	for position in '(16 8 0)
	always (<= (abs (- (ldb (byte 8 position) rgb) component)) 1)))

;;; Compare every pixel of every image to what it should be.  Return
;;; the number of images.
(defun check-images (demo)
  (let ((frame (current-frame))
	(image-count 0))
    (dolist (wraps (clim3-demo-images::image-wraps demo))
      (loop for wrap in wraps
	    for background in clim3-demo-images::*background-colors*
	    for image = (clim3:children wrap)
	    for pixels = (clim3:pixels image)
	    do (incf image-count)
	       (multiple-value-bind (hstart vstart) (zone-origin image)
		 (is (= 0
			(loop for v from 0 below (clim3:height image)
			      sum (loop for h from 0 below (clim3:width image)
					count (not (images-close-p
						    (pixel frame
							   (+ hstart h)
							   (+ vstart v))
						    (images-expected
						     (clim3:argb-ink
						      (aref pixels v h))
						     background)))))))
		 ;; The border around the image shows the background.
		 (is (= (color-pixel background)
			(pixel frame (- hstart 1) (- vstart 1)))))))
    (is (= 6 image-count))
    nil))

(test images-pixels
  (run-script 'clim3-demo-images:images
	      `((:call ,#'check-images))))

;;; The checkerboard has pixels that are opaque and pixels that are
;;; fully transparent.
(test images-transparency
  (run-script
   'clim3-demo-images:images
   `((:call
      ,(lambda (demo)
	 (loop with wraps = (second (clim3-demo-images::image-wraps demo))
	       for wrap in wraps
	       for background in clim3-demo-images::*background-colors*
	       for image = (clim3:children wrap)
	       for (opaque transparent)
		 = (loop for hpos in '(0 40)
			 collect (clim3:argb-ink
				  (aref (clim3:pixels image) 0 hpos)))
	       do (multiple-value-bind (hstart vstart) (zone-origin image)
		    (is (= 1 (clim3:opacity opaque)))
		    (is (= (color-pixel (clim3:color opaque))
			   (pixel (current-frame) hstart vstart)))
		    (is (= 0 (clim3:opacity transparent)))
		    (is (= (color-pixel background)
			   (pixel (current-frame) (+ hstart 40) vstart)))))
	 nil)))))

(test images-grain
  (flet ((check (grain)
	   `(:call ,(lambda (demo)
		      (is (= grain (clim3-demo-images::grain demo)))
		      (check-images demo))))
	 (click (action)
	   `(:call ,(lambda (demo)
		      (declare (ignore demo))
		      (list (click-action action))))))
    (run-script 'clim3-demo-images:images
		(list (click 'clim3-demo-images::finer) (check 10)
		      '(:key #\-) (check 5)
		      '(:snapshot "finest")
		      '(:key #\-) (check 5)
		      (click 'clim3-demo-images::coarser) (check 10)
		      '(:key #\+) '(:key #\+) (check 40)
		      '(:snapshot "coarsest")
		      '(:key #\+) (check 40)))))

(test images.limits
  (check-limit 'clim3-demo-images:images 'clim3-demo-images::finer
	       'clim3-demo-images::coarser 2)
  (check-limit 'clim3-demo-images:images 'clim3-demo-images::coarser
	       'clim3-demo-images::finer 1))
