(cl:in-package #:clim3-rendering)

(defun 2point (cons)
  "Converts a (x . y) cons to a paths:point."
  (paths:make-point (car cons) (cdr cons)))

(defun path-map-line (path function)
  "Iterate over all the line on the contour of the path."
  (loop with iterator = (paths:path-iterator-segmented path)
        for previous-knot = nil then knot
        for (interpolation knot end-p) = (multiple-value-list (paths:path-iterator-next iterator))
        while knot
        when previous-knot
          do (funcall function previous-knot knot)
        until end-p
        finally (when knot
                  (funcall function knot (nth-value 1 (paths:path-iterator-next iterator))))))

;;; Return the outline of strokes along PATHS, each of which is a list
;;; of points.
(defun strokes-outline (paths stroke-width)
  (let ((outline (make-outline)))
    (dolist (path paths outline)
      (dolist (stroke (paths:stroke-path
		       (paths:make-simple-path (mapcar #'2point path))
		       stroke-width))
	(path-map-line stroke
		       (lambda (p1 p2)
			 (add-edge outline
				   (paths:point-x p1) (paths:point-y p1)
				   (paths:point-x p2) (paths:point-y p2))))))))
