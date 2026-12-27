(cl:in-package #:clim3-demo-test)

(in-suite :shapes)

(define-standard-tests clim3-demo-shapes:shapes)

(defun shapes-count (zone &optional (color (clim3:color zone)))
  (count-pixels (current-frame) (color-pixel color) zone))

;;; The pixel at the center of the polygon.
(defun shapes-center-pixel (demo)
  (let ((zone (clim3-demo-shapes::polygon demo)))
    (multiple-value-bind (hpos vpos) (zone-origin zone)
      (pixel (current-frame)
	     (+ hpos (floor (clim3:width zone) 2))
	     (+ vpos (floor (clim3:height zone) 2))))))

;;; Return the area of a regular polygon.
(defun shapes-area (sides radius)
  (* 1/2 sides radius radius (sin (/ (* 2 pi) sides))))

;;; The number of pixels that are entirely inside the polygon is a bit
;;; smaller than its area, by at most about the number of pixels that
;;; the perimeter goes through.
(defun check-shapes-area (demo)
  (let* ((polygon (clim3-demo-shapes::polygon demo))
	 (sides (clim3-demo-shapes::sides polygon))
	 (hole-p (clim3-demo-shapes::hole-p polygon))
	 (area (- (shapes-area sides 110)
		  (if hole-p (shapes-area sides 50) 0)))
	 (perimeter (* 2 pi (+ 110 (if hole-p 50 0))))
	 (count (shapes-count polygon)))
    (is (< (- area (* 2 perimeter)) count area))))

(test shapes-sides
  (let ((frames '()))
    (flet ((check (sides)
	     `(:call ,(lambda (demo)
			(is (= sides (clim3-demo-shapes::sides
				      (clim3-demo-shapes::polygon demo))))
			(check-shapes-area demo)
			nil)))
	   (click (amount)
	     `(:call ,(lambda (demo)
			(declare (ignore demo))
			(list (click-action
			       `(clim3-demo-shapes::change-sides
				 ,amount)))))))
      (run-script
       'clim3-demo-shapes:shapes
       (append (list (check 5) (click 1) (check 6) (click -1) (check 5))
	       (loop for sides in '(4 3 3)
		     collect '(:key #\-)
		     collect (check sides))
	       (loop for sides in '(4 5 6 7 8 9 10 11 12 12)
		     collect '(:key #\+)
		     collect (check sides)
		     collect `(:snapshot ,(format nil "~d-sides" sides)))))
      ;; Only the zone of the polygon is compared, so that the text
      ;; that shows the number of sides makes no difference.
      (flet ((record (demo)
	       (push (shapes-count (clim3-demo-shapes::polygon demo))
		     frames)
	       nil))
	(run-script 'clim3-demo-shapes:shapes
		    `((:call ,#'record) (:key #\+) (:call ,#'record))))
      (is (= 2 (length (remove-duplicates frames)))))))

(test shapes-hole
  (let ((color nil))
    (flet ((check (hole-p)
	     `(:call ,(lambda (demo)
			(setf color (clim3:color
				     (clim3-demo-shapes::polygon demo)))
			(is (= (if hole-p #xffffff (color-pixel color))
			       (shapes-center-pixel demo)))
			(check-shapes-area demo)
			nil))))
      (run-script 'clim3-demo-shapes:shapes
		  `(,(check t)
		    (:call ,(lambda (demo)
			      (declare (ignore demo))
			      (list (click-action
				     'clim3-demo-shapes::toggle-hole))))
		    ,(check nil)
		    (:snapshot "no-hole")
		    (:key #\h)
		    ,(check t))))))

;;; The zones do not paint anything outside themselves, even if they
;;; are too small for what they paint.
(test shapes-clipping
  (dolist (size '((900 640) (320 240) (200 150)))
    (destructuring-bind (width height) size
      (run-script
       'clim3-demo-shapes:shapes
       `((:call
	  ,(lambda (demo)
	     (let ((zones (find-zones-if
			   (lambda (zone)
			     (typep zone 'clim3-demo-shapes::canvas)))))
	       (is (= 3 (length zones)))
	       (when (>= width 320)
		 (is (plusp (shapes-count
			     (clim3-demo-shapes::polygon demo)))))
	       (dolist (zone zones)
		 (when (< width 900)
		   (is (< (clim3:width zone) 240)))
		 (is (= (shapes-count zone)
			(count-pixels (current-frame)
				      (color-pixel (clim3:color zone)))))))
	     nil)))
       :width width :height height))))

;;; Wider strokes cover more pixels.
(test shapes-stroke-widths
  (run-script
   'clim3-demo-shapes:shapes
   `((:call
      ,(lambda (demo)
	 (declare (ignore demo))
	 (let ((zone (first (find-zones-if
			     (lambda (zone)
			       (typep zone 'clim3-demo-shapes::waves)))))
	       (frame (current-frame)))
	   (multiple-value-bind (hstart vstart) (zone-origin zone)
	     (let ((counts
		     (loop for vpos from 6 by 28
			   repeat 8
			   collect
			   (loop for v from vpos below (+ vpos 28)
				 sum (loop for h from 0 below 240
					   count (/= #xffffff
						     (pixel frame
							    (+ hstart h)
							    (+ vstart v))))))))
	       (is (apply #'< counts)))))
	 nil)))))

;;; The sum of the opacities is the area of the trapezoid.
(test shapes-trapezoid-area
  (loop for (top bottom left-top left-bottom right-top right-bottom)
	  in '((0 40 10 30 25 60)
	       (0 40 30 10 60 25)
	       (0 1 10 20 15 30)
	       (0 1 20 10 30 15)
	       (0 4 10 50 10 60)
	       (0 4 60 10 60 20)
	       (0 80 90 40 150 200))
	for trapezoid = (mapcar (lambda (x) (coerce x 'double-float))
				(list top bottom left-top left-bottom
				      right-top right-bottom))
	for area = (* (- bottom top) 1/2
		      (+ (- right-top left-top)
			 (- right-bottom left-bottom)))
	for mask = (clim3-rendering:render-trapezoids (list trapezoid))
	for sum = (loop for i from 0 below (array-total-size mask)
			sum (row-major-aref mask i))
	do (is (< (abs (- area sum)) 1d-3)
	       "The area of ~s is ~s and not ~s."
	       trapezoid sum area)))

;;; Return the area of a simple polygon.
(defun shapes-polygon-area (points)
  (abs (/ (loop for ((x1 . y1) (x2 . y2))
		  on (append points (list (first points)))
		until (null x2)
		sum (- (* x1 y2) (* x2 y1)))
	  2)))

;;; At the topmost corner, the side that is to the left ends further to
;;; the right than the other side does.
(test shapes-slanted-corner
  (let* ((points '((10 . 0) (30 . 20) (60 . 100) (40 . 100)))
	 (mirrored (loop for (x . y) in points collect (cons (- 100 x) y))))
    (loop for polygon in (list points (reverse points)
			       mirrored (reverse mirrored))
	  for area = (shapes-polygon-area polygon)
	  for mask = (clim3-rendering:render-polygons (list polygon))
	  for sum = (loop for i from 0 below (array-total-size mask)
			  sum (row-major-aref mask i))
	  do (is (< (abs (- area sum)) 1d-3)
		 "The area of ~s is ~s and not ~s." polygon sum area))))

;;; Dragging turns the polygon.  Escape turns it back, and does not leave
;;; the demo.
(test shapes-turn
  (run-script
   'clim3-demo-shapes:shapes
   `((:call
      ,(lambda (demo)
	 (let ((polygon (clim3-demo-shapes::polygon demo)))
	   (multiple-value-bind (hpos vpos) (zone-origin polygon)
	     (let ((right (list (+ hpos 200) (+ vpos 120)))
		   (below (list (+ hpos 120) (+ vpos 200))))
	       (flet ((check-turn (expected)
			(check (lambda (current)
				 (is (eq demo current))
				 (is (< (abs (- expected (clim3-demo-shapes::turn
							  polygon)))
					1d-6))
				 (check-shapes-area demo)))))
		 `((:move ,@right) (:press 1) (:move ,@below)
		   ,(check-turn (/ pi 2))
		   (:snapshot "turning")
		   (:key #\Esc)
		   ,(check-turn 0)
		   (:move ,@right) (:release 1)
		   ,(check-turn 0)
		   (:press 1) (:move ,@below) (:release 1) (:move ,@right)
		   ,(check-turn (/ pi 2))))))))))))

(test shapes.limits
  (check-limit 'clim3-demo-shapes:shapes '(clim3-demo-shapes::change-sides 1)
	       '(clim3-demo-shapes::change-sides -1) 7))
