(cl:in-package #:clim3-demo-test)

(in-suite :colors)

(define-standard-tests clim3-demo-colors:colors)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Comparing colors.

;;; Return the result of painting COLOR with OPACITY on top of
;;; BACKGROUND, both of which are lists of components between 0 and 1.
(defun colors-compose (color opacity background)
  (loop for new in color
	for old in background
	collect (+ (* opacity new) (* (- 1 opacity) old))))

(defun colors-components (color)
  (list (clim3:red color) (clim3:green color) (clim3:blue color)))

;;; Every layer is rounded to 8 bits when it is painted, so we accept a
;;; small difference.
(defun colors-match-p (pixel components)
  (loop for component in components
	for position in '(16 8 0)
	always (<= (abs (- (ldb (byte 8 position) pixel) (* 255 component)))
		   2)))

(defun colors-pixel-in-zone (zone hpos vpos)
  (multiple-value-bind (zone-hpos zone-vpos) (zone-origin zone)
    (pixel (current-frame) (+ zone-hpos hpos) (+ zone-vpos vpos))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tests.

;;; Compute what the layers at a position in the board should give,
;;; and compare it to the pixel.
(defun check-colors-overlap (demo hpos vpos layer-count)
  (let* ((board (clim3-ext:parent (first (clim3-demo-colors::layers demo))))
	 (layers (remove-if-not
		  (lambda (layer)
		    (and (< -1 (- hpos (clim3:hpos layer)) (clim3:width layer))
			 (< -1 (- vpos (clim3:vpos layer))
			    (clim3:height layer))))
		  (clim3:children board)))
	 (result '(0 0 0)))
    (is (= layer-count (length layers)))
    (loop for layer in (sort (copy-list layers) #'> :key #'clim3:depth)
	  for zone = (clim3:children layer)
	  do (setf result
		   (colors-compose (colors-components (clim3:color zone))
				   (if (typep zone 'clim3:translucent)
				       (clim3:opacity zone)
				       1)
				   result)))
    (is (colors-match-p (colors-pixel-in-zone board hpos vpos) result))))

(test colors.live-theme-keeps-samples
  (let ((theme (clim3-gadgets:make-theme :default))
	(paper (clim3:make-color 0.93 0.82 0.71))
	(swatches nil))
    (setf (clim3:find-rendition 'clim3:application-background theme)
	  (clim3:make-rendition :background-ink paper))
    (run-script
     'clim3-demo-colors:colors
     (list
      (check (lambda (demo)
	       (declare (ignore demo))
	       (setf swatches
		     (find-zones-if
		      (lambda (zone)
			(and (typep zone 'clim3:opaque)
			     (member (clim3:ink zone) clim3-demo-colors::*swatch-colors*)))))
	       (is (= 8 (length swatches)))
	       (is (/= (pixel (current-frame) 0 0) (color-pixel paper)))
	       (clim3:set-application-theme clim3:*application* theme)))
      (check (lambda (demo)
	       (declare (ignore demo))
	       (is (= (pixel (current-frame) 0 0) (color-pixel paper)))
	       (loop for zone in swatches
		     for expected in clim3-demo-colors::*swatch-colors*
		     do (is (eq expected (clim3:ink zone)))
			(is (= (color-pixel expected) (colors-pixel-in-zone zone 2 2))))))))))

(test colors-overlap
  (let ((before nil))
    (flet ((check (demo)
	     ;; The background, one square, two squares, all of the
	     ;; squares, and all of the squares below a stripe.
	     (check-colors-overlap demo 5 5 1)
	     (check-colors-overlap demo 30 30 2)
	     (check-colors-overlap demo 100 54 3)
	     (check-colors-overlap demo 100 100 4)
	     (check-colors-overlap demo 100 70 4)
	     (check-colors-overlap demo 100 120 4)))
      (run-script 'clim3-demo-colors:colors
		  `((:call ,(lambda (demo)
			      (check demo)
			      (setf before (current-frame))
			      (list (click-action
				     'clim3-demo-colors::rotate-depths))))
		    (:move 0 0)
		    (:snapshot "rotated")
		    (:call ,(lambda (demo)
			      (check demo)
			      (is-false (equalp before (current-frame)))
			      nil))
		    (:key #\d)
		    (:key #\d)
		    (:call ,(lambda (demo)
			      (declare (ignore demo))
			      (is-true (equalp before (current-frame)))
			      nil)))))))

;;; Check the two halves of the mixture against the levels.
(defun check-colors-mixture (demo)
  (let* (;; The highlight of a button is translucent as well.
	 (zone (first (last (zones-inside (clim3-demo-colors::mixer demo)
					  'clim3:translucent))))
	 (levels (clim3-demo-colors::levels demo))
	 (color (loop for component in '(:red :green :blue)
		      collect (/ (getf levels component) 10)))
	 (opacity (/ (getf levels :opacity) 10)))
    (is (colors-match-p (colors-pixel-in-zone zone 5 5)
			(colors-compose color opacity '(1 1 1))))
    (is (colors-match-p (colors-pixel-in-zone
			 zone (- (clim3:width zone) 5) 5)
			(colors-compose color opacity '(0 0 0))))))

(test colors-mixer-buttons
  (run-script
   'clim3-demo-colors:colors
   (loop for component in '(:red :green :blue :opacity)
	 append (loop for amount in '(1 -1 -1)
		      collect
		      (let ((component component)
			    (amount amount)
			    (before nil))
			`(:call
			  ,(lambda (demo)
			     (setf before (getf (clim3-demo-colors::levels demo)
						component))
			     (list (click-action
				    `(clim3-demo-colors::step-level
				      ,component ,amount))
				   `(:call
				     ,(lambda (demo)
					(is (= (+ before amount)
					       (getf (clim3-demo-colors::levels
						      demo)
						     component)))
					(check-colors-mixture demo)
					nil))))))))))

;;; The levels stay in their range no matter how many times a key is
;;; pressed.
(test colors-mixer-limits
  (flet ((check-levels (level)
	   `(:call ,(lambda (demo)
		      (is (equal (list :red level :green level
				       :blue level :opacity level)
				 (clim3-demo-colors::levels demo)))
		      (check-colors-mixture demo)
		      nil)))
	 (press (&rest characters)
	   (loop for character in characters
		 append (loop repeat 12 collect `(:key ,character)))))
    (run-script 'clim3-demo-colors:colors
		(append (press #\r #\g #\b #\o)
			(list (check-levels 10))
			(press #\R #\G #\B #\O)
			(list (check-levels 0))))))

;;; A mask that is opaque in the middle of an icon shows the color of
;;; the icon.
(test colors-masked
  (run-script
   'clim3-demo-colors:colors
   `((:call
      ,(lambda (demo)
	 (declare (ignore demo))
	 (let ((zones (find-zones-if
		       (lambda (zone) (typep zone 'clim3:masked)))))
	   (is (= 15 (length zones)))
	   (dolist (zone zones)
	     (is (plusp (count-pixels (current-frame)
				      (color-pixel (clim3:color zone))
				      zone)))
	     (is (plusp (count-pixels (current-frame) #xffffff zone)))))
	 nil)))))

(defun colors-slider (demo component)
  (nth (position component clim3-demo-colors::*components* :key #'first)
       (zones-inside (clim3-demo-colors::mixer demo) 'clim3-gadgets:slider)))

;;; The mixture follows the bar, and the level remains when the button is
;;; released.
(test colors-mixer-sliders
  (loop for (component) in clim3-demo-colors::*components*
	do (let ((component component))
	     (flet ((find-slider (demo)
		      (colors-slider demo component))
		    (check-level (level)
		      (check (lambda (demo)
			       (is (= level (getf (clim3-demo-colors::levels demo)
						  component)))
			       (check-colors-mixture demo)))))
	       (run-script 'clim3-demo-colors:colors
			   `(,(drag-bar-event #'find-slider -1000 :release-p nil)
			     ,(check-level 0)
			     (:snapshot "slider")
			     (:release 1)
			     ,(check-level 0)
			     ,(drag-bar-event #'find-slider 1000)
			     ,(check-level 10)
			     (:key :left)
			     ,(check-level 9)))))))

;;; Escape undoes what dragging has done, and does not leave the demo.
(test colors-mixer-escape
  (flet ((find-slider (demo)
	   (colors-slider demo :red))
	 (check-red (level)
	   (check (lambda (demo)
		    (is (typep demo 'clim3-demo-colors:colors))
		    (is (= level (getf (clim3-demo-colors::levels demo)
				       (first (first clim3-demo-colors::*components*)))))
		    (check-colors-mixture demo)))))
    (run-script 'clim3-demo-colors:colors
		`(,(drag-bar-event #'find-slider -1000)
		  ,(check-red 0)
		  ,(drag-bar-event #'find-slider 1000 :release-p nil)
		  ,(check-red 10)
		  (:key #\Esc)
		  ,(check-red 0)
		  (:release 1)
		  ,(check-red 0)))))

(test colors.limits
  (check-limit 'clim3-demo-colors:colors '(clim3-demo-colors::step-level :red 1)
	       '(clim3-demo-colors::step-level :red -1) 1))

(test colors.headings-are-not-cut
  (run-script 'clim3-demo-colors:colors
	      `(,(check-not-cut "Opaque" "Translucent" "Masked" "Mixer"
				"Opacity (o, O)"))))
