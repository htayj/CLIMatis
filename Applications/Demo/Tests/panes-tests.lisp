(cl:in-package #:clim3-demo-test)

(in-suite :panes)

(define-standard-tests clim3-demo-panes:panes)

(defun find-divider (orientation)
  (first (find-zones-if
	  (lambda (zone)
	    (and (typep zone 'clim3-gadgets::divider)
		 (eq (clim3-gadgets:orientation zone) orientation))))))

(defun drag-divider-event (orientation distance)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (destructuring-bind (hpos vpos)
		 (rest (click-on (find-divider orientation)))
	       `((:move ,hpos ,vpos)
		 (:press 1)
		 ,(if (eq orientation :horizontal)
		      `(:move ,(+ hpos distance) ,vpos)
		      `(:move ,hpos ,(+ vpos distance)))
		 (:release 1))))))

(defun pane-widths (demo)
  (mapcar #'clim3:width (clim3-gadgets:panes (clim3-demo-panes::outer demo))))

(defun pane-heights (demo)
  (mapcar #'clim3:height (clim3-gadgets:panes (clim3-demo-panes::inner demo))))

(test panes.dividers-can-be-dragged
  (let ((widths nil)
	(heights nil))
    (run-script
     'clim3-demo-panes:panes
     `(,(check (lambda (demo)
		 (setf widths (pane-widths demo)
		       heights (pane-heights demo))
		 (is (< (abs (- (* 3 (first widths)) (second widths))) 4))))
       ,(drag-divider-event :horizontal 60)
       ,(drag-divider-event :vertical -50)
       (:snapshot "dragged")
       ,(check (lambda (demo)
		 (is (equal (list (+ (first widths) 60) (- (second widths) 60))
			    (pane-widths demo)))
		 (is (equal (list (- (first heights) 50) (+ (second heights) 50))
			    (pane-heights demo)))))
       ,(drag-divider-event :horizontal -2000)
       (:snapshot "narrow")
       ,(check (lambda (demo)
		 (is (= 80 (first (pane-widths demo))))))))))

(test panes.remembered
  (let ((widths nil))
    (run-script
     'clim3-demo-panes:panes
     `(,(click-event 'clim3-demo-panes::restore-panes)
       ,(drag-divider-event :horizontal 60)
       ,(check (lambda (demo) (setf widths (pane-widths demo))))
       ,(click-event 'clim3-demo-panes::remember-panes)
       ,(click-event 'clim3-demo-panes::wide-list)
       (:snapshot "wide-list")
       ,(check (lambda (demo)
		 (is (> (first (pane-widths demo)) (second (pane-widths demo))))))
       ,(click-event 'clim3-demo-panes::restore-panes)
       ,(check (lambda (demo) (is (equal widths (pane-widths demo)))))))))
