(in-package #:clim3-demo-test)

(in-suite :scrolling)

(define-standard-tests clim3-demo-scrolling:scrolling)

(defun scrolling-rows (demo)
  (clim3-demo-scrolling::rows demo))

;;; Check that the rows cover the scroll zone, or that they start at
;;; its upper-left corner if they are smaller.
(defun check-scroll-position (demo)
  (let ((rows (scrolling-rows demo))
	(scroller (clim3-demo-scrolling::scroller demo)))
    (is (<= (min 0 (- (clim3:width scroller) (clim3:width rows)))
	    (clim3:hpos rows)
	    0))
    (is (<= (min 0 (- (clim3:height scroller) (clim3:height rows)))
	    (clim3:vpos rows)
	    0))))

;;; Return EVENTS with a check of the position after each one.
(defun with-scroll-checks (events)
  (loop for event in events
	collect event
	collect `(:call ,(lambda (demo)
			   (check-scroll-position demo)
			   nil))))

;;; Return a :CALL event that checks that the row with the index INDEX
;;; is at the top of the scroll zone.
(defun check-top-row (index)
  `(:call ,(lambda (demo)
	     (let ((rows (scrolling-rows demo)))
	       (is (= (- (clim3:vpos rows))
		      (clim3:offset (clim3:find-zone rows index)))))
	     nil)))

(defun click-scroll-button (action)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-action action)))))

(test scrolling.lines-and-pages
  (run-script
   'clim3-demo-scrolling:scrolling
   `((:key :up)
     ,(check-top-row 0)
     (:key :down)
     ,(check-top-row 1)
     ,(click-scroll-button '(clim3-demo-scrolling::scroll-lines 1))
     ,(check-top-row 2)
     (:key :up)
     ,(check-top-row 1)
     (:key :home)
     ,(check-top-row 0)
     (:key :page-down)
     (:call ,(lambda (demo)
	       ;; One line of the previous page is still visible.
	       (is (= (- (clim3:vpos (scrolling-rows demo)))
		      (- (clim3:height (clim3-demo-scrolling::scroller demo))
			 (clim3-demo-scrolling::row-height demo))))
	       nil))
     (:key :page-up)
     ,(check-top-row 0))))

(test scrolling.go-to-row
  (let ((before nil))
    (run-script
     'clim3-demo-scrolling:scrolling
     `((:call ,(lambda (demo)
		 (declare (ignore demo))
		 (setf before (current-frame))
		 nil))
       ,(click-scroll-button '(clim3-demo-scrolling::go-to-row 500))
       ,(check-top-row 499)
       (:snapshot "row-500")
       (:call ,(lambda (demo)
		 (declare (ignore demo))
		 (is (not (equalp before (current-frame))))
		 nil))
       (:key #\g)
       ,(check-top-row 999)))))

(test scrolling.insert-and-delete
  (flet ((check-count (expected)
	   `(:call ,(lambda (demo)
		      (is (= expected (clim3:zone-count (scrolling-rows demo))))
		      nil))))
    (run-script
     'clim3-demo-scrolling:scrolling
     `(,(check-count 2000)
       ,(click-scroll-button 'clim3-demo-scrolling::insert-row)
       (:key #\i)
       ,(check-count 2002)
       (:snapshot "inserted")
       (:call ,(lambda (demo)
		 (is (string= "Inserted row 2"
			      (clim3-text::chars
			       (clim3:find-zone (scrolling-rows demo) 0))))
		 nil))
       (:key #\d)
       ,(click-scroll-button 'clim3-demo-scrolling::delete-row)
       (:key #\d)
       ,(check-count 1999)))))

;;; The last row is entirely visible at the bottom, and the bar touches
;;; the end of its ditch.
(test scrolling.bottom
  (run-script
   'clim3-demo-scrolling:scrolling
   `((:key :end)
     (:snapshot "bottom")
     (:call ,(lambda (demo)
	       (let* ((rows (scrolling-rows demo))
		      (scroller (clim3-demo-scrolling::scroller demo))
		      (last-row (clim3:find-zone rows 1999))
		      (scrollbar (first (find-zones-if
					 (lambda (zone)
					   (typep zone 'clim3:vscrollbar)))))
		      (bar (clim3:children scrollbar)))
		 (is (= (clim3:height scroller)
			(+ (clim3:vpos rows) (clim3:offset last-row)
			   (clim3:height last-row))))
		 (is (plusp (count-pixels (current-frame)
					  (color-pixel clim3-demo:*ink*)
					  last-row)))
		 (is (plusp (clim3:vpos bar)))
		 (is (= (clim3:height scrollbar)
			(+ (clim3:vpos bar) (clim3:height bar)))))
	       nil))
     ,(click-scroll-button 'clim3-demo-scrolling::scroll-to-top)
     ,(check-top-row 0))))

(test scrolling.wheel
  (run-script
   'clim3-demo-scrolling:scrolling
   `((:call ,(lambda (demo)
	       (list (list* :move
			    (rest (click-on
				   (clim3-demo-scrolling::scroller demo)))))))
     (:press 5)
     (:press 5)
     ,(check-top-row 6)
     (:press 4)
     ,(check-top-row 3)
     (:press 1)
     (:press 7)
     (:call ,(lambda (demo)
	       (is (= -40 (clim3:hpos (scrolling-rows demo))))
	       nil))
     (:press 6)
     (:call ,(lambda (demo)
	       (is (zerop (clim3:hpos (scrolling-rows demo))))
	       nil)))))

(test scrolling.valid-position
  (run-script
   'clim3-demo-scrolling:scrolling
   (with-scroll-checks
     `((:key :left) (:key :up) (:key :page-up) (:key :end) (:key :down)
       (:key :page-down) (:key #\i) (:key #\d) (:key #\d)
       (:resize 900 1000) (:resize 320 240) (:resize 1600 1000)
       ,@(loop repeat 60 collect '(:key :right))
       (:resize 900 640) (:resize 5000 1000) (:resize 0 0) (:resize 900 640)
       (:key :home)))))

;;; Everything still works when there are few rows, or none at all.
(test scrolling.few-rows
  (let ((clim3-demo-scrolling::*row-count* 2))
    (run-script
     'clim3-demo-scrolling:scrolling
     (with-scroll-checks
       '((:key :end) (:key :down) (:key :page-down) (:key #\g)
	 (:key #\d) (:key #\d) (:key #\d)
	 (:key :end) (:key :down) (:key :page-down) (:key :page-up)
	 (:key #\g) (:key :right) (:key #\i) (:key :end))))))

;;; The bar is never too short to be painted, so the scrollbar looks
;;; different when the position is different.
(test scrolling.bar-is-visible
  (let ((frames '()))
    (flet ((remember-scrollbar ()
	     `(:call
	       ,(lambda (demo)
		  (declare (ignore demo))
		  (let ((zone (first (find-zones-if
				      (lambda (zone)
					(typep zone 'clim3:vscrollbar)))))
			(frame (current-frame)))
		    (multiple-value-bind (hpos vpos) (zone-origin zone)
		      (push (loop for v from vpos
				  repeat (clim3:height zone)
				  collect (pixel frame
						 (+ hpos (floor (clim3:width zone) 2))
						 v))
			    frames)))
		  nil))))
      (run-script 'clim3-demo-scrolling:scrolling
		  (list (remember-scrollbar) '(:key :end) (remember-scrollbar)))
      (is (= 2 (length frames)))
      (is (not (equal (first frames) (second frames)))))))

;;; Zones below an inserted row move down, and all rows are shown.
(test scrolling.insertion-moves-rows
  (flet ((check-offsets ()
	   `(:call ,(lambda (demo)
		      (let ((rows (scrolling-rows demo))
			    (height (clim3-demo-scrolling::row-height demo)))
			(is (loop for index from 0 below 40
				  always (= (* index height)
					    (clim3:offset
					     (clim3:find-zone rows index))))))
		      nil))))
    (run-script
     'clim3-demo-scrolling:scrolling
     (loop for event in '((:key #\i) (:key #\i) (:key #\i) (:key #\d)
			  (:key #\d) (:key #\d) (:key #\d) (:key #\d))
	   collect event
	   collect (check-offsets)))))

(defun find-scrollbar (orientation)
  (first (find-zones-if
	  (lambda (zone)
	    (and (typep zone 'clim3-gadgets:draggable-scrollbar)
		 (eq (clim3-gadgets:orientation zone) orientation))))))

;;; The bars can be dragged to both ends, and the wheel works on them.
(test scrolling.bars
  (flet ((drag (orientation distance)
	   (drag-bar-event (lambda (demo)
			     (declare (ignore demo))
			     (find-scrollbar orientation))
			   distance))
	 (check-position (orientation function)
	   (check (lambda (demo)
		    (let ((scroller (clim3-demo-scrolling::scroller demo)))
		      (is (= (funcall function scroller)
			     (clim3-ext:scroll-position
			      scroller orientation))))))))
    (run-script
     'clim3-demo-scrolling:scrolling
     (with-scroll-checks
       (list (drag :vertical 1000)
	     (check-position :vertical
			     (lambda (scroller)
			       (clim3-ext:scroll-limit scroller :vertical)))
	     (drag :vertical -1000)
	     (check-top-row 0)
	     ;; The pointer has left the scrollbar.
	     `(:call ,(lambda (demo)
			(declare (ignore demo))
			(list (list* :move (rest (click-on (find-scrollbar
							    :vertical)))))))
	     '(:press 5)
	     (check-top-row 3)
	     (drag :horizontal 10)
	     (check-top-row 3)
	     (drag :horizontal -1000)
	     (check-position :horizontal (constantly 0)))))))

;;; A row is found by the number that it shows, and the number is in view.
(test scrolling.row-by-number
  (run-script
   'clim3-demo-scrolling:scrolling
   `((:key #\i) (:key #\i) (:key :right) (:key :right)
     ,(click-scroll-button '(clim3-demo-scrolling::go-to-row 500))
     ,(check-top-row 501)
     ,(check (lambda (demo) (is (= 0 (clim3:hpos (scrolling-rows demo))))))
     (:key #\d) (:key #\d) (:key #\d)
     ,(click-scroll-button '(clim3-demo-scrolling::go-to-row 500))
     ,(check-top-row 498)
     (:key :right)
     ,(click-scroll-button 'clim3-demo-scrolling::scroll-to-top)
     ,(check (lambda (demo) (is (= 0 (clim3:hpos (scrolling-rows demo)))))))))
