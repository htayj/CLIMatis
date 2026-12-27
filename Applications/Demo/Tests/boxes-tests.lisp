(cl:in-package #:clim3-demo-test)

(in-suite :boxes)

(define-standard-tests clim3-demo-boxes:boxes)

(test boxes.add-and-remove
  (let ((row nil) (before nil))
    (flet ((action (action)
	     `(:call ,(lambda (demo)
			(declare (ignore demo))
			(setf before (row-pixels row))
			(list (click-action action)))))
	   (check (count)
	     `(:call ,(lambda (demo)
			(is (= count (clim3-demo-boxes::box-count demo)))
			(is (not (equalp before (row-pixels row))))
			;; The children fill the row.
			(is (= (clim3:width row)
			       (reduce #'+ (clim3:children row)
				       :key #'clim3:width)))
			nil))))
      (run-script 'clim3-demo-boxes:boxes
		  `((:call ,(lambda (demo)
			      (setf row (clim3-demo-boxes::row demo))
			      (is (= 4 (length (clim3:children row))))
			      nil))
		    ,(action 'clim3-demo-boxes::add-box)
		    ,(check 5)
		    ,(action 'clim3-demo-boxes::remove-box)
		    ,(check 4)
		    ,(action 'clim3-demo-boxes::remove-box)
		    ,(check 3))))))

;;; Return a list of the pixels in the middle of ROW, from left to
;;; right.
(defun row-pixels (row)
  (multiple-value-bind (hpos vpos) (zone-origin row)
    (loop with frame = (current-frame)
	  for h from hpos below (+ hpos (clim3:width row))
	  collect (pixel frame h (+ vpos 2)))))

(test boxes.limits
  (run-script 'clim3-demo-boxes:boxes
	      `(,@(loop repeat 10 collect '(:key #\+))
		(:snapshot "full")
		(:call ,(lambda (demo)
			  (is (= clim3-demo-boxes::*max-box-count*
				 (clim3-demo-boxes::box-count demo)))
			  nil))
		,@(loop repeat 14 collect '(:key #\-))
		(:call ,(lambda (demo)
			  (is (zerop (clim3-demo-boxes::box-count demo)))
			  nil))
		(:key #\+))))

(test boxes.pages
  (let ((frames '()))
    (flet ((visit (number)
	     `((:call ,(lambda (demo)
			 (declare (ignore demo))
			 (list (click-action
				`(clim3-demo-boxes::show-page ,number)))))
	       (:move 0 0)
	       (:snapshot ,(format nil "page-~d" (1+ number)))
	       (:call ,(lambda (demo)
			 (declare (ignore demo))
			 (push (current-frame) frames)
			 nil)))))
      (run-script 'clim3-demo-boxes:boxes
		  (append (visit 0) (visit 1) (visit 2) (visit 0)))
      (destructuring-bind (first-again third second first) frames
	(is (equalp first first-again))
	(is (not (equalp first second)))
	(is (not (equalp second third)))
	(is (not (equalp first third)))))))

;;; Check that the nine alignment zones place their child where their
;;; names say.
(test boxes.alignment
  (run-script
   'clim3-demo-boxes:boxes
   `((:key #\3)
     (:call
      ,(lambda (demo)
	 (declare (ignore demo))
	 (loop for (type horizontal vertical)
		 in '((clim3:top-left :start :start)
		      (clim3:top :middle :start)
		      (clim3:top-right :end :start)
		      (clim3:left :start :middle)
		      (clim3:center :middle :middle)
		      (clim3:right :end :middle)
		      (clim3:bottom-left :start :end)
		      (clim3:bottom :middle :end)
		      (clim3:bottom-right :end :end))
	       for zone = (find-if
			   (lambda (zone)
			     (typep (clim3:children zone) 'clim3:brick))
			   (find-zones-if
			    (lambda (zone) (typep zone type))))
	       for child = (clim3:children zone)
	       do (flet ((place (keyword space)
			   (ecase keyword
			     (:start 0)
			     (:middle (floor space 2))
			     (:end space))))
		    (is (= (clim3:hpos child)
			   (place horizontal (- (clim3:width zone)
						(clim3:width child)))))
		    (is (= (clim3:vpos child)
			   (place vertical (- (clim3:height zone)
					      (clim3:height child)))))))
	 nil)))))

(test boxes.buttons-at-the-limits
  (check-limit 'clim3-demo-boxes:boxes 'clim3-demo-boxes::add-box
	       'clim3-demo-boxes::remove-box 8)
  (check-limit 'clim3-demo-boxes:boxes 'clim3-demo-boxes::remove-box
	       'clim3-demo-boxes::add-box 4))

;;; The same key without the shift key.
(test boxes.equals-sign-adds
  (run-script 'clim3-demo-boxes:boxes
	      `((:key #\=)
		,(check (lambda (demo)
			  (is (= 5 (clim3-demo-boxes::box-count demo))))))))
