(cl:in-package #:clim3-demo-test)

(in-suite :transcript)

(define-standard-tests clim3-demo-transcript:transcript)

(defun transcript-text (demo)
  (let ((zone (clim3-demo-transcript::transcript-zone demo)))
    (loop for i below (clim3:zone-count zone)
	  collect (clim3-text:line-string (clim3:find-zone zone i)))))

(test transcript.output
  (run-script
   'clim3-demo-transcript:transcript
   `((:key #\s)
     (:key #\t)
     (:key #\z)
     (:key #\l)
     (:call
      ,(lambda (demo)
	 (let ((lines (transcript-text demo)))
	   (is (= 11 (length lines)))
	   (is (string= "This text was written using FORMAT." (first lines)))
	   (is (string= "Text can be bold and larger and larger, in another family, or in color."
			(third lines)))
	   (is (string= "n       square      in words" (fourth lines)))
	   (is (string= "8       64          sixty-four" (fifth lines)))
	   (is (string= "A line can contain a color  or a button  or ."
			(nth 9 lines))))
	 nil))
     (:snapshot "output")
     ;; The output that is inside another zone is visible.
     (:call ,(lambda (demo)
	       (declare (ignore demo))
	       (let ((text (first (find-zones-if
				   (lambda (zone)
				     (and (typep zone 'clim3-text:line)
					  (string= "output of its own"
						   (clim3-text:line-string zone)))))))
		     (ink (color-pixel clim3-demo:*ink*)))
		 (is (plusp (count-pixels (current-frame) ink text))))
	       nil))
     ;; The button inside the text works.
     (:call ,(lambda (demo)
	       (let* ((zone (clim3-demo-transcript::transcript-zone demo))
		      (buttons (find-zones-if
				(lambda (zone)
				  (and (typep zone 'clim3:action)
				       (equal (clim3:action zone)
					      'clim3-demo-transcript::clear-text)))))
		      (line (clim3:find-zone zone 9))
		      (button (find-if
			       (lambda (button)
				 (loop for parent = button
					 then (clim3-ext:parent parent)
				       while (clim3:zone-p parent)
				       thereis (eq parent line)))
			       buttons)))
		 (is (= 2 (length buttons)))
		 (list (click-on button)))))
     (:call ,(lambda (demo)
	       (is (null (transcript-text demo)))
	       nil)))))

(test transcript.old-lines-can-be-reached
  (run-script
   'clim3-demo-transcript:transcript
   `(,@(loop repeat 10 collect '(:key #\t))
     (:snapshot "long")
     ,@(scrollbar-events :vertical))))

;;; The last line is visible after there is more output than fits.
(test transcript.end-is-visible
  (run-script
   'clim3-demo-transcript:transcript
   `(,@(loop repeat 10 collect '(:key #\t))
     (:call
      ,(lambda (demo)
	 (let* ((zone (clim3-demo-transcript::transcript-zone demo))
		(line (clim3:find-zone zone (1- (clim3:zone-count zone))))
		(scroller (clim3-demo:follower demo))
		(bottom (+ (nth-value 1 (zone-origin scroller))
			   (clim3:height scroller))))
	   (is (= 62 (clim3:zone-count zone)))
	   (is (= bottom (+ (nth-value 1 (zone-origin line))
			    (clim3:height line)))))
	 nil)))))

(test transcript.keys-move-the-view
  (run-script 'clim3-demo-transcript:transcript
	      `(,@(loop repeat 8 collect '(:key #\t))
		,@(view-key-events))
	      :height 300))
