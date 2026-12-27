(cl:in-package #:clim3-demo-test)

(in-suite :scaling)

(define-standard-tests clim3-demo-scaling:scaling)

(defun check-clicks (count)
  (check (lambda (demo)
	   (is (= count (clim3-demo-scaling::click-count demo))))))

(defun check-factor (factor)
  (check (lambda (demo)
	   (is (= factor (clim3:scale-factor
			  (clim3-demo-scaling::scaled demo)))))))

(defun click-counter ()
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-action 'clim3-demo-scaling::count-click)))))

(defun click-command (action)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-action action)))))

;;; The button on the page works at each scale.
(test scaling.button
  (run-script
   'clim3-demo-scaling:scaling
   `(,(click-counter)
     ,(check-clicks 1)
     (:snapshot "normal")
     (:key #\+)
     ,(check-factor 5/4)
     ,(click-counter)
     ,(check-clicks 2)
     (:snapshot "larger")
     ,(click-command '(clim3-demo-scaling::change-scale 1))
     ,(check-factor 3/2)
     ,(click-counter)
     ,(check-clicks 3)
     (:snapshot "one-and-a-half")
     (:key #\0)
     (:key #\-)
     (:key #\-)
     (:key #\-)
     ,(check-factor 1/2)
     ,(click-counter)
     ,(check-clicks 4)
     (:snapshot "small")
     ,(click-command 'clim3-demo-scaling::reset-scale)
     ,(check-factor 1))))

;;; The paragraph has the same lines at every scale.
(test scaling.lines
  (flet ((lines ()
	   (let ((paragraph (first (find-zones-if
				    (lambda (zone)
				      (typep zone 'clim3:paragraph))))))
	     (clim3-ext:paragraph-lines paragraph (clim3:width paragraph)))))
    (let ((expected nil))
      (run-script
       'clim3-demo-scaling:scaling
       `(,(check (lambda (demo)
		   (declare (ignore demo))
		   (setf expected (lines))
		   (is (< 1 (length expected)))))
	 ,@(loop repeat 4
		 collect '(:key #\+)
		 collect (check (lambda (demo)
				  (declare (ignore demo))
				  (is (equal expected (lines)))))))))))

(test scaling.limits
  (check-limit 'clim3-demo-scaling:scaling '(clim3-demo-scaling::change-scale 1)
	       '(clim3-demo-scaling::change-scale -1) 4)
  (run-script 'clim3-demo-scaling:scaling
	      `(,(check-dimmed 'clim3-demo-scaling::reset-scale t)
		(:key #\=)
		,(check-dimmed 'clim3-demo-scaling::reset-scale nil))))
