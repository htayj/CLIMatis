(cl:in-package #:clim3-demo-test)

(in-suite :chart)

(define-standard-tests clim3-demo-chart:chart)

(test chart-picture
  (run-script
   'clim3-demo-chart:chart
   `((:snapshot "chart")
     ,(check (lambda (demo)
	       (is (null (clim3:children
			  (clim3-demo-chart::picture-wrap demo))))))
     (:key #\t)
     (:snapshot "picture")
     ,(check (lambda (demo)
	       (let* ((color (first (clim3:contrasting-colors 1)))
		      (wrap (clim3-demo-chart::picture-wrap demo)))
		 (is (plusp (count-pixels (current-frame) (color-pixel color)
					  (clim3-demo-chart::chart demo))))
		 (is (= 230 (clim3:width (clim3:children wrap))))))))))

(test chart-print
  (uiop:with-temporary-file (:pathname pathname :type "pdf")
    (run-script
     'clim3-demo-chart:chart
     `(,(check (lambda (demo)
		 (setf (clim3-demo-chart::document-pathname demo) pathname)))
       ,(click-event 'clim3-demo-chart::print-chart)
       (:snapshot "printed")))
    (let ((text (uiop:run-program (list "pdftotext" (namestring pathname) "-")
				  :output :string)))
      (dolist (word '("Spring" "Summer" "Autumn" "Winter" "170"))
	(is (search word text))))))

(test chart-print-without-directory
  (run-script
   'clim3-demo-chart:chart
   `(,(check (lambda (demo)
	       (setf (clim3-demo-chart::document-pathname demo)
		     #p"/nonexistent/chart.pdf")))
     ,(click-event 'clim3-demo-chart::print-chart)
     ,(check (lambda (demo)
	       (is (typep demo 'clim3-demo-chart:chart)))))))
