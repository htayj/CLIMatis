(cl:in-package #:clim3-demo-test)

(in-suite :fields)

(define-standard-tests clim3-demo-fields:fields)

(defun wrapped-string (wrap)
  (clim3-text::chars (clim3:children (clim3:children wrap))))

(defun check-fields-report (string)
  (check (lambda (demo)
	   (is (equal string (wrapped-string
			      (clim3-demo-fields::report demo)))))))

(defun type-events (string)
  (loop for char across string
	collect (list :key char)))

(defun click-control (reader)
  `(:call ,(lambda (demo) (list (click-on (funcall reader demo))))))

(test fields.form
  (run-script
   'clim3-demo-fields:fields
   `(,(click-control 'clim3-demo-fields::name-field)
     ,@(type-events "Ada")
     (:key #\Tab)
     ,@(type-events "3x6")
     ,(check (lambda (demo)
	       (is (equal '(1 . 2) (clim3-gadgets:wrong-range
				    (clim3-demo-fields::age-field demo))))
	       (is (equal "An age only has digits."
			  (wrapped-string
			   (clim3-demo-fields::age-message demo))))))
     (:snapshot "error")
     (:key #\Return)
     ,(check-fields-report "The form was not sent.")
     (:key :left)
     (:key #\Backspace)
     ,(check (lambda (demo)
	       (is (null (clim3-gadgets:wrong-range
			  (clim3-demo-fields::age-field demo))))))
     (:key #\Tab)
     ,@(type-events "secret")
     (:snapshot "complete")
     (:key #\Return)
     ,(check-fields-report "Sent: Ada, 36, with a password of 6 characters.")
     ,(click-event 'clim3-demo-fields::clear-form)
     ,(check-fields-report "The form is empty again.")
     ,(click-event 'clim3-demo-fields::send-form)
     ,(check-fields-report "The name is missing.")
     ;; The caret went to the field that is not right.
     ,@(type-events "Bob")
     ,(click-event 'clim3-demo-fields::send-form)
     ,(check-fields-report "The form was not sent.")
     ,@(type-events "200")
     (:key #\Return)
     ,(check (lambda (demo)
	       (is (equal "Nobody is that old."
			  (wrapped-string
			   (clim3-demo-fields::age-message demo)))))))))

(test fields.editor
  (let ((notes clim3-demo-fields::*notes*))
    (flet ((check-notes (string)
	     (check (lambda (demo)
		      (is (equal string (clim3-gadgets:value
					 (clim3-demo-fields::editor demo))))))))
      (run-script
       'clim3-demo-fields:fields
       `(,(click-control 'clim3-demo-fields::editor)
	 (:key :end :control)
	 (:key #\Return)
	 ,@(type-events "More")
	 ,(check-notes (format nil "~a~%More" notes))
	 (:key :home :shift)
	 (:snapshot "selection")
	 (:key #\Backspace)
	 ,(check-notes (format nil "~a~%" notes))
	 (:key #\z :control)
	 (:key #\z :control)
	 (:key #\z :control)
	 ,(check-notes notes)
	 (:key #\z :control :shift)
	 ,(check-notes (format nil "~a~%" notes)))))))

;;; The third line takes several rows when it is wrapped.
(test fields.wrapped-lines
  (flet ((check-line (line)
	   (check (lambda (demo)
		    (is (= line (car (clim3-gadgets::caret-position
				      (clim3-demo-fields::editor demo)))))))))
    (run-script
     'clim3-demo-fields:fields
     `((:call ,(lambda (demo)
		 (declare (ignore demo))
		 (list (click-on (first (find-texts "Wrap long lines"))))))
       (:call ,(lambda (demo)
		 (list (click-on (clim3-demo-fields::editor demo)))))
       (:key :home :control)
       (:key :down)
       (:key :down)
       (:key :down)
       ,(check-line 2)
       (:key :end)
       ,(check-line 2)
       (:key :down :shift)
       (:snapshot "wrapped")
       (:call ,(lambda (demo)
		 (declare (ignore demo))
		 (list (click-on (first (find-texts "Wrap long lines"))))))
       (:snapshot "not-wrapped")
       ,(check-line 2)))))

;;; The escape key never takes anything away.
(test fields.escape
  (run-script
   'clim3-demo-fields:fields
   `(,(click-control 'clim3-demo-fields::name-field)
     ,@(type-events "Ada")
     (:key #\Esc) (:key #\Esc)
     ,(check (lambda (demo)
	       (is (typep demo 'clim3-demo-fields:fields))
	       (is (equal "Ada" (clim3-gadgets:value
				 (clim3-demo-fields::name-field demo))))))
     ,(click-control 'clim3-demo-fields::editor)
     (:key #\x) (:key #\Esc)
     ,(check (lambda (demo)
	       (is (typep demo 'clim3-demo-fields:fields))
	       (is (= 257 (length (clim3-gadgets:value
				   (clim3-demo-fields::editor demo)))))))
     ;; Also from a field.
     (:key :left :meta)
     ,(check (lambda (demo) (is (null demo)))))))
