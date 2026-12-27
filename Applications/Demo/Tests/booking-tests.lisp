(cl:in-package #:clim3-demo-test)

(in-suite :booking)

(define-standard-tests clim3-demo-booking:booking)

(defun check-bookings (&rest expected)
  (check (lambda (demo)
	   (is (equal expected
		      (mapcar #'clim3-demo-booking::booking-text
			      (clim3-demo-booking::bookings demo)))))))

(defun check-shown-fields (&rest ids)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (equal ids (clim3-application::ids
			   clim3-application::*dialog*))))))

(defun check-complaint (message)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (equal (list :error message)
		      (clim3-application::status
		       clim3-application::*dialog*))))))

(defun give-value (id object)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (setf (clim3:field-value id) object))))

(test booking.substitutes
  (run-script
   'clim3-demo-booking:booking
   `(,(click-event 'clim3-demo-booking::book-vacation)
     ,(check-shown-fields :person :start :end :half-days-p :count)
     (:snapshot "empty")
     ,@(type-events "ada.ab")
     (:key #\Return)
     ;; A day that the demo shows, and one that is typed.
     ,(click-object 'clim3-demo-typed-input::day
		    'clim3-demo-typed-input::date 27)
     (:key #\Return)
     ,@(type-events "2026-12-24")
     ,(give-value :count 2)
     ,(check-shown-fields :person :start :end :half-days-p :count
			  '(:substitute 0) '(:substitute 1))
     (:snapshot "substitutes")
     (:key #\Return)
     ,@(type-events "bea.berg")
     (:key #\Return)
     ,@(type-events "bea.berg")
     (:key #\Return)
     ,(check-complaint "The last day is before the first one.")
     (:snapshot "wrong")
     ;; The focus is where the mistake is.
     (:key #\a :meta)
     ,@(type-events "2026-12-31")
     (:key #\Return)
     ,(check-complaint "Each substitute has to be somebody else.")
     ,(give-value :count 1)
     (:key #\Return)
     ,(check-bookings
       "ada.abel: 2026-12-27 to 2026-12-31, for them: bea.berg")
     (:snapshot "booked"))))
