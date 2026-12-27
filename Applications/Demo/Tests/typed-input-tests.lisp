(cl:in-package #:clim3-demo-test)

(in-suite :typed-input)

(define-standard-tests clim3-demo-typed-input:typed-input)

(defun interactor-of-window ()
  (first (find-zones-if (lambda (zone) (typep zone 'clim3:interactor-pane)))))

(defun line-field ()
  (clim3-application::field (clim3-application::session (interactor-of-window))))

(defun check-line (string)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (equal string (clim3-gadgets:value (line-field)))))))

(defun check-line-status (kind &optional message)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (destructuring-bind (shown-kind argument)
	       (clim3-application::status (interactor-of-window))
	     (is (eq kind shown-kind))
	     (unless (null message)
	       (is (equal message argument)))))))

(defun click-object (type key value)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-on
		    (or (first (find-zones-if
				(lambda (zone)
				  (and (typep zone 'clim3:presentation)
				       (typep (clim3:gem zone) type)
				       (equal value (funcall key (clim3:gem zone)))))))
			(error "~s is not shown." value)))))))

(defun check-entries (&rest expected)
  (check (lambda (demo)
	   (is (equal expected
		      (loop for entry in (clim3-demo-typed-input::entries demo)
			    for content = (clim3-demo-typed-input::content-of entry)
			    collect (list (clim3-demo-typed-input::name
					   (clim3-demo-typed-input::person-of entry))
					  (if (integerp content)
					      content
					      (clim3:present-to-string
					       content 'clim3-demo-typed-input::period-of-days)))))))))

(test typed-input.command-line
  (run-script
   'clim3-demo-typed-input:typed-input
   `((:snapshot "empty")
     ,@(type-events "pa")
     (:key #\Tab)
     ,(check-line "pay ")
     ,@(type-events "ada.a")
     (:snapshot "names")
     (:key #\Tab)
     ,(check-line "pay ada.a")
     ,@(type-events "d")
     (:key #\Tab)
     ,(check-line "pay ada.adler ")
     ,@(type-events "700")
     ,(check-line-status :error "No more than 500 can be paid at once.")
     (:snapshot "limit")
     (:key #\Backspace)
     (:key #\Return)
     ,(check-entries '("ada.adler" 70))
     ,(check-line "")
     ;; Typed and clicked arguments.
     ,@(type-events "book-leave ")
     ,(click-object 'clim3-demo-typed-input::person
		    'clim3-demo-typed-input::name "ada.abel")
     ,(check-line "book-leave ada.abel ")
     ,@(type-events "2026-12-28 to ")
     ,(click-object 'clim3-demo-typed-input::day
		    'clim3-demo-typed-input::date 25)
     ,(check-line-status :error "The period ends before it starts.")
     (:snapshot "period")
     ;; Another click corrects the day.
     ,(click-object 'clim3-demo-typed-input::day
		    'clim3-demo-typed-input::date 31)
     (:snapshot "objects")
     (:key #\Return)
     ,(check-entries '("ada.abel" "2026-12-28 to 2026-12-31") '("ada.adler" 70))
     ;; What is missing is asked for.
     ,@(type-events "rem")
     (:key #\Return)
     (:snapshot "argument")
     ,@(type-events "no.1")
     (:key #\Return)
     ,(check-entries '("ada.abel" "2026-12-28 to 2026-12-31"))
     (:snapshot "entries")
     ,@(type-events "pay x")
     (:key #\Esc)
     ,(check-line "")
     ;; There is nothing left to give up.
     (:key #\Esc)
     ,(check (lambda (demo) (is (not (null demo))))))))

(test typed-input.default
  (run-script
   'clim3-demo-typed-input:typed-input
   `(,(click-event 'clim3-demo-typed-input::set-limit)
     (:snapshot "default")
     (:key #\Return)
     ,(check (lambda (demo) (is (= 500 (clim3-demo-typed-input::limit demo)))))
     ,(click-event 'clim3-demo-typed-input::set-limit)
     ,@(type-events "900")
     (:key #\Return)
     ,(check (lambda (demo) (is (= 900 (clim3-demo-typed-input::limit demo)))))
     ;; Giving up.
     ,(click-event 'clim3-demo-typed-input::set-limit)
     ,@(type-events "9")
     (:key #\Esc)
     ,(check (lambda (demo) (is (= 900 (clim3-demo-typed-input::limit demo)))))
     ;; The line still has the focus.
     ,@(type-events "pay")
     ,(check-line "pay"))))

(test typed-input.unknown-person
  (run-script
   'clim3-demo-typed-input:typed-input
   `(,@(type-events "pay zoe")
     ,(check-line-status :error "Nobody has the name zoe."))))

(defun calendars ()
  (find-zones-if (lambda (zone) (typep zone 'clim3-application::picker-zone))))

(defun check-calendar (shown-p)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (eq shown-p (not (null (calendars))))))))

(defun zones-in-calendar (predicate)
  (let ((zones '()))
    (labels ((walk (zone)
	       (when (funcall predicate zone)
		 (push zone zones))
	       (clim3-ext:map-over-children #'walk zone)))
      (mapc #'walk (calendars)))
    (nreverse zones)))

(defun click-date (date)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-on
		    (first (zones-in-calendar
			    (lambda (zone)
			      (and (typep zone 'clim3:presentation)
				   (typep (clim3:gem zone)
					  'clim3-demo-typed-input::day)
				   (= date (clim3-demo-typed-input::date
					    (clim3:gem zone))))))))))))

;;; INDEX is 0 for the month before, and 1 for the next one.
(defun turn-month (index)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-on
		    (elt (zones-in-calendar
			  (lambda (zone) (typep zone 'clim3-gadgets:button)))
			 index))))))

;;; It is always the same day in this test.
(test typed-input.calendar
  (let ((clim3-demo-typed-input::*today-function*
	  (lambda ()
	    (clim3-demo-typed-input::find-day "2026-12-24"))))
    (try-calendar)))

(defun try-calendar ()
  (run-script
   'clim3-demo-typed-input:typed-input
   `(,@(type-events "book-leave ada.abel ")
     ,(check-calendar nil)
     (:key :f4)
     ,(check-calendar t)
     (:snapshot "calendar-today")
     ,(turn-month 1)
     (:snapshot "calendar")
     ,(click-date 30)
     ,(check-line "book-leave ada.abel 2027-01-30 ")
     ,@(type-events "to ")
     (:key :f4)
     ,(turn-month 1)
     ,(turn-month 1)
     ,(turn-month 1)
     ,(turn-month 0)
     ,(click-date 2)
     (:snapshot "calendar-end")
     (:key #\Esc)
     ,(check-calendar nil)
     (:key #\Return)
     ,(check-entries '("ada.abel" "2027-01-30 to 2027-02-02")))))

(test typed-input.weekdays
  (is (= 3 (clim3-demo-typed-input::weekday
	    (clim3-demo-typed-input::find-day "2026-12-24"))))
  (is (= 1 (clim3-demo-typed-input::weekday
	    (clim3-demo-typed-input::find-day "2000-02-29"))))
  (is (= 4 (clim3-demo-typed-input::weekday
	    (clim3-demo-typed-input::find-day "1999-12-31")))))

(defun check-asked (asked-p)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (eq asked-p (not (null clim3-application::*dialog*)))))))

;;; The dialog has what is in the line, and the user goes on where it ends.
(test typed-input.command-dialog
  (run-script
   'clim3-demo-typed-input:typed-input
   `(,@(type-events "book-leave ada.abel 2026-12-24")
     (:key #\Return :meta)
     ,(check-asked t)
     (:snapshot "command-dialog")
     (:key #\Esc)
     ,(check-asked nil)
     ,(check-line "book-leave ada.abel 2026-12-24")
     (:key #\Return :meta)
     ,@(type-events " to ")
     ,(click-object 'clim3-demo-typed-input::day
		    'clim3-demo-typed-input::date 26)
     (:snapshot "command-dialog-end")
     (:key #\Return)
     ,(check-asked nil)
     ,(check-entries '("ada.abel" "2026-12-24 to 2026-12-26"))
     ,(check-line ""))))
