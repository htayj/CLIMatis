(cl:in-package #:clim3-demo-test)

(in-suite :presentations)

(define-standard-tests clim3-demo-presentations:presentations)

(defun find-person (demo name)
  (find name (reduce #'append (clim3-demo-presentations::departments demo)
		     :key #'clim3-demo-presentations::members)
	:key #'clim3-demo-presentations::name :test #'string=))

(defun find-department (demo name)
  (find name (clim3-demo-presentations::departments demo)
	:key #'clim3-demo-presentations::name :test #'string=))

;;; Return the last zone that presents GEM as a member of TYPE.
(defun find-presentation (gem type)
  (or (first (last (find-zones-if
		    (lambda (zone)
		      (and (typep zone 'clim3:presentation)
			   (not (typep zone 'clim3:action))
			   (eql gem (clim3:gem zone))
			   (typep (clim3:presentation-label zone)
				  (class-of (clim3:ptype type))))))))
      (error "~s is not presented as ~s." gem type)))

(defun click-person (name)
  `(:call ,(lambda (demo)
	     (list (click-on (find-presentation
			      (find-person demo name)
			      'clim3-demo-presentations::person))))))

;;; Click on the name of the department, where there is no person.
(defun department-event (name)
  `(:call ,(lambda (demo)
	     (multiple-value-bind (hpos vpos)
		 (zone-origin (find-presentation
			       (find-department demo name)
			       'clim3-demo-presentations::department))
	       (list `(:click ,(+ hpos 4) ,(+ vpos 4)))))))

(defun click-number (number type)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-on (find-presentation number type))))))

(defun check-text (string)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (plusp (length (find-texts string)))
	       "The text ~s is not shown." string))))

(defun check-pay (name pay)
  (check (lambda (demo)
	   (is (= pay (clim3-demo-presentations::pay (find-person demo name)))))))

;;; A number is only a salary if it is presented as one.
(test presentations.types
  (run-script
   'clim3-demo-presentations:presentations
   `((:key #\s)
     ,(check-text "Set Salary: choose a person")
     ,(click-number 4000 'clim3-demo-presentations::salary)
     ,(check-pay "Ada" 5200)
     ,(click-person "Ada")
     (:move 1 639)
     ,(check-text "Set Salary: choose a salary")
     (:snapshot "asking")
     ,(click-number 4000 'clim3-demo-presentations::hours)
     ,(check-pay "Ada" 5200)
     ,(click-number 4000 'clim3-demo-presentations::salary)
     ,(check-pay "Ada" 4000)
     ,(check-text "Ada now earns 4000."))))

;;; The innermost presentation that is good for the request counts.
(test presentations.nested
  (flet ((check-department (person department)
	   (check (lambda (demo)
		    (is (eq (find-department demo department)
			    (clim3-demo-presentations::department-of
			     (find-person demo person) demo)))))))
    (run-script
     'clim3-demo-presentations:presentations
     `((:key #\t)
       ,(click-person "Ada")
       ,(check-department "Ada" "Research")
       ,(department-event "Workshop")
       ,(check-department "Ada" "Workshop")
       (:snapshot "transferred")
       ;; A department stands for its first member.
       (:key #\t)
       ,(department-event "Research")
       ,(department-event "Workshop")
       ,(check-department "Emil" "Workshop")))))

(test presentations.translators
  (run-script
   'clim3-demo-presentations:presentations
   `(,(click-person "Emil")
     ,(check-text "Emil earns 4100 for 120 hours.")
     ,(check-text "Left button: Describe Emil.   Right button: Transfer Emil")
     (:snapshot "documentation")
     (:press 3)
     (:release 3)
     (:move 1 639)
     ,(check-text "Transfer: choose a department")
     ;; Another command takes the place of the transfer.
     ,(click-event 'clim3-demo-presentations::describe-anything)
     ,(click-number 3000 'clim3-demo-presentations::hours)
     ,(check-text "This is the object 3000.")
     (:move 1 639)
     ,(check-text "Click on a person")
     ,(department-event "Workshop")
     ,(check-text "Workshop has three members."))))

;;; The innermost zone that does something wins, even if what it does is for
;;; an outer request and a zone around it is good for the inner one.
(test presentations.innermost-zone-wins
  (run-script
   'clim3-demo-presentations:presentations
   `((:key #\t)
     ,(click-person "Ada")
     ,(click-person "Vera")
     ,(check-text "Vera earns 4400 for 160 hours.")
     (:move 1 639)
     ,(check-text "Click on a person"))))
