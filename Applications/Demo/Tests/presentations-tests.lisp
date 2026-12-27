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
     ,(click-number 160 'clim3-demo-presentations::hours)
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
     ,(check-text "Left button: Describe Emil; drag Emil to a department.   Right button: Menu")
     (:snapshot "documentation")
     (:press 3)
     (:release 3)
     (:snapshot "menu")
     ;; Nobody has been transferred yet, so the last entry does nothing.
     (:key :up)
     ,(check-text "Undo the last transfer")
     (:key #\Return)
     (:move 1 639)
     ,(check-text "Transfer: choose a department")
     ;; Another command takes the place of the transfer.
     ,(click-event 'clim3-demo-presentations::describe-anything)
     ,(click-number 120 'clim3-demo-presentations::hours)
     ,(check-text "This is the object 120.")
     (:move 1 639)
     ,(check-text "Click on a person")
     ,(department-event "Workshop")
     ,(check-text "Workshop has three members."))))

;;; The menu has what is good for the request first.
(test presentations.menu-while-asking
  (run-script
   'clim3-demo-presentations:presentations
   `((:key #\t)
     ,(click-person "Ada")
     ,(department-event "Workshop")
     (:key #\s)
     (:move 1 639)
     ,(check-text "Set Salary: choose a person")
     (:call ,(lambda (demo)
	       (list (list* :move (rest (click-on
					 (find-presentation
					  (find-person demo "Ada")
					  'clim3-demo-presentations::person)))))))
     (:press 3)
     (:release 3)
     (:snapshot "menu-while-asking")
     (:key :end)
     (:key #\Return)
     ,(check-text "Ada now works in Research.")
     ,(check (lambda (demo)
	       (is (null (clim3-demo-presentations::last-transfer demo))))))))

;;; Drag the person NAME to the department DEPARTMENT, or to the blank area if
;;; that is NIL.  Leave the button down.
(defun drag-person-events (name department)
  (list `(:call ,(lambda (demo)
		   (let ((zone (find-presentation
				(find-person demo name)
				'clim3-demo-presentations::person)))
		     (list (list* :move (rest (click-on zone))) '(:press 1)))))
	`(:call ,(lambda (demo)
		   (if (null department)
		       (list '(:move 600 500))
		       (multiple-value-bind (hpos vpos)
			   (zone-origin (find-presentation
					 (find-department demo department)
					 'clim3-demo-presentations::department))
			 (list `(:move ,(+ hpos 80) ,(+ vpos 14)))))))))

(test presentations.dragging
  (run-script
   'clim3-demo-presentations:presentations
   `(,@(drag-person-events "Ada" "Workshop")
     ,(check-text "Move Ada to Workshop")
     (:snapshot "dragging")
     (:release 1)
     (:snapshot "dropped")
     ,(check-text "Ada now works in Workshop.")
     ;; Nothing accepts Emil here.
     ,@(drag-person-events "Emil" nil)
     ,(check-text "Nothing accepts Emil here")
     (:snapshot "dragging-nowhere")
     (:release 1)
     ,(check-text "Ada now works in Workshop.")
     ;; The user gives up.
     ,@(drag-person-events "Emil" "Workshop")
     (:key #\Esc)
     (:release 1)
     ,(check-text "Ada now works in Workshop.")
     ;; Without a movement, it is a click.
     ,(click-person "Emil")
     ,(check-text "Emil earns 4100 for 120 hours."))))

;;; The request comes before the zone.  While a department is asked for,
;;; the name of a person stands for the department around it, and
;;; otherwise for the person.
(test presentations.innermost-request-wins
  (flet ((check-highlighted (type name)
	   (check (lambda (demo)
		    (let ((zone (clim3-framebuffer::highlighted-zone
				 (script-entry *script-port*))))
		      (is (eq (clim3:gem zone)
			      (if (eq type :person)
				  (find-person demo name)
				  (find-department demo name)))))))))
    (run-script
     'clim3-demo-presentations:presentations
     `(,(click-person "Vera")
       ,(check-text "Vera earns 4400 for 160 hours.")
       ,(check-highlighted :person "Vera")
       (:key #\t)
       ,(click-person "Ada")
       (:call ,(lambda (demo)
		 (list (list* :move (rest (click-on
					   (find-presentation
					    (find-person demo "Vera")
					    'clim3-demo-presentations::person)))))))
       ,(check-highlighted :department "Workshop")
       ,(check-text "Left button: Use Workshop")
       (:snapshot "innermost-request")
       (:press 1)
       (:release 1)
       ,(check-text "Ada now works in Workshop.")))))

;;; Check that the demo asks for what STRING says, or for nothing if it is
;;; empty.
(defun question-pane ()
  (first (find-zones-if (lambda (zone) (typep zone 'clim3:prompt-pane)))))

(defun check-request-line (string)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (equal string
		      (clim3-application::shown-text (question-pane)))))))

;;; The question is near the button, also while the pointer is on it, and it
;;; is not asked in another pane at the bottom of the window.
(defun check-question-is-near (action string)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (let ((text (first (zones-inside (question-pane) 'clim3-text:text))))
	     (is (equal string (clim3-text:chars text)))
	     (is (null (find-zones-if
			(lambda (zone)
			  (typep zone 'clim3-application::typein)))))
	     (multiple-value-bind (hpos vpos) (zone-origin text)
	       (multiple-value-bind (action-hpos action-vpos)
		   (zone-origin (find-action-zone action))
		 (is (< (abs (- hpos action-hpos)) 400))
		 (is (< (abs (- vpos action-vpos)) 100))))))))

;;; What can be typed has a field at the bottom of the window with the
;;; question above it, and then no pane repeats the question.
(defun typeins ()
  (find-zones-if (lambda (zone) (typep zone 'clim3-application::typein))))

(defun check-question-is-with-the-field (string)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (equal "" (clim3-application::shown-text (question-pane))))
	   (is (= 1 (length (find-texts string))))
	   (is (= 1 (length (typeins))))
	   (let ((texts (zones-inside (first (typeins)) 'clim3-text:text))
		 (fields (zones-inside (first (typeins))
				       'clim3-application::interactor-field)))
	     (is (= 1 (length fields)))
	     (let ((text (find string texts :key #'clim3-text:chars
					    :test #'equal)))
	       (is (not (null text)))
	       (is (< (nth-value 1 (zone-origin text))
		      (nth-value 1 (zone-origin (first fields))))))))))

(defun check-nothing-is-asked ()
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (null (typeins)))
	   (is (equal "" (clim3-application::shown-text (question-pane)))))))

(test presentations.question-near-the-command
  (loop for (width height) in '((900 640) (5120 1440))
	do (run-script
	    'clim3-demo-presentations:presentations
	    `(,(check-request-line "")
	      ,(click-event 'clim3-demo-presentations::set-salary)
	      ,(check-question-is-near
		'clim3-demo-presentations::set-salary
		"Set Salary: choose a person")
	      ,(click-person "Vera")
	      ,(check-question-is-with-the-field
	        "Set Salary: choose a salary")
	      (:key #\Esc)
	      ,(check-nothing-is-asked)
	      ,(check-header "Set Salary was given up."))
	    :width width :height height)))

;;; A click on a person describes that person.  The command that waited
;;; for a salary is given up, and the demo says so.
(test presentations.command-takes-the-place
  (run-script
   'clim3-demo-presentations:presentations
   `((:key #\s)
     ,(click-person "Vera")
     ,(click-person "Ada")
     ,(check-header
       "Ada earns 5200 for 160 hours.  Set Salary was given up.")
     ,(check-nothing-is-asked)
     ,(click-person "Emil")
     ,(check-header "Emil earns 4100 for 120 hours.")
     ;; The same command again is not worth a word.
     (:key #\s)
     ,(click-event 'clim3-demo-presentations::set-salary)
     ,(check-header "Emil earns 4100 for 120 hours.")
     ,(click-event 'clim3-demo-presentations::transfer)
     ,(check-header "Set Salary was given up.")
     ,(check-request-line "Transfer: choose a person"))))

(test presentations.control-z
  (run-script
   'clim3-demo-presentations:presentations
   `(,(check-dimmed 'clim3-demo-presentations::undo-transfer t)
     (:key #\t)
     ,(click-person "Ada")
     ,(department-event "Workshop")
     ,(check-dimmed 'clim3-demo-presentations::undo-transfer nil)
     (:key #\z :control)
     ,(check-text "Ada now works in Research."))))
