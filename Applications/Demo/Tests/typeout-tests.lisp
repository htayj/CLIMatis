(cl:in-package #:clim3-demo-test)

(in-suite :typeout)

(define-standard-tests clim3-demo-typeout:typeout)

(defun shown-instances (class)
  (find-zones-if (lambda (zone) (typep zone class))))

;;; Check whether there is a question at the bottom and a list at the top.
(defun check-edges (question-p list-p)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (eq question-p
		   (not (null (shown-instances 'clim3-application::typein)))))
	   (is (eq list-p
		   (not (null (shown-instances 'clim3-application::typeout)))))
	   (is (eq (or question-p list-p)
		   (not (null (shown-instances 'clim3-ext:layer))))))))

(defun check-loans (&rest expected)
  (check (lambda (demo)
	   (is (equal expected
		      (loop for loan in (clim3-demo-typeout::loans demo)
			    collect (list (clim3-demo-typeout::name
					   (clim3-demo-typeout::tool-of loan))
					  (clim3-demo-typeout::name
					   (clim3-demo-typeout::neighbour-of
					    loan)))))))))

(defun check-question (type)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (typep (clim3:input-context-type (first clim3-ext:*input-context*))
		      type)))))

(defun check-message (string)
  (check (lambda (demo)
	   (is (equal string (first (clim3-demo-typeout::events demo)))))))

(defun click-in-list (name)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-on
		    (find-if (lambda (zone)
			       (equal name (clim3-demo-typeout::name
					    (clim3:gem zone))))
			     (zones-inside
			      (first (shown-instances 'clim3-application::typeout))
			      'clim3:presentation)))))))

(test typeout.questions
  (run-script
   'clim3-demo-typeout:typeout
   `(,(check-edges nil nil)
     ,(click-event 'clim3-demo-typeout::lend)
     ,(check-edges t nil)
     (:snapshot "question")
     ,@(type-events "la")
     (:snapshot "names")
     ,@(type-events "w")
     (:key #\Return)
     ,(check-edges t nil)
     (:snapshot "second-question")
     ,@(type-events "Gw")
     (:key #\Return)
     ,(check-edges nil nil)
     ,(check-message "Gwen has the lawn mower.")
     (:snapshot "answered")
     ;; Clicking on the answer, and giving up.
     (:key #\l)
     ,(click-object 'clim3-demo-typeout::tool 'clim3-demo-typeout::name "axe")
     ,(check-edges t nil)
     ,(check-question 'clim3-demo-typeout::any-neighbour)
     (:key #\Esc)
     ,(check-edges nil nil)
     ,(check-loans '("lawn mower" "Gwen") '("router" "Finn") '("ladder" "Cleo")
		   '("drill" "Ada")))))

(test typeout.lists
  (run-script
   'clim3-demo-typeout:typeout
   `(,(click-event 'clim3-demo-typeout::show-loans)
     ,(check-edges nil t)
     (:snapshot "list")
     ;; The space bar does nothing else, and another key does.
     (:key #\Space)
     ,(check-edges nil nil)
     (:key #\s)
     (:key #\Esc)
     ,(check-edges nil nil)
     ,(check (lambda (demo) (is (not (null demo)))))
     (:key #\s)
     (:key #\l)
     ,(check-edges t nil)
     (:key #\Esc)
     ;; So does a click on something that the list does not cover.
     (:key #\s)
     ,(click-object 'clim3-demo-typeout::tool 'clim3-demo-typeout::name "hammer")
     ,(check-edges nil nil))))

(test typeout.answer-in-the-list
  (run-script
   'clim3-demo-typeout:typeout
   `(,(click-event 'clim3-demo-typeout::take-back)
     ,(check-edges t t)
     (:snapshot "list-and-question")
     ;; What is typed does not hide the list.
     ,@(type-events "l")
     ,(check-edges t t)
     ,(click-in-list "ladder")
     ,(check-edges nil nil)
     ,(check-loans '("router" "Finn") '("drill" "Ada"))
     (:key #\t)
     ,@(type-events "dr")
     (:key #\Return)
     ,(check-edges nil nil)
     ,(check-loans '("router" "Finn")))))

(test typeout.long-list
  (run-script
   'clim3-demo-typeout:typeout
   `(,(check (lambda (demo)
	       (dotimes (i 40)
		 (push (format nil "Event ~d." i) (clim3-demo-typeout::events demo)))))
     (:key #\h)
     (:snapshot "long-list")
     (:key #\Space)
     ,(check-edges nil t)
     (:snapshot "long-list-end")
     (:key :page-up)
     (:key :end)
     ,(check-edges nil t)
     (:key #\Space)
     ,(check-edges nil nil))))

;;; In a low window, the last tool can still be reached while a question is asked.
(test typeout.small-window
  (run-script
   'clim3-demo-typeout:typeout
   `((:resize 420 320)
     (:key #\l)
     ,(check-edges t nil)
     ,(check (lambda (demo)
	       (declare (ignore demo))
	       (clim3:scroll-into-view
		(find (find "hammer" clim3-demo-typeout::*tools*
			    :key #'clim3-demo-typeout::name :test #'equal)
		      (shown-instances 'clim3:presentation) :key #'clim3:gem))))
     (:snapshot "small-window")
     ,(click-object 'clim3-demo-typeout::tool 'clim3-demo-typeout::name "hammer")
     ,(check-question 'clim3-demo-typeout::any-neighbour)
     ,@(type-events "Gw")
     (:key #\Return)
     ,(check-edges nil nil)
     ,(check-message "Gwen has the hammer."))))

;;; The text says where a tool is that can not be chosen.
(test typeout.tool-that-is-not-there
  (run-script
   'clim3-demo-typeout:typeout
   `(,(click-event 'clim3-demo-typeout::lend)
     ,@(type-events "dr")
     (:key #\Return)
     (:snapshot "lent")
     ,(check-text "The drill is with Ada.")
     (:key #\Esc)
     ,(click-event 'clim3-demo-typeout::take-back)
     ,@(type-events "axe")
     (:key #\Return)
     ,(check-text "The axe is on the shelf."))))

(test typeout.click-on-a-tool
  (run-script
   'clim3-demo-typeout:typeout
   `(,(click-object 'clim3-demo-typeout::tool 'clim3-demo-typeout::name "hammer")
     ,(check-header "The hammer is on the shelf.")
     ,(check-edges nil nil))))

(test typeout.texts-are-not-cut
  (run-script
   'clim3-demo-typeout:typeout
   `(,(check-not-cut "Questions come at the bottom, and lists at the top.")
     (:key #\s)
     ,(check (lambda (demo)
	       (declare (ignore demo))
	       (let ((line (find-if
			    (lambda (line)
			      (string= "A click, Escape or Space closes this list."
				       (clim3-text:line-string line)))
			    (shown-instances 'clim3:paragraph))))
		 (is (not (null line)))
		 (unless (null line)
		   (is (= (clim3:width line) (visible-width line))))))))))
