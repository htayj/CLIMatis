(cl:in-package #:clim3-demo-test)

(in-suite :gadgets)

(define-standard-tests clim3-demo-gadgets:gadgets)

(defun gadget-report (demo)
  (clim3-text::chars
   (clim3:children (clim3:children (clim3-demo-gadgets::report demo)))))

(defun check-report (string)
  (check (lambda (demo) (is (equal string (gadget-report demo))))))

(defun find-text-zone (string)
  (or (first (find-zones-if (lambda (zone)
			      (and (typep zone 'clim3-text:text)
				   (equal (clim3-text::chars zone) string)))))
      (error "There is no text ~s in the window." string)))

;;; Return an event that clicks on the last zone that shows STRING.  What is
;;; on top is the last one.
(defun click-text (string)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (let ((zones (remove-if-not
			   (lambda (zone)
			     (string= string (clim3-text::chars zone)))
			   (find-texts string))))
	       (is (not (null zones)) "The text ~s is not shown." string)
	       (list (click-on (first (last zones))))))))

(defun find-gadget (demo type &optional (index 0))
  (nth index (remove-if-not (lambda (gadget) (typep gadget type))
			    (reverse (clim3-demo-gadgets::gadgets demo)))))

(test gadgets.boxes
  (run-script 'clim3-demo-gadgets:gadgets
	      `(,(click-text "Wrap long lines")
		,(check-report "Long lines are wrapped.")
		(:key #\Space)
		,(check-report "Long lines are not wrapped.")
		,(click-text "Mono")
		,(check-report "Sound: Mono")
		(:key :down)
		(:key :down)
		,(check-report "Sound: Surround")
		,(click-text "Monday")
		,(check-report "Days: Monday, Friday")
		,(click-text "Friday")
		,(click-text "Monday")
		,(check-report "Days: nothing")
		(:snapshot "boxes"))))

(test gadgets.option-panes
  (run-script 'clim3-demo-gadgets:gadgets
	      `(,(click-text "Normal")
		(:snapshot "option-pane")
		,(click-text "Best")
		,(check-report "Quality: Best")
		(:snapshot "option-pane-chosen")
		;; The pane has kept the focus.
		(:key #\Space)
		(:key :up)
		(:key #\Return)
		,(check-report "Quality: Normal")
		(:key #\Tab)
		(:key :down)
		(:key :end)
		(:snapshot "option-pane-long")
		(:key #\Return)
		,(check-report "Time zone: UTC+14")
		(:key #\Space)
		(:key #\Esc)
		,(check-report "Time zone: UTC+14"))))

(test gadgets.sliders
  (run-script 'clim3-demo-gadgets:gadgets
	      `(,(drag-bar-event (lambda (demo)
				   (find-gadget demo 'clim3-gadgets:slider))
				 1000)
		,(check-report "The size is 20.")
		(:key :left)
		,(check-report "The size is 15.")
		,(drag-bar-event (lambda (demo)
				   (find-gadget demo 'clim3-gadgets:slider 1))
				 -1000 :release-p nil)
		,(check-report "Balance: -1")
		(:release 1)
		,(check-report "Balance, finally: -1"))))

(test gadgets.list
  (run-script 'clim3-demo-gadgets:gadgets
	      `(,(click-text "Two")
		,(check-report "1 number selected, the first is 2.")
		(:key :down :shift)
		(:key :down :shift)
		,(check-report "3 numbers selected, the first is 2.")
		(:snapshot "list")
		(:key :end)
		,(check-report "1 number selected, the first is 2000.")
		(:snapshot "end-of-list")
		,(check (lambda (demo)
			  (declare (ignore demo))
			  (find-text-zone "Two Thousand")
			  nil)))))

;;; While the command waits for a planet, the table can be scrolled.  A
;;; gadget that executes a command takes the place of the waiting one.
(test gadgets.planets
  (dolist (start `((:key #\p) ,(click-event 'clim3-demo-gadgets::describe-planet)))
    (run-script 'clim3-demo-gadgets:gadgets
		`(,start
		  (:call ,(lambda (demo)
			    (is (clim3-gadgets:active-p
				 (find-gadget demo 'clim3-gadgets:slider)))
			    (is (clim3-gadgets:active-p
				 (find-gadget demo 'clim3-gadgets:list-box)))
			    (list (list* :move (rest (click-on
						      (find-text-zone "Venus")))))))
		  (:snapshot "waiting-for-a-planet")
		  ,@(loop repeat 6 collect '(:press 5))
		  ,(click-text "Neptune")
		  ,(check-report "The diameter of Neptune is 49528 km.")
		  (:key #\p)
		  (:key #\Esc)
		  ,(check-report "The diameter of Neptune is 49528 km.")
		  (:key #\p)
		  ,(drag-bar-event (lambda (demo)
				     (find-gadget demo 'clim3-gadgets:slider))
				   1000)
		  ,(check-report "The size is 20.")
		  ,(click-text "Venus")
		  ,(check-report "The size is 20.")))))

(test gadgets.disabled
  (let ((before nil))
    (run-script 'clim3-demo-gadgets:gadgets
		`((:move 0 0)
		  ,(check (lambda (demo)
			    (declare (ignore demo))
			    (setf before (current-frame))))
		  ,(click-text "Enable the other gadgets")
		  ,(check-report "The other gadgets are disabled.")
		  (:snapshot "disabled")
		  ,(click-text "Mono")
		  ,(click-text "Two")
		  ,(click-text "Wrap long lines")
		  ,(drag-bar-event (lambda (demo)
				     (find-gadget demo 'clim3-gadgets:slider))
				   1000)
		  ,(click-event 'clim3-demo-gadgets::describe-planet)
		  ,(check-report "The other gadgets are disabled.")
		  ,(check (lambda (demo)
			    (declare (ignore demo))
			    (is (= 1 (length clim3-ext:*input-context*)))
			    (is (not (equalp before (current-frame))))))
		  ,(click-text "Enable the other gadgets")
		  ,(check-report "The other gadgets are enabled.")
		  ,(click-text "Mono")
		  ,(check-report "Sound: Mono")))))

(test gadgets.question
  (run-script 'clim3-demo-gadgets:gadgets
	      `(,(click-event 'clim3-demo-gadgets::describe-planet)
		,(check-question-is-near
		  'clim3-demo-gadgets::describe-planet
		  "Describe Planet: choose a planet.  Escape gives up.")
		,(check-not-cut
		  "Describe Planet: choose a planet.  Escape gives up."
		  "Describe a planet")
		(:snapshot "question")
		(:key #\Esc)
		,(check-header "Describe Planet was given up."))))

(test gadgets.sliders-show-their-values
  (run-script 'clim3-demo-gadgets:gadgets
	      `(,(check-not-cut "10" "0.00")
		(:snapshot "slider-values"))))
