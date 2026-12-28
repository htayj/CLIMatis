(cl:in-package #:clim3-demo-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo gadgets
    (;; The gadgets that the first toggle enables and disables.
     (%gadgets :initform '() :accessor gadgets)
     ;; A WRAP that contains a text about what happened last.
     (%report :initform (clim3:wrap) :reader report))
  :title "Gadgets"
  :group :input
  :page-width 1100
  :page-height 490
  :documentation "Click, drag, turn the wheel, or use the tab key, the arrow keys, and space."
  :commands (set-size describe-planet)
  :keystrokes (((#\p) describe-planet)))

(defun report-text (demo control &rest arguments)
  (setf (clim3:children (report demo))
	(clim3:left (label (apply #'format nil control arguments)))))

;;; Return a function that reports what the user has done to a gadget.
;;; LABEL is a function that returns the text for a value.
(defun reporter (demo name &optional (label #'princ-to-string))
  (lambda (gadget value)
    (declare (ignore gadget))
    (report-text demo "~a: ~{~a~^, ~}" name
		 (cond ((null value) '("nothing"))
		       ((consp value) (mapcar label value))
		       (t (list (funcall label value)))))))

(defun zone-label (hours)
  (format nil "UTC~:[~@d~;~]" (zerop hours) hours))

(defun add-gadget (demo gadget)
  (push gadget (gadgets demo))
  gadget)

(defun section (title zone)
  (clim3:vbox* (heading title) (clim3:vbrick 6) zone))

;;; Return ZONE with its natural size at the left edge.
(defun at-left (zone)
  (clim3:vsnug (clim3:left zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Toggles and boxes.

(defun enable-gadgets (demo enabled-p)
  (loop for gadget in (gadgets demo)
	do (setf (clim3-gadgets:enabled-p gadget) enabled-p))
  (report-text demo "The other gadgets are ~:[disabled~;enabled~]." enabled-p))

(defun toggles-zone (demo)
  (clim3:vbox*
   (at-left (clim3-gadgets:toggle
	     "Enable the other gadgets"
	     :value t
	     :on-change (lambda (toggle enabled-p)
			  (declare (ignore toggle))
			  (enable-gadgets demo enabled-p))))
   (at-left (add-gadget demo
			(clim3-gadgets:toggle
			 "Wrap long lines"
			 :on-change (lambda (toggle wrap-p)
				      (declare (ignore toggle))
				      (report-text
				       demo "Long lines are~:[ not~;~] wrapped."
				       wrap-p)))))))

;;; Option panes take little room, also for a long list.
(defun options-zone (demo)
  (clim3:hbox*
   (section "Quality"
	    (at-left (add-gadget demo
				 (clim3-gadgets:option-pane
				  '(:draft :normal :best)
				  :value :normal
				  :label #'string-capitalize
				  :on-change (reporter demo "Quality"
						       #'string-capitalize)))))
   (clim3:hbrick 24)
   (section "Time zone"
	    (at-left (add-gadget demo
				 (clim3-gadgets:option-pane
				  (loop for hours from -12 to 14 collect hours)
				  :value 0
				  :label #'zone-label
				  :on-change (reporter demo "Time zone"
						       #'zone-label)))))
   (clim3:sponge)))

;;; The gadget hears of numbers and not of texts.
(defun typed-zone (demo)
  (at-left (add-gadget demo
		       (clim3:typed-field
			'(integer :low 1 :high 100)
			:value 12
			:on-change (reporter demo "Number")
			:on-activate (reporter demo "Number, finally")))))

(defun boxes-zone (demo)
  (clim3:hbox*
   (section "Sound"
	    (at-left (add-gadget demo
				 (clim3-gadgets:radio-box
				  '(:mono :stereo :surround)
				  :value :stereo
				  :label #'string-capitalize
				  :on-change (reporter demo "Sound"
						       #'string-capitalize)))))
   (section "Days"
	    (at-left (add-gadget demo
				 (clim3-gadgets:check-box
				  '("Monday" "Wednesday" "Friday")
				  :value '("Friday")
				  :test #'equal
				  :on-change (reporter demo "Days")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sliders.  The first one executes a command when the button is
;;; released, and the second one reports each value on the way.

(clim3:define-command set-size ((size integer))
  (report-text (current-demo) "The size is ~d." size))

(defun sliders-zone (demo)
  (clim3:vbox*
   (clim3:vsnug (add-gadget demo
			    (clim3-gadgets:slider
			     :min 0 :max 20 :step 5 :value 10 :label "Size"
			     :show-value t
			     :on-change '(set-size clim3:?))))
   (clim3:vbrick 6)
   (clim3:vsnug (add-gadget demo
			    (clim3-gadgets:slider
			     :min -1 :max 1 :step 1/100 :value 0 :label "Balance"
			     :show-value t
			     :on-drag (reporter demo "Balance")
			     :on-change (reporter demo "Balance, finally"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A table in a scroller.  The zone of a row is a presentation of a
;;; planet, so that a click anywhere in the row gives the planet to a
;;; command that asks for one.

(defclass planet ()
  ((%name :initarg :name :reader name)
   (%diameter :initarg :diameter :reader diameter)))

(defparameter *planets*
  (loop for (name diameter) in '(("Mercury" 4879) ("Venus" 12104)
				 ("Earth" 12756) ("Mars" 6792)
				 ("Jupiter" 142984) ("Saturn" 120536)
				 ("Uranus" 51118) ("Neptune" 49528))
	collect (make-instance 'planet :name name :diameter diameter)))

(defparameter *row-color* (clim3:make-color 1.0 1.0 1.0))

(defparameter *lit-row-color* (clim3:make-color 1.0 0.9 0.6))

(defclass planet-row (clim3:opaque clim3:presentation)
  ()
  (:default-initargs :color *row-color*))

(defmethod clim3:highlight ((zone planet-row))
  (setf (clim3:color zone) *lit-row-color*))

(defmethod clim3:unhighlight ((zone planet-row))
  (setf (clim3:color zone) *row-color*))

(clim3:define-command describe-planet ((planet planet))
  (report-text (current-demo) "The diameter of ~a is ~d km."
	       (name planet) (diameter planet)))

(defun planets-zone (demo)
  (clim3:vbox*
   (toolbar (add-gadget demo (command-button "Describe a planet"
					     'describe-planet)))
   (clim3:vbrick 22 (clim3:prompt-pane))
   (panel
    (clim3-gadgets:scroller
     (clim3:table (loop for planet in *planets*
			collect (list (clim3:border 5 (label (name planet)))
				      (clim3:border
				       5 (label (format nil "~d km"
							(diameter planet))))))
		  :columns '((:align :left :min-width 110) (:align :right))
		  :row-zone (lambda (index)
			      (make-instance 'planet-row
				:gem (nth index *planets*))))
     :horizontal nil)
    *row-color*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The list.

(defparameter *item-count* 2000)

(defun list-zone (demo)
  (add-gadget demo
	      (clim3-gadgets:list-box
	       (loop for number from 1 to *item-count* collect number)
	       :mode :some
	       :value '(3)
	       :label (lambda (number) (format nil "~:(~r~)" number))
	       :on-change (lambda (list-box numbers)
			    (declare (ignore list-box))
			    (report-text demo "~d number~:p selected~@[, the first is ~d~]."
					 (length numbers) (first numbers))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo gadgets))
  (report-text demo "Nothing has happened yet.")
  (clim3:border
   16
   (clim3:vbox*
    (clim3:hbox*
     (clim3:hframe
      0 400 nil
      (clim3:vbox*
       (section "Toggles" (toggles-zone demo))
       (clim3:vbrick 14)
       (boxes-zone demo)
       (clim3:vbrick 14)
       (section "Sliders" (sliders-zone demo))
       (clim3:vbrick 14)
       (section "A table in a scroller" (planets-zone demo))))
     (clim3:hbrick 24)
     (clim3:hframe
      0 400 nil
      (clim3:vbox*
       (options-zone demo)
       (clim3:vbrick 14)
       (section "A field for a number from 1 to 100"
		(typed-zone demo))
       (clim3:vbrick 14)
       (section "A list, also with the shift and control keys"
		(list-zone demo)))))
    (clim3:vbrick 12)
    (clim3:vbrick 34 (panel (clim3:border 6 (report demo)))))))
