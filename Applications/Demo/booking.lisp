(cl:in-package #:clim3-demo-booking)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Somebody goes on vacation, and others take over the work.  The number
;;; of the others decides how many fields there are, nobody can be their own
;;; substitute, and the days are checked together.
;;; The dialog is at the edge of the window, so the people and the days
;;; that the demo shows can be clicked on.

(define-demo booking
    (;; The most recent one first.
     (%bookings :initform '() :accessor bookings)
     (%board :initform (clim3:wrap) :reader board))
  :title "Booking"
  :group :input
  :documentation "Fields that depend on each other, and a check of the days."
  :commands (book-vacation)
  :keystrokes (((#\n) book-vacation)))

(defclass booking-entry ()
  ((%person :initarg :person :reader person-of)
   (%start :initarg :start :reader start-of)
   (%end :initarg :end :reader end-of)
   (%half-days-p :initarg :half-days-p :reader half-days-p)
   (%substitutes :initarg :substitutes :reader substitutes)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The dialog.

(defparameter *most-substitutes* 3)

(defun substitute-id (index)
  (list :substitute index))

(defun substitute-field (index)
  (let ((person (clim3:field-value :person)))
    (clim3:field (substitute-id index)
		 `(clim3:satisfying :type member-of-staff
				    :predicate ,(lambda (other)
						  (not (eq other person))))
		 :prompt (format nil "Substitute ~d" (1+ index)))))

(defun booking-fields ()
  (list (clim3:field :person 'member-of-staff :prompt "Person")
	(clim3:field :start 'calendar-day :prompt "First day")
	(clim3:field :end 'calendar-day :prompt "Last day")
	(clim3:field :half-days-p 'boolean :prompt "Half days")
	(clim3:field :count `(integer :low 0 :high ,*most-substitutes*)
		     :prompt "Substitutes" :style :slider :default 0)
	(loop for index below (clim3:field-value :count 0)
	      collect (substitute-field index))))

(defun chosen-substitutes (value-of)
  (loop for index below (funcall value-of :count)
	collect (funcall value-of (substitute-id index))))

;;; Return a list of complaints, each with the ids of its fields.
(defun complain-about-booking ()
  (let ((substitutes (chosen-substitutes #'clim3:field-value)))
    (append
     (if (< (day-number (clim3:field-value :end))
	    (day-number (clim3:field-value :start)))
	 '(("The last day is before the first one." :end))
	 '())
     (loop for (person . others) on substitutes
	   for index from 0
	   when (member person others)
	     collect (list "Each substitute has to be somebody else."
			   (substitute-id
			    (+ index 1 (position person others))))))))

(clim3:define-command book-vacation ()
  (multiple-value-bind (values done-p)
      (clim3:accepting-values (:title "Book a vacation" :place :edge
			       :check #'complain-about-booking)
	(booking-fields))
    (when done-p
      ;; GETF does not find an id that is a list.
      (flet ((value-of (id)
	       (loop for (name value) on values by #'cddr
		     when (equal name id)
		       return value)))
	(let ((demo (current-demo)))
	  (push (make-instance 'booking-entry
		  :person (value-of :person)
		  :start (value-of :start) :end (value-of :end)
		  :half-days-p (value-of :half-days-p)
		  :substitutes (chosen-substitutes #'value-of))
		(bookings demo))
	  (show-bookings demo))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones.

(defun booking-text (booking)
  (flet ((text (object)
	   (clim3:present-to-string object t)))
    (format nil "~a: ~a to ~a~:[~;, half days~]~@[, for them: ~{~a~^, ~}~]"
	    (text (person-of booking))
	    (text (start-of booking)) (text (end-of booking))
	    (half-days-p booking)
	    (mapcar #'text (substitutes booking)))))

(defun list-zone (zones)
  (clim3:vscroll
   (clim3:vbox (loop for zone in zones
		     collect (clim3:vsnug
			      (clim3:left (clim3:border 3 zone)))))))

(defun show-bookings (demo)
  (setf (clim3:child (board demo))
	(list-zone (loop for booking in (bookings demo)
			 collect (label (booking-text booking))))))

(defun object-zone (object type)
  (make-instance 'clim3:standard-presentation
    :gem object
    :type (clim3:ptype type)
    :content (label (clim3:present-to-string object type))))

(defun column (title zone)
  (clim3:vbox* (heading title) (clim3:vbrick 6) (clim3:sponge zone)))

(defun object-column (title objects type)
  (clim3:hbrick
   120
   (column title (list-zone (loop for object in objects
				  collect (object-zone object type))))))

(defmethod make-zone ((demo booking))
  (show-bookings demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Book a vacation" 'book-vacation))
    (clim3:vbrick 12)
    (clim3:sponge
     (clim3:hbox*
      (object-column "People" (shown-people) 'member-of-staff)
      (clim3:hbrick 20)
      (object-column "Days" (shown-days) 'calendar-day)
      (clim3:hbrick 20)
      (clim3:sponge (column "Vacations" (board demo))))))))
