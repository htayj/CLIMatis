(cl:in-package #:clim3-demo-presentations)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The model.

(defclass department ()
  ((%name :initarg :name :reader name)
   (%members :initarg :members :accessor members)))

(defclass person ()
  ((%name :initarg :name :reader name)
   (%pay :initarg :pay :accessor pay)
   (%time-worked :initarg :time-worked :reader time-worked)))

(defun make-departments ()
  (flet ((person (name pay time-worked)
	   (make-instance 'person
	     :name name :pay pay :time-worked time-worked)))
    (list (make-instance 'department
	    :name "Research"
	    :members (list (person "Ada" 5200 160) (person "Emil" 4100 120)))
	  (make-instance 'department
	    :name "Workshop"
	    :members (list (person "Ingrid" 3900 150) (person "Tomas" 3600 80)
			   (person "Vera" 4400 160))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Presentation types.  Salaries and hours are both integers, but one
;;; is not accepted in the place of the other.

(clim3:define-presentation-type salary (clim3:integer-type) ())

(clim3:define-presentation-type hours (clim3:integer-type) ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo presentations
    ((%departments :initform (make-departments) :accessor departments)
     (%staff-wrap :initform (clim3:wrap) :reader staff-wrap)
     (%documentation-wrap :initform (clim3:wrap) :reader documentation-wrap))
  :title "Presentations"
  :group :input
  :documentation "Choose a command, then click on what it asks for."
  :commands (describe-anything set-salary transfer)
  :keystrokes (((#\d) describe-anything)
	       ((#\s) set-salary)
	       ((#\t) transfer)))

(defun department-of (person demo)
  (find-if (lambda (department) (member person (members department)))
	   (departments demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; How objects are shown.  The text of an object is used in the line at
;;; the bottom of the window.

(defmethod clim3:unparse (type (object person) stream view)
  (declare (ignore type view))
  (write-string (name object) stream))

(defmethod clim3:unparse (type (object department) stream view)
  (declare (ignore type view))
  (write-string (name object) stream))

(defmethod clim3:unparse ((type hours) object stream view)
  (declare (ignore view))
  (format stream "~d h" object))

(defmethod clim3:presentation-content (type object (view presentations))
  (clim3:border 3 (label (clim3:present-to-string object type view))))

(defun cell (width zone)
  (clim3:hbrick width (clim3:left zone)))

;;; The presentation of a department contains those of its members.
(defmethod clim3:presentation-content
    (type (object department) (view presentations))
  (declare (ignore type))
  (clim3:border
   8
   (clim3:vbox
    (cons (heading (name object))
	  (loop for person in (members object)
		collect (clim3:hbox*
			 (cell 90 (clim3:present person :view view))
			 (cell 70 (clim3:present (pay person)
						 :type 'salary :view view))
			 (cell 70 (clim3:present (time-worked person)
						 :type 'hours :view view))
			 (clim3:sponge)))))))

(defun show-staff (demo)
  (setf (clim3:children (staff-wrap demo))
	(clim3:vbox
	 (loop for department in (departments demo)
	       collect (clim3-gadgets:framed
			(clim3:present department :view demo))
	       collect (clim3:vbrick 10)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command describe-anything (object)
  (show-message
   (typecase object
     (person (format nil "~a earns ~d for ~d hours."
		     (name object) (pay object) (time-worked object)))
     (department (format nil "~a has ~r member~:p."
			 (name object) (length (members object))))
     (t (format nil "This is the object ~s." object)))))

(clim3:define-command set-salary ((person person) (pay salary))
  (setf (pay person) pay)
  (show-staff (current-demo))
  (show-message (format nil "~a now earns ~d." (name person) pay)))

(clim3:define-command transfer ((person person) (department department))
  (let* ((demo (current-demo))
	 (old (department-of person demo)))
    (setf (members old) (remove person (members old)))
    (setf (members department) (append (members department) (list person)))
    (show-staff demo)
    (show-message (format nil "~a now works in ~a."
			  (name person) (name department)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Translators.  Without a command, a person or a department can be
;;; clicked on directly.  Where a person is asked for, a department stands
;;; for its first member.

(defmacro define-description-translator (name type)
  `(clim3:define-translator ,name (,type clim3:command)
       (:documentation (lambda (object stream)
			 (format stream "Describe ~a" (name object))))
     (object)
     `(describe-anything ,object)))

(define-description-translator describe-person person)

(define-description-translator describe-department department)

(clim3:define-translator transfer-person (person clim3:command)
    (:gesture :menu
     :documentation (lambda (person stream)
		      (format stream "Transfer ~a" (name person))))
  (person)
  `(transfer ,person clim3:?))

(clim3:define-translator first-member (department person)
    (:tester #'members
     :documentation (lambda (department stream)
		      (format stream "~a, the first of ~a"
			      (name (first (members department)))
			      (name department))))
  (department)
  (first (members department)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The line at the bottom says what the buttons do, or what is asked
;;; for.

(defparameter *button-names*
  '((:select "Left button") (:describe "Middle button")
    (:menu "Right button")))

(defun documentation-text (entries)
  (cond ((null entries)
	 "Click on a person or on a department, or choose a command.")
	((stringp entries)
	 entries)
	(t
	 (format nil "~{~a: ~a~^.   ~}"
		 (loop for (gesture string) in entries
		       collect (or (second (assoc gesture *button-names*))
				   gesture)
		       collect string)))))

(defmethod clim3:note-pointer-documentation
    (application (view presentations) entries)
  (declare (ignore application))
  (setf (clim3:children (documentation-wrap view))
	(clim3:left (label (documentation-text entries)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones.

(defun number-column (title type numbers demo)
  (clim3:vbox
   (cons (heading title)
	 (loop for number in numbers
	       collect (cell 110 (clim3:present number :type type
						       :view demo))))))

(defmethod make-zone ((demo presentations))
  (show-staff demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Describe" 'describe-anything)
	     (command-button "Set salary" 'set-salary)
	     (command-button "Transfer" 'transfer)
	     (label "Escape gives up."))
    (clim3:vbrick 12)
    (clim3:sponge
     (clim3:hbox*
      (clim3:hbrick 320 (clim3:top (staff-wrap demo)))
      (clim3:hbrick 30)
      (clim3:top (number-column "Salaries" 'salary '(3000 4000 5000) demo))
      (clim3:top (number-column "Hours" 'hours '(3000 4000 5000) demo))
      (clim3:sponge)))
    (clim3:vbrick 8)
    (clim3:vbrick 24 (panel (documentation-wrap demo)
			    (clim3-gadgets:background-color
			     clim3-gadgets:*theme*))))))
