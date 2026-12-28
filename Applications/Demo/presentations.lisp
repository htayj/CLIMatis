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
     ;; A list of the person who was transferred last and the department
     ;; before that, or NIL.
     (%last-transfer :initform nil :accessor last-transfer))
  :title "Presentations"
  :group :input
  :page-width 900
  :page-height 350
  :documentation "Choose a command and click on what it asks for, or drag a person."
  :command-table *command-table*
  :commands (describe-anything set-salary transfer undo-transfer)
  :keystrokes (((#\d) describe-anything)
	       ((#\s) set-salary)
	       ((#\t) transfer)
	       ((#\u) undo-transfer)
	       ((#\z :control) undo-transfer)))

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

(defun move-person (person department demo)
  (let ((old (department-of person demo)))
    (setf (members old) (remove person (members old)))
    (setf (members department) (append (members department) (list person)))
    (show-staff demo)
    (show-message (format nil "~a now works in ~a."
			  (name person) (name department)))))

(clim3:define-command transfer ((person person) (department department))
  (let ((demo (current-demo)))
    (setf (last-transfer demo) (list person (department-of person demo)))
    (move-person person department demo)))

(clim3:define-command undo-transfer ()
  (let ((demo (current-demo)))
    (destructuring-bind (person department) (shiftf (last-transfer demo) nil)
      (move-person person department demo))))

(defmethod clim3:command-enabled-p
    (application (view presentations) (command-name (eql 'undo-transfer)))
  (declare (ignore application))
  (not (null (last-transfer view))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Translators.  Without a command, a person or a department can be
;;; clicked on directly.  Where a person is asked for, a department stands
;;; for its first member.

(defmacro define-description-translator (name type)
  `(clim3:define-translator ,name (,type clim3:command)
       (:command-table *command-table*
	:documentation (lambda (object stream)
			 (format stream "Describe ~a" (name object))))
     (object)
     `(describe-anything ,object)))

(define-description-translator describe-person person)

(define-description-translator describe-department department)

(clim3:define-translator transfer-person (person clim3:command)
    (:command-table *command-table* :gesture nil
     :documentation (lambda (person stream)
		      (format stream "Transfer ~a" (name person))))
  (person)
  `(transfer ,person clim3:?))

(clim3:define-translator undo-transfer-in-menu (person clim3:command)
    (:command-table *command-table* :gesture nil
     :documentation "Undo the last transfer")
  (person)
  'undo-transfer)

;;; A person can also be dragged to a department.
(clim3:define-drag-translator drag-person (person department clim3:command)
    (:command-table *command-table*
     :documentation (lambda (person stream)
		      (format stream "drag ~a to a department" (name person)))
     :drop-documentation (lambda (person department stream)
			   (format stream "Move ~a to ~a"
				   (name person) (name department)))
     :destination-tester (lambda (person department)
			   (not (member person (members department)))))
    (person department)
  `(transfer ,person ,department))

;;; The right button shows everything that can be done.  Two of the
;;; translators above are only there.
(clim3:define-presentation-menu person-menu (person)
  :command-table *command-table*)

(clim3:define-presentation-menu department-menu (department)
  :command-table *command-table*)

(clim3:define-translator first-member (department person)
    (:command-table *command-table* :tester #'members
     :documentation (lambda (department stream)
		      (format stream "~a, the first of ~a"
			      (name (first (members department)))
			      (name department))))
  (department)
  (first (members department)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones.

(defun number-column (title type numbers demo)
  (clim3:vbox
   (cons (heading title)
	 (loop for number in numbers
	       collect (cell 110 (clim3:present number :type type
						       :view demo))))))

(defparameter *idle-text*
  "Click on a person or on a department, or choose a command.")

(defmethod make-zone ((demo presentations))
  (show-staff demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Describe" 'describe-anything)
	     (command-button "Set salary" 'set-salary)
	     (command-button "Transfer" 'transfer)
	     (command-button "Undo" 'undo-transfer)
	     (clim3:hbrick 380 (clim3:prompt-pane)))
    (clim3:vbrick 12)
    (clim3:sponge
     (clim3:hbox*
      (clim3:hbrick 320 (clim3:top-left (staff-wrap demo)))
      (clim3:hbrick 30)
      (clim3:hsnug
       (clim3:top (number-column "Salaries" 'salary '(3000 4000 5000) demo)))
      (clim3:hbrick 30)
      (clim3:hsnug
       (clim3:top (number-column "Hours" 'hours '(80 120 160) demo)))
      (clim3:sponge)))
    (clim3:vbrick 8)
    ;; This line says what the buttons do, or what is asked for.
    (clim3:vbrick 24 (panel (clim3:pointer-documentation-pane
			     :default *idle-text*)
			    (clim3-gadgets:background-color
			     clim3-gadgets:*theme*))))))
