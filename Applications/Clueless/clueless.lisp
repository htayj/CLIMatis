(cl:in-package #:clueless)

;;; A presentation of an object, which is inspected when clicked on.

(defclass inspection-view () ())

(defparameter *inspection-view* (make-instance 'inspection-view))

(defmethod clim3:presentation-content (type object (view inspection-view))
  (declare (ignore type))
  (clim3-text:text (let ((*print-circle* t)) (format nil "~s" object))
		   nil nil :rendition 'clim3:fixed-pitch))

(defun make-inspectable-object-zone (object)
  (clim3:present object :view *inspection-view*))

(clim3:define-command inspect-item (object)
  (push object (stack clim3:*application*)))

(clim3:define-command last-item ()
  (let ((application clim3:*application*))
    (unless (null (rest (stack application)))
      (pop (stack application)))))

(defparameter *command-table*
  (clim3:make-command-table
   :commands '(inspect-item last-item clim3:quit)
   :keystrokes '((((#\q)) clim3:quit)
		 (((#\l)) last-item))))

(clim3:define-translator inspect-this (t clim3:command)
    (:command-table *command-table* :documentation "Inspect this object")
  (object)
  `(inspect-item ,object))

;;; The first row is the same for all objects. Keep the labels outside
;;; the presentations so clicking a value still returns the object.

(defgeneric inspect-object (object))

(defun attribute-row (name value)
  (clim3:hbox*
   (clim3:hbrick 100 (clim3-text:text name nil nil :rendition 'clim3:strong-emphasis))
   (make-inspectable-object-zone value)
   (clim3:sponge)))

(defmethod inspect-object ((object t))
  (attribute-row "Class:" (class-of object)))

(defmethod inspect-object ((object symbol))
  (clim3:vbox*
   (call-next-method)
   (clim3:vbrick 5)
   (attribute-row "Name:" (symbol-name object))
   (clim3:vbrick 5)
   (attribute-row "Package:" (symbol-package object))
   (clim3:sponge)))

(defmethod inspect-object ((object cons))
  (clim3:vbox*
   (call-next-method)
   (clim3:vbrick 5)
   (clim3:left (clim3-text:text "Elements: " nil nil :rendition 'clim3:strong-emphasis))
   (clim3:vbox
    (loop for element in object
	  collect (clim3:hbox* (make-inspectable-object-zone element) (clim3:sponge))))))

(defmethod inspect-object ((object standard-object))
  (clim3:vbox*
   (call-next-method)
   (clim3:vbrick 5)
   (clim3:vbox
    (loop for slot in (closer-mop:class-slots (class-of object))
	  for name = (closer-mop:slot-definition-name slot)
	  collect (clim3:hbox*
		   (make-inspectable-object-zone name)
		   (clim3:hbrick 20)
		   (if (slot-boundp object name)
		       (make-inspectable-object-zone (slot-value object name))
		       (clim3-text:text "Unbound slot" nil nil :rendition 'clim3:emphasis))
		   (clim3:sponge))))))

;;; The application.

(clim3:define-application clueless ()
  (;; The objects that have been inspected. The first one is shown.
   ;; The stack is popped when the key `l' is hit.
   (%stack :initarg :stack :accessor stack))
  (:command-table *command-table*)
  (:panes (object :display (lambda (application)
			     (inspect-object (first (stack application))))))
  (:layouts (default (clim3-gadgets:surround (clim3-gadgets:scroller object))))
  (:size 800 500))

(defun inspect (object &key port)
  (clim3:run-application (make-instance 'clueless :stack (list object))
			 :port port))
