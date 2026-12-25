(cl:in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Which zones need not be asked whether they have changed.
;;;
;;; A method of an application can look at anything, so by default a zone
;;; is asked about its look and has its children laid out each time that
;;; its window is updated.  This is not necessary if every method that is
;;; called for the zone is NOTED, which means that a zone is marked
;;; whenever the method would do or return something else.

;;; The functions that a port calls in order to find out what to display.
;;; The zone is the last argument that is required.
;;; The system CLIM3-PAINT adds the functions for painting.
(defvar *display-functions*
  (list #'clim3-ext:impose-child-layouts
	#'clim3:children #'clim3:child
	#'clim3-ext:map-over-children
	#'clim3-ext:map-over-children-top-to-bottom
	#'clim3-ext:map-over-children-bottom-to-top
	#'clim3-ext:child-scale #'clim3-ext:scale
	#'clim3:hpos #'clim3:vpos #'clim3:width #'clim3:height))

;;; The functions that the layout of a zone calls for its children.  If a
;;; child has a method of its own, then what the layout does with the child
;;; can be different each time.
(defparameter *child-functions*
  (list #'(setf clim3-ext:hpos) #'(setf clim3-ext:vpos)
	#'(setf clim3-ext:width) #'(setf clim3-ext:height)
	#'clim3:hsprawl #'clim3:vsprawl))

(defvar *noted-methods* (make-hash-table :test #'eq :synchronized t))

;;; Special variables that the methods look at, and functions without
;;; arguments that return what they look at otherwise.
(defvar *noted-variables* '())

;;; Maps a class to a list of elements of the form (THING . ANSWER), where
;;; THING is a function or one of the lists of functions above.
(defvar *known-answers* (make-hash-table :test #'eq :synchronized t))

;;; This is incremented when a zone can be asked in vain although nothing
;;; has marked it.
(defvar *definition-count* 0)

(defun forget-answers ()
  (incf *definition-count*)
  (clrhash *known-answers*))

(defclass definition-watcher () ())

(defmethod sb-mop:update-dependent
    (metaobject (dependent definition-watcher) &rest arguments)
  (declare (ignore metaobject arguments))
  (forget-answers))

(defvar *definition-watcher* (make-instance 'definition-watcher))

(defun watch (metaobject)
  (sb-mop:add-dependent metaobject *definition-watcher*))

;;; Return the methods of FUNCTION for a zone of the class CLASS, and as a
;;; second value false if that depends on more than the class.
(defun methods-for-class (function class)
  (let ((argument-count (length (sb-mop:generic-function-argument-precedence-order
				 function))))
    (sb-mop:compute-applicable-methods-using-classes
     function
     (append (make-list (1- argument-count) :initial-element (find-class 't))
	     (list class)))))

(defun compute-noted-p (function class)
  (watch function)
  (mapc #'watch (sb-mop:class-precedence-list class))
  (multiple-value-bind (methods certain-p) (methods-for-class function class)
    (and certain-p
	 (every (lambda (method) (gethash method *noted-methods*)) methods))))

(defun noted-p (thing class)
  (let ((entry (assoc thing (gethash class *known-answers*) :test #'eq)))
    (if (null entry)
	(let ((answer (if (listp thing)
			  (every (lambda (function) (noted-p function class))
				 thing)
			  (compute-noted-p thing class))))
	  (push (cons thing answer) (gethash class *known-answers*))
	  answer)
	(cdr entry))))

;;; Return true if every method of FUNCTIONS that can be called for OBJECT
;;; has been declared.
(defun clim3-ext:methods-noted-p (object &rest functions)
  (let ((class (class-of object)))
    (loop for function in functions
	  always (noted-p function class))))

;;; Return true if ZONE is marked whenever the display has to change.  A
;;; class has a method if this also depends on something else that its zones
;;; look at.  The answer can only change when ZONE is marked.
(defgeneric clim3-ext:changes-noted-p (zone))

(defmethod clim3-ext:changes-noted-p (zone)
  (noted-p *display-functions* (class-of zone)))

(defmethod clim3-ext:changes-noted-p :around (zone)
  (and (typep zone 'clim3-ext:update-mixin)
       (call-next-method)))

;;; Declare that the methods that exist now for the classes with the names
;;; CLASS-NAMES only do or return something else when the zone has been
;;; given to NOTE-CHANGED, or to a function of the library that modifies it,
;;; or when one of VARIABLES has another value.  FUNCTIONS are the other
;;; generic functions with one argument that these methods call, for
;;; instance for a gadget that the zone is a part of.
(defun clim3-ext:declare-changes-noted
    (class-names
     &key (functions (append *display-functions* *child-functions*))
       (variables '()))
  (loop for name in class-names
	for class = (find-class name)
	do (unless (sb-mop:class-finalized-p class)
	     (sb-mop:finalize-inheritance class))
	   (loop for function in functions
		 do (loop for method in (methods-for-class function class)
			  do (setf (gethash method *noted-methods*) t))))
  (loop for variable in variables
	do (pushnew variable *noted-variables*))
  (forget-answers)
  class-names)

;;; Two lists that are EQUAL if and only if nothing has happened that is not
;;; told to the zones.
(defun display-environment ()
  (cons *definition-count*
	(loop for variable in *noted-variables*
	      collect (if (symbolp variable)
			  (symbol-value variable)
			  (funcall variable)))))

;;; Return true if the children of ZONE need not be laid out unless ZONE is
;;; marked, as far as they are concerned.  The second value is false if some
;;; child can not tell ZONE that it is marked.
(defun children-noted-p (zone)
  (let ((known-class nil)
	(noted-p t)
	(connected-p t))
    (clim3-ext:map-over-children
     (lambda (child)
       (let ((class (class-of child)))
	 (unless (eq class known-class)
	   (setf known-class class)
	   (unless (typep child 'clim3-ext:update-mixin)
	     (setf connected-p nil))
	   (unless (noted-p *child-functions* class)
	     (setf noted-p nil)))
	 (unless (eq (clim3-ext:parent child) zone)
	   (setf connected-p nil))))
     zone)
    (values noted-p connected-p)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding a change that has not been noted.

;;; When this is true, then everything in a window is looked at even if
;;; nothing has been marked, and an error is signaled if something is
;;; different.  This is for testing a class that has been declared by
;;; means of DECLARE-CHANGES-NOTED, and it takes a lot of time.
(defvar clim3-ext:*check-noted-changes-p* nil)

;;; ASPECT is one of :PLACE, :SIZE, :SCALE, :APPEARANCE, :CHILDREN, and
;;; :PARENT.
(define-condition clim3-ext:change-not-noted (error)
  ((%zone :initarg :zone :reader clim3-ext:change-not-noted-zone)
   (%aspect :initarg :aspect :reader clim3-ext:change-not-noted-aspect))
  (:report
   (lambda (condition stream)
     (let ((zone (clim3-ext:change-not-noted-zone condition)))
       (format stream "The ~(~a~) of the zone ~s, which has the class ~s,~@
		       is different, but neither ~s nor any function that~@
		       modifies a zone has been called for it."
	       (clim3-ext:change-not-noted-aspect condition)
	       zone (class-name (class-of zone)) 'clim3-ext:note-changed)))))
