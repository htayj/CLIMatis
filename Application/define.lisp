(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macro DEFINE-APPLICATION.
;;;
;;; The macro defines a class of paned applications, and methods on
;;; MAKE-PANE, MAKE-LAYOUT, PANE-NAMES and LAYOUT-NAMES.
;;;
;;; In the form of a layout, the name of each pane is a variable, and that
;;; includes the panes of the superclasses that this macro has defined.  Its
;;; value is what PANE-SLOT returns.  If there is a class in between that
;;; DEFCLASS defines, then that class must exist when the macro is expanded.

;;; For each class that DEFINE-APPLICATION has defined, a list of its direct
;;; superclasses and of the names of its own panes.  The macro needs it when
;;; the classes do not exist yet.
(defvar *application-definitions* (make-hash-table :test #'eq :synchronized t))

(defun note-application-definition (name superclasses pane-names)
  (setf (gethash name *application-definitions*)
	(cons superclasses pane-names)))

(defun direct-superclass-names (class-name)
  (let ((class (find-class class-name nil)))
    (if (null class)
	'()
	(mapcar #'class-name (closer-mop:class-direct-superclasses class)))))

;;; Return the names of all panes of the class with the name CLASS-NAME that
;;; are known when a macro is expanded.
(defun known-pane-names (class-name)
  (destructuring-bind (superclasses . pane-names)
      (or (gethash class-name *application-definitions*)
	  (list (direct-superclass-names class-name)))
    (reduce #'union (mapcar #'known-pane-names superclasses)
	    :initial-value pane-names)))

(defparameter *application-options*
  '(:panes :layouts :command-table :title :icon :size :background
    :default-initargs :documentation :metaclass))

(defun check-application-options (name options)
  (loop for (option . more) on options
	do (unless (and (consp option)
			(member (first option) *application-options*))
	     (error "~s is not an option of an application, in the definition ~
		     of ~s."
		    option name))
	   (when (member (first option) more :key #'first)
	     (error "The option ~s occurs more than once in the definition of ~
		     ~s."
		    (first option) name))))

(defun check-specifications (name kind specifications)
  (loop for (specification . more) on specifications
	do (unless (and (consp specification)
			(symbolp (first specification))
			(not (null (first specification)))
			(consp (rest specification)))
	     (error "~s does not specify a ~a, in the definition of ~s."
		    specification kind name))
	   (when (member (first specification) more :key #'first)
	     (error "The definition of ~s has more than one ~a ~s."
		    name kind (first specification)))))

(defun check-pane-specification (name specification)
  (destructuring-bind (pane-name form &rest options) specification
    (when (constantp pane-name)
      (error "The constant ~s can not be the name of a pane, in the ~
	      definition of ~s."
	     pane-name name))
    (unless (if (eq form :display)
		(or (= (length options) 1)
		    (and (= (length options) 3)
			 (eq (second options) :redisplay)
			 (member (third options) '(:command :explicit))))
		(null options))
      (error "~s does not specify a pane, in the definition of ~s."
	     specification name))))

(defun pane-form (specification)
  (destructuring-bind (form &optional function redisplay (when :command))
      (rest specification)
    (declare (ignore redisplay))
    (if (eq form :display)
	`(make-instance 'display-pane
	   :display-function ,function :redisplay ',when)
	form)))

(defun application-initargs (name options)
  (flet ((initarg (option form)
	   (if (null (assoc option options))
	       '()
	       (list option form)))
	 (option-value (option)
	   (second (assoc option options))))
    (let ((initargs (append (initarg :command-table
				     `(load-time-value
				       ,(option-value :command-table)))
			    (initarg :title (option-value :title))
			    (initarg :icon (option-value :icon))
			    (initarg :size
				     `(list ,@(rest (assoc :size options))))
			    (initarg :background (option-value :background))
			    (rest (assoc :default-initargs options)))))
      (if (loop for (initarg) on initargs by #'cddr
		  thereis (eq initarg :title))
	  initargs
	  (list* :title `(clim3:command-label ',name) initargs)))))

(defmacro clim3:define-application (name superclasses slots &rest options)
  (check-type name (and symbol (not null)))
  (check-application-options name options)
  (let* ((panes (rest (assoc :panes options)))
	 (layouts (rest (assoc :layouts options)))
	 (pane-names (mapcar #'first panes))
	 (superclasses (if (member 'clim3:paned-application superclasses)
			   superclasses
			   (append superclasses '(clim3:paned-application))))
	 (variables (union pane-names
			   (reduce #'union
				   (mapcar #'known-pane-names superclasses)))))
    (check-specifications name "pane" panes)
    (check-specifications name "layout" layouts)
    (loop for specification in panes
	  do (check-pane-specification name specification))
    (loop for (layout-name . forms) in layouts
	  do (unless (= (length forms) 1)
	       (error "The layout ~s of ~s must have one form."
		      layout-name name)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
	 (note-application-definition ',name ',superclasses ',pane-names))
       (defclass ,name ,superclasses ,slots
	 (:default-initargs ,@(application-initargs name options))
	 ,@(remove-if-not (lambda (option)
			    (member (first option)
				    '(:documentation :metaclass)))
			  options))
       (defmethod clim3-ext:pane-names append ((application ,name))
	 ',pane-names)
       (defmethod clim3-ext:layout-names append ((application ,name))
	 ',(mapcar #'first layouts))
       ,@(loop for specification in panes
	       collect `(defmethod clim3-ext:make-pane
			    ((application ,name)
			     (pane-name (eql ',(first specification))))
			  ,(pane-form specification)))
       ,@(loop for (layout-name form) in layouts
	       collect `(defmethod clim3-ext:make-layout
			    ((application ,name)
			     (layout-name (eql ',layout-name)))
			  (let ,(loop for variable in variables
				      collect `(,variable
						(clim3-ext:pane-slot
						 ',variable)))
			    (declare (ignorable ,@variables))
			    ,form)))
       ',name)))
