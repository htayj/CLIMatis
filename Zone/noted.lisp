(cl:in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Which zones need not be asked whether they have changed.
;;;
;;; A method of an application can look at anything, so by default a zone
;;; is asked about its look and has its children laid out each time that
;;; its window is updated.  This is not necessary if the class of the zone
;;; has been declared, which means that a zone is marked whenever something
;;; that is called for it would do or return something else.
;;;
;;; This is only true of that class itself.  A subclass can have a method on
;;; any function that the methods of its superclass call, so it is asked
;;; until somebody has declared it as well.  The methods are nevertheless
;;; looked at, because one can be added to a class that has been declared.

;;; The functions that a port calls in order to find out what to display, and
;;; those that their methods call in turn, unless their names are internal.
;;; The systems CLIM3-PAINT and CLIM3-TEXT add more of them.
(defvar *display-functions*
  (list #'clim3-ext:impose-child-layouts
	#'clim3:children #'clim3:child
	#'clim3-ext:map-over-children
	#'clim3-ext:map-over-children-top-to-bottom
	#'clim3-ext:map-over-children-bottom-to-top
	#'clim3-ext:child-scale #'clim3-ext:scale
	#'clim3:hpos #'clim3:vpos #'clim3:width #'clim3:height))

;;; The functions that the layout of a zone calls for its children, and those
;;; that tell which children are visible.  If a child has a method of its
;;; own, then what the layout does with the child can be different each time.
;;; A sprawl that has been computed is remembered until the zone is marked,
;;; so the functions that compute it are not here.  Neither is BASELINE, but
;;; the zones that align their children know when it can be different.
(defvar *child-functions*
  (list #'(setf clim3-ext:hpos) #'(setf clim3-ext:vpos)
	#'(setf clim3-ext:width) #'(setf clim3-ext:height)
	#'clim3:hpos #'clim3:vpos #'clim3:width #'clim3:height
	#'clim3:hsprawl #'clim3:vsprawl
	#'clim3:depth #'clim3-ext:scale))

;;; Maps each class that has been declared to T.
(defvar *declared-classes* (clim3-runtime:make-shared-table #'eq))

;;; Contains those that have been declared for everything that a display calls.
;;; The value is T, or :ANY-FUNCTION if it does not matter for the look of a
;;; zone which function a slot contains.
(defvar *declared-zone-classes* (clim3-runtime:make-shared-table #'eq))

(defvar *noted-methods* (clim3-runtime:make-shared-table #'eq))

;;; Special variables that the methods look at, and functions without
;;; arguments that return what they look at otherwise.
(defvar *noted-variables* '())

;;; What has been found out about a class.  An answer is :UNKNOWN until
;;; somebody has asked.
(defstruct (answers (:copier nil))
  (declared-p nil :read-only t)
  (declared-zone-p nil :read-only t)
  (display :unknown)
  (child :unknown)
  ;; Elements of the form (FUNCTION . ANSWER).
  (functions '()))

;;; Maps a class to its answers.  Several threads read this table at any
;;; time, and a lock for each zone in a window would take more time than
;;; everything else that is done for the zone here.  So nobody modifies a
;;; table that others can see: a new class makes a new table.  When two
;;; threads do that at the same time, one class is asked for again.
(defvar *known-answers* (make-hash-table :test #'eq))

(defun add-answers (class)
  (let ((answers (make-answers
		  :declared-p (gethash class *declared-classes*)
		  :declared-zone-p (gethash class *declared-zone-classes*)))
	(old-table *known-answers*)
	(new-table (make-hash-table :test #'eq)))
    (maphash (lambda (class answers)
	       (setf (gethash class new-table) answers))
	     old-table)
    (setf (gethash class new-table) answers)
    (setf *known-answers* new-table)
    answers))

(defun answers-for (class)
  (or (values (gethash class *known-answers*))
      (add-answers class)))

;;; This is incremented when a zone can be asked in vain although nothing
;;; has marked it.
(defvar *definition-count* (make-counter))

(defun clim3-ext:definition-count ()
  (counter-value *definition-count*))

(defun forget-answers ()
  (count-up *definition-count*)
  (setf *known-answers* (make-hash-table :test #'eq)))

;;; Several systems remember what they have found out about a class until a
;;; definition changes.  Each has a function here that forgets all of it, for
;;; whoever modifies the code in a way that nobody is told about.
(defvar *forgetting-functions* '(forget-answers))

(defun forget-everything-about-classes ()
  (mapc #'funcall *forgetting-functions*))

(defclass definition-watcher () ())

(defmethod closer-mop:update-dependent
    (metaobject (dependent definition-watcher) &rest arguments)
  (declare (ignore metaobject arguments))
  (forget-answers))

(defvar *definition-watcher* (make-instance 'definition-watcher))

(defun watch (metaobject)
  (closer-mop:add-dependent metaobject *definition-watcher*))

;;; The functions that have the zone, or the object that a zone contains, as
;;; their first argument.  For all others it is the last one that is required.
(defvar *object-first-functions* '())

(defun object-position (function)
  (if (member function *object-first-functions* :test #'eq)
      0
      (1- (length (closer-mop:generic-function-argument-precedence-order
		   function)))))

;;; Return the methods of FUNCTION that can be called for an object of the
;;; class CLASS, whatever the other arguments are.
(defun methods-for-class (function class)
  ;; A query for the current environment has no object to specialize on.
  (unless (closer-mop:generic-function-argument-precedence-order function)
    (return-from methods-for-class nil))
  (unless (closer-mop:class-finalized-p class)
    (closer-mop:finalize-inheritance class))
  (let ((precedence-list (closer-mop:class-precedence-list class))
	(position (object-position function)))
    (remove-if-not (lambda (method)
		     (let ((specializer (nth position
					     (closer-mop:method-specializers method))))
		       (if (typep specializer 'closer-mop:eql-specializer)
			   (typep (closer-mop:eql-specializer-object specializer)
				  class)
			   (member specializer precedence-list :test #'eq))))
		   (closer-mop:generic-function-methods function))))

(defun compute-noted-p (function class)
  (watch function)
  (mapc #'watch (closer-mop:class-precedence-list class))
  (every (lambda (method) (gethash method *noted-methods*))
	 (methods-for-class function class)))

(defun noted-p (function class)
  (let* ((answers (answers-for class))
	 (entry (assoc function (answers-functions answers) :test #'eq)))
    (if (null entry)
	(let ((answer (compute-noted-p function class)))
	  (push (cons function answer) (answers-functions answers))
	  answer)
	(cdr entry))))

(defun display-noted-p (class)
  (let* ((answers (answers-for class))
	 (answer (answers-display answers)))
    (if (eq answer :unknown)
	(setf (answers-display answers)
	      (loop for function in *display-functions*
		    always (noted-p function class)))
	answer)))

(defun declared-p (class)
  (answers-declared-p (answers-for class)))

(defun declared-zone-class-p (class)
  (answers-declared-zone-p (answers-for class)))

;;; Return true if the class of OBJECT and every method of FUNCTIONS that can
;;; be called for it have been declared.
(defun clim3-ext:methods-noted-p (object &rest functions)
  (let ((class (class-of object)))
    (and (declared-p class)
	 (loop for function in functions
	       always (noted-p function class)))))

;;; Return true if OBJECT, which a zone contains and which has an influence
;;; on its look, always answers the same.  A class has a method if this also
;;; depends on what the object contains.
(defgeneric clim3-ext:object-noted-p (object))

(defmethod clim3-ext:object-noted-p (object)
  (let ((class (class-of object)))
    (and (declared-p class)
	 (display-noted-p class))))

(defmethod clim3-ext:object-noted-p ((object null))
  t)

;;; Return true if ZONE is marked whenever the display has to change.  A
;;; class has a method if this also depends on something else that its zones
;;; look at.  The answer can only change when ZONE is marked.
(defgeneric clim3-ext:changes-noted-p (zone))

(defmethod clim3-ext:changes-noted-p (zone)
  (let ((class (class-of zone)))
    (and (declared-zone-class-p class)
	 (display-noted-p class))))

(defmethod clim3-ext:changes-noted-p :around (zone)
  (and (has-marks-p zone)
       (call-next-method)))

;;; Declare that the methods that exist now for the classes with the names
;;; CLASS-NAMES only do or return something else when the zone has been
;;; given to NOTE-CHANGED, or to a function of the library that modifies it,
;;; or when one of VARIABLES has another value.  FUNCTIONS are the other
;;; generic functions with one argument that these methods call, for
;;; instance for a gadget that the zone is a part of.  ANY-FUNCTION-P says
;;; that the look is the same whichever function a slot contains.
(defun clim3-ext:declare-changes-noted
    (class-names
     &key (functions (append *display-functions* *child-functions*)
	   functions-p)
       (variables '())
       any-function-p)
  (loop for name in class-names
	for class = (find-class name)
	do (setf (gethash class *declared-classes*) t)
	   (unless functions-p
	     (setf (gethash class *declared-zone-classes*)
		   (if any-function-p :any-function t)))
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
  (cons (clim3-ext:definition-count)
	(loop for variable in *noted-variables*
	      collect (if (symbolp variable)
			  (symbol-value variable)
			  (funcall variable)))))

;;; A sprawl that was computed is kept, so a new definition of what computes it
;;; would not show.  This is incremented for each of them, and it is one of the
;;; things that sizes are measured with.  A zone that has never been in a window
;;; does not know what it was measured with, and it keeps its sprawls.
(defvar *size-definition-count* (make-counter))

(defun size-definition-count ()
  (counter-value *size-definition-count*))

(defclass size-watcher () ())

(defmethod closer-mop:update-dependent
    (generic-function (dependent size-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (count-up *size-definition-count*))

(defvar *size-watcher* (make-instance 'size-watcher))

(defun watch-sizes (&rest functions)
  (dolist (function functions)
    (closer-mop:add-dependent function *size-watcher*)))

;;; Some zones place their children in order to compute their own sprawls.
(watch-sizes #'clim3-ext:compute-hsprawl #'clim3-ext:compute-vsprawl
	     #'clim3-ext:compute-vsprawl-for-width
	     #'clim3-ext:compute-height-depends-on-width-p
	     #'clim3-ext:impose-child-layouts)

;;; The methods that every zone has.  They only look at slots, and whoever
;;; modifies those marks the zone.  An application can add others for the
;;; same classes, so these are remembered when the library has been loaded.
(defvar *plain-methods* '())

(defun remember-plain-methods ()
  (setf *plain-methods*
	(loop with class = (find-class 'clim3:standard-zone)
	      for function in *child-functions*
	      append (methods-for-class function class)))
  (forget-answers))

(defun compute-child-noted-p (class)
  (mapc #'watch *child-functions*)
  (mapc #'watch (closer-mop:class-precedence-list class))
  (loop with declared-p = (declared-zone-class-p class)
	for function in *child-functions*
	always (loop for method in (methods-for-class function class)
		     always (or (member method *plain-methods* :test #'eq)
				(and declared-p
				     (gethash method *noted-methods*))))))

;;; Return true if what the layout of the parent does with CHILD only depends
;;; on what CHILD is marked for.
(defgeneric clim3-ext:child-noted-p (child)
  (:method (child)
    (let* ((class (class-of child))
	   (answers (answers-for class))
	   (answer (answers-child answers)))
      (if (eq answer :unknown)
	  (setf (answers-child answers) (compute-child-noted-p class))
	  answer))))

;;; Return true if the children of ZONE need not be laid out unless ZONE is
;;; marked, as far as they are concerned.  The second value is false if some
;;; child can not tell ZONE that it is marked.
(defun children-noted-p (zone)
  (let ((noted-p t)
	(connected-p t))
    (clim3-ext:map-over-children
     (lambda (child)
       (unless (and (has-marks-p child)
		    (eq (clim3-ext:parent child) zone))
	 (setf connected-p nil))
       (when (and noted-p (not (clim3-ext:child-noted-p child)))
	 (setf noted-p nil)))
     zone)
    (values noted-p connected-p)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding a change that has not been noted.

;;; When this is true, then everything in a window is looked at even if
;;; nothing has been marked, and an error is signaled if something is
;;; different.  This is for testing a class that has been declared by
;;; means of DECLARE-CHANGES-NOTED, and it takes a lot of time.
;;;
;;; Two things are not found.  A zone with an unknown look is painted each
;;; time, so a change inside it that would have painted nothing goes
;;; unnoticed.  And an update after which zones are still marked, because
;;; something is changed again in each round, is not compared at all.
(defvar clim3-ext:*check-noted-changes-p* nil)

;;; ASPECT is one of :PLACE, :SIZE, :SCALE, :APPEARANCE, :KIND, :CHILDREN,
;;; and :PARENT.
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
