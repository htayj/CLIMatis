(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DEMO.
;;;
;;; A demo is a view of the demo application.  Its class has the model
;;; of the demo in its slots.  A new instance is made each time the
;;; demo is started.

(defclass demo (clim3:view)
  ((%command-table :initarg :command-table :reader clim3:command-table)))

;;; Return a string to be shown on the button that starts the demo and
;;; in the header while the demo is running.  This function and GROUP
;;; are also called with an instance that has no slot initialized.
(defgeneric title (demo))

;;; Return one of the keyword symbols in *GROUPS*.
(defgeneric group (demo))

;;; Return the names of the commands that are specific to DEMO.
(defgeneric commands (demo))

;;; Return a list of elements of the form (KEYSTROKE ACTION).
(defgeneric keystrokes (demo))

;;; Return a new zone hierarchy for DEMO.  The hierarchy must accept
;;; any size.
(defgeneric make-zone (demo))

;;; Return the action that KEYSTROKE stands for, or NIL if it does not
;;; stand for any.  This function is not called for the keystroke
;;; (#\Esc), nor while an argument of a command is being acquired.
(defgeneric keystroke-action (demo keystroke))

(defmethod keystroke-action ((demo demo) keystroke)
  (second (assoc keystroke (keystrokes demo) :test #'equal)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The registry.

(defparameter *groups*
  '((:layout "Layout")
    (:graphics "Graphics")
    (:input "Input")
    (:games "Games")))

;;; The names of the demo classes, in the order of definition.
(defvar *demos* '())

(defun register-demo (name)
  (unless (member name *demos* :test #'eq)
    (setf *demos* (append *demos* (list name))))
  name)

;;; Return an instance of the demo class NAME that is only good for
;;; asking for its title and its group.
(defun demo-prototype (name)
  (allocate-instance (find-class name)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun check-demo-definition (name group commands keystrokes)
    (unless (member group '(:layout :graphics :input :games))
      (error "The group ~s of the demo ~s does not exist." group name))
    (loop for (nil action) in keystrokes
	  for command = (if (consp action) (first action) action)
	  do (unless (member command (list* 'back 'quit commands))
	       (error "A keystroke of the demo ~s uses the command ~s ~
		       which is not one of its commands."
		      name command)))))

;;; Define a class NAME that is a subclass of DEMO, and add it to the
;;; demos that the launcher shows.  SLOTS is a list of slot specifiers
;;; as for DEFCLASS.  COMMANDS is a list of names of commands to which
;;; BACK and QUIT are added.  KEYSTROKES is a list of elements of the
;;; form (KEYSTROKE ACTION).  COMMANDS and KEYSTROKES are not
;;; evaluated.  The first line of DOCUMENTATION is shown in the header
;;; while the demo is running.
(defmacro define-demo (name slots
		       &key (title (string-capitalize name)) group
			 documentation commands keystrokes)
  (check-demo-definition name group commands keystrokes)
  `(progn
     (defclass ,name (demo)
       ,slots
       (:default-initargs
	:command-table (make-instance 'clim3:list-command-table
			 :command-names '(,@commands back quit)))
       ,@(if (null documentation) '() `((:documentation ,documentation))))
     (defmethod title ((demo ,name)) ,title)
     (defmethod group ((demo ,name)) ,group)
     (defmethod commands ((demo ,name)) ',commands)
     (defmethod keystrokes ((demo ,name)) ',keystrokes)
     (register-demo ',name)))
