(cl:in-package #:clim3-application)

(defclass clim3:application ()
  ((%theme :initform nil :reader clim3:application-theme :writer set-theme)
   (%disabled-commands :initform '() :accessor disabled-commands)
   ;; The entries for each key.  See INPUT-HISTORY.
   (%histories :initform (make-hash-table :test #'eq) :reader histories)))

(defmethod clim3:command-enabled
    (command-name (application clim3:application))
  (not (member command-name (disabled-commands application))))

(defmethod (setf clim3:command-enabled)
    (enabled-p command-name (application clim3:application))
  (if enabled-p
      (setf (disabled-commands application)
	    (remove command-name (disabled-commands application)))
      (pushnew command-name (disabled-commands application)))
  enabled-p)

(defclass clim3:view () ())

(defgeneric clim3:key-processor (application view input-context))

;;; The innermost dialog of the application, or NIL.
(defvar *dialog* nil)

;;; The evaluation of the body of a dialog that is going on, :CHECK during a
;;; call of the function that checks the values, or NIL.
(defvar *evaluation* nil)
