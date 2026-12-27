(cl:in-package #:clim3-application)

(defclass clim3:application ()
  ((%disabled-commands :initform '() :accessor disabled-commands)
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
