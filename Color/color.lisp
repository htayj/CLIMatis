(in-package :clim3-color)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Color.  
;;;
;;; The values of the fields are real numbers between 0 and 1.

(defclass clim3:color (clim3:ink)
  ((%red :initarg :red :reader clim3:red)
   (%green :initarg :green :reader clim3:green)
   (%blue :initarg :blue :reader clim3:blue)))

(defmethod initialize-instance :after ((color clim3:color)
				       &key
					 (red nil red-p)
					 (green nil green-p)
					 (blue nil blue-p))
  (when (null red-p) (error "Red color not supplied."))
  (check-type red (real 0 1))
  (when (null green-p) (error "Green color not supplied."))
  (check-type green (real 0 1))
  (when (null blue-p) (error "Blue color not supplied."))
  (check-type blue (real 0 1)))

(defmethod clim3:color ((color clim3:color))
  color)

(defmethod clim3:opacity ((color clim3:color))
  1)

(defun clim3:make-color (red green blue)
  (make-instance 'clim3:color :red red :green green :blue blue))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Database of named colors. 
;;;
;;; We keep a database of commonly-used colors. 

(defparameter *colors* (make-hash-table :test #'equal))

(defun clim3:find-color (name)
  (check-type name string)
  ;; Do not return second value of gethash. 
  (let ((value (gethash name *colors*)))
    value))

(defun clim3:name-color (color name)
  (check-type color clim3:color)
  (check-type name string)
  (setf (gethash name *colors*) color))
