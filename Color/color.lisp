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
;;; We keep a database of commonly-used colors.  Case, spaces, and
;;; hyphens in names are not significant.

(defparameter *colors* (make-hash-table :test #'equal :synchronized t))

(defun normalize-color-name (name)
  (string-downcase
   (remove-if (lambda (character) (find character " -")) name)))

(defun clim3:find-color (name &key errorp)
  (check-type name string)
  (or (gethash (normalize-color-name name) *colors*)
      (when errorp
	(error "There is no color with the name ~s." name))))

(defun clim3:name-color (color name)
  (check-type color clim3:color)
  (check-type name string)
  (setf (gethash (normalize-color-name name) *colors*) color))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Hue, saturation, and value.
;;;
;;; All of them are real numbers between 0 and 1.  The hue 0 is red, 1/3
;;; is green, 2/3 is blue, and 1 is red again.

(defun clim3:make-hsv-color (hue saturation value)
  (check-type hue (real 0 1))
  (check-type saturation (real 0 1))
  (check-type value (real 0 1))
  (multiple-value-bind (sector fraction) (floor (* 6 hue))
    (let ((low (* value (- 1 saturation)))
	  (falling (* value (- 1 (* saturation fraction))))
	  (rising (* value (- 1 (* saturation (- 1 fraction))))))
      (ecase (mod sector 6)
	(0 (clim3:make-color value rising low))
	(1 (clim3:make-color falling value low))
	(2 (clim3:make-color low value rising))
	(3 (clim3:make-color low falling value))
	(4 (clim3:make-color rising low value))
	(5 (clim3:make-color value low falling))))))

;;; Return the hue, the saturation, and the value of COLOR.  The hue of
;;; a gray is 0, and the saturation of black is 0.
(defun clim3:color-hsv (color)
  (let* ((red (clim3:red color))
	 (green (clim3:green color))
	 (blue (clim3:blue color))
	 (value (max red green blue))
	 (range (- value (min red green blue))))
    (if (zerop range)
	(values 0 0 value)
	(values (/ (cond ((= value red) (mod (/ (- green blue) range) 6))
			 ((= value green) (+ 2 (/ (- blue red) range)))
			 (t (+ 4 (/ (- red green) range))))
		   6)
		(/ range value)
		value))))
