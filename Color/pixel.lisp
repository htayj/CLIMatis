(cl:in-package #:clim3-color)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pixel.  An ink with a color and an opacity.

(defclass clim3:pixel (clim3:ink)
  ((%color :initarg :color :reader clim3:color)
   (%opacity :initarg :opacity :reader clim3:opacity)))

(defmethod initialize-instance :after ((pixel clim3:pixel)
				       &key
					 (color nil color-p)
					 (opacity nil opacity-p))
  (when (null color-p) (error "No color supplied."))
  (check-type color clim3:color)
  (when (null opacity-p) (error "No opacity supplied."))
  (check-type opacity (real 0 1)))

(defun clim3:make-pixel (color opacity)
  (make-instance 'clim3:pixel :color color :opacity opacity))

(defun make-pixel (color opacity)
  (clim3:make-pixel color opacity))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Composing.

;;; Return the ink that has the same effect as painting with the ink Y
;;; first, and then with the ink X.
(defgeneric compose-over (x y))

(defmethod compose-over ((x clim3:color) (y clim3:ink))
  x)

(defmethod compose-over ((x clim3:pixel) (y clim3:ink))
  (let* ((a1 (clim3:opacity x))
	 (a2 (* (clim3:opacity y) (- 1 a1)))
	 (opacity (+ a1 a2))
	 (color-1 (clim3:color x))
	 (color-2 (clim3:color y)))
    (if (zerop opacity)
	x
	(flet ((component (reader)
		 ;; Rounding can give a value slightly greater than 1.
		 (min 1 (/ (+ (* (funcall reader color-1) a1)
			      (* (funcall reader color-2) a2))
			   opacity))))
	  (let ((color (clim3:make-color (component #'clim3:red)
					 (component #'clim3:green)
					 (component #'clim3:blue))))
	    (if (typep y 'clim3:color)
		color
		(clim3:make-pixel color (min 1 opacity))))))))
