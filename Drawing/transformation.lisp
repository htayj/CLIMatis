(cl:in-package #:clim3-rendering)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Affine transformations.
;;;
;;; A transformation is an immutable object that maps the point x, y to
;;; the point A x + C y + E, B x + D y + F.

(defclass clim3:transformation ()
  ((%coefficients :initarg :coefficients :reader coefficients)))

(defmethod print-object ((transformation clim3:transformation) stream)
  (print-unreadable-object (transformation stream :type t)
    (format stream "~{~s~^ ~}" (coefficients transformation))))

(defun clim3:make-transformation (a b c d e f)
  (make-instance 'clim3:transformation
    :coefficients (loop for number in (list a b c d e f)
			do (check-type number real)
			collect (coerce number 'double-float))))

(defun clim3:translation (dx dy)
  (clim3:make-transformation 1 0 0 1 dx dy))

(defun around (transformation x y)
  (clim3:compose (clim3:translation x y)
		 transformation
		 (clim3:translation (- x) (- y))))

;;; The point X, Y is mapped to itself.
(defun clim3:scaling (sx &optional (sy sx) (x 0) (y 0))
  (around (clim3:make-transformation sx 0 0 sy 0 0) x y))

;;; ANGLE is in radians.  Since the positive vertical axis points
;;; downward, a positive angle is a clockwise rotation on the screen.
;;; The point X, Y is mapped to itself.
(defun clim3:rotation (angle &optional (x 0) (y 0))
  (let ((sin (sin (coerce angle 'double-float)))
	(cos (cos (coerce angle 'double-float))))
    (around (clim3:make-transformation cos sin (- sin) cos 0 0) x y)))

;;; Return the transformation that has the same effect as first applying
;;; the last one of TRANSFORMATIONS, then the one before it, etc.
(defun clim3:compose (&rest transformations)
  (flet ((compose-two (first second)
	   (destructuring-bind (a1 b1 c1 d1 e1 f1) (coefficients first)
	     (destructuring-bind (a2 b2 c2 d2 e2 f2) (coefficients second)
	       (clim3:make-transformation
		(+ (* a1 a2) (* c1 b2)) (+ (* b1 a2) (* d1 b2))
		(+ (* a1 c2) (* c1 d2)) (+ (* b1 c2) (* d1 d2))
		(+ (* a1 e2) (* c1 f2) e1) (+ (* b1 e2) (* d1 f2) f1))))))
    (if (null transformations)
	(clim3:translation 0 0)
	(reduce #'compose-two transformations))))

(define-condition clim3:singular-transformation (error)
  ((%transformation :initarg :transformation :reader clim3:transformation))
  (:report (lambda (condition stream)
	     (format stream "~s has no inverse."
		     (clim3:transformation condition)))))

(defun clim3:invert (transformation)
  ;; Two different products can round to the same double.  Invert the
  ;; stored coefficients exactly and round only in MAKE-TRANSFORMATION.
  (destructuring-bind (a b c d e f) (mapcar #'rational (coefficients transformation))
    (let ((determinant (- (* a d) (* b c))))
      (when (zerop determinant)
	(error 'clim3:singular-transformation :transformation transformation))
      (flet ((divide (number)
	       (/ number determinant)))
	(clim3:make-transformation
	 (divide d) (divide (- b)) (divide (- c)) (divide a)
	 (divide (- (* c f) (* d e))) (divide (- (* b e) (* a f))))))))

;;; Return the transformation without rotation that maps the point X1, Y1
;;; to U1, V1 and the point X2, Y2 to U2, V2.
(defun clim3:fit (x1 y1 x2 y2 u1 v1 u2 v2)
  (when (or (= x1 x2) (= y1 y2))
    (error "The rectangle from ~s, ~s to ~s, ~s is empty." x1 y1 x2 y2))
  (let ((sx (/ (- u2 u1) (- x2 x1)))
	(sy (/ (- v2 v1) (- y2 y1))))
    (clim3:make-transformation
     sx 0 0 sy (- u1 (* sx x1)) (- v1 (* sy y1)))))

;;; Return the horizontal and the vertical position of the point that X,
;;; Y is mapped to.
(defun clim3:transform-point (transformation x y)
  (destructuring-bind (a b c d e f) (coefficients transformation)
    (values (+ (* a x) (* c y) e)
	    (+ (* b x) (* d y) f))))

(defun clim3:transform-path (transformation path)
  (make-instance 'clim3:path
    :segments
    (loop for (kind . numbers) in (clim3-ext:path-segments path)
	  collect (cons kind
			(loop for (x y) on numbers by #'cddr
			      append (multiple-value-list
				      (clim3:transform-point
				       transformation x y)))))))
