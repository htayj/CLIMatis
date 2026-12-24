(cl:in-package #:clim3-rendering)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Line styles.
;;;
;;; A line style is an immutable object that says how a path is stroked.

(defclass clim3:line-style ()
  ((%thickness :initarg :thickness :reader clim3:thickness)
   ;; A list of the lengths of dashes and of the gaps between them, or
   ;; the empty list if the line is solid.
   (%dashes :initarg :dashes :reader clim3:dashes)
   ;; The distance from the start of the pattern of dashes to the point
   ;; in it that corresponds to the start of a path.
   (%dash-phase :initarg :dash-phase :reader clim3:dash-phase)
   (%joint :initarg :joint :reader clim3:joint)
   (%cap :initarg :cap :reader clim3:cap)))

(defun clim3:line-style (&key (thickness 1) (dashes '()) (dash-phase 0)
			   (joint :miter) (cap :butt))
  (check-type thickness (real 0))
  (check-type dash-phase real)
  (check-type joint (member :miter :round :bevel))
  (check-type cap (member :butt :round :square))
  (unless (and (listp dashes)
	       (every (lambda (length) (typep length '(real 0))) dashes)
	       (or (null dashes) (some #'plusp dashes)))
    (error "~s is not a list of lengths of dashes." dashes))
  (make-instance 'clim3:line-style
    :thickness thickness
    :dashes (copy-list dashes)
    :dash-phase dash-phase
    :joint joint
    :cap cap))

(defparameter *default-line-style* (clim3:line-style))

;;; Return a list that determines what LINE-STYLE looks like.  Two line
;;; styles that look the same have lists that are EQUAL.
(defun clim3-ext:line-style-components (line-style)
  (list (coerce (clim3:thickness line-style) 'double-float)
	(loop for length in (clim3:dashes line-style)
	      collect (coerce length 'double-float))
	(coerce (clim3:dash-phase line-style) 'double-float)
	(clim3:joint line-style)
	(clim3:cap line-style)))

(defmethod print-object ((line-style clim3:line-style) stream)
  (print-unreadable-object (line-style stream :type t)
    (format stream "~{~s~^ ~}" (clim3-ext:line-style-components line-style))))
