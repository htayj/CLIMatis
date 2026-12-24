(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class AT.
;;;
;;; This is a wrap that is placed relative to a point in the coordinate
;;; system of its parent, by means of its own size.  The size of a text
;;; is not known until the zone has a port, so the zone moves itself when
;;; the parent gives it a size.
;;;
;;; This has an effect in a parent that leaves the positions of its
;;; children alone, such as a BBOARD.  In any other parent, the zone is a
;;; wrap.

(defclass clim3:at (clim3:wrap)
  ((%x :initarg :x :reader x)
   (%y :initarg :y :reader y)
   (%halign :initarg :halign :reader halign)
   (%valign :initarg :valign :reader valign)))

(defun movable-p (zone)
  (not (typep (clim3-ext:parent zone)
	      'clim3-ext:changing-child-position-not-allowed-mixin)))

;;; Return the position for which the point that is OFFSET away from it is
;;; as close as possible to COORDINATE.
(defun aligned-position (coordinate offset)
  (values (floor (+ (- coordinate offset) 1/2))))

(defmethod (setf clim3-ext:width) :after (width (zone clim3:at))
  (when (movable-p zone)
    (setf (clim3-ext:hpos zone)
	  (aligned-position (x zone)
			    (ecase (halign zone)
			      (:left 0)
			      (:center (/ width 2))
			      (:right width))))))

(defmethod (setf clim3-ext:height) :after (height (zone clim3:at))
  (when (movable-p zone)
    (setf (clim3-ext:vpos zone)
	  (aligned-position (y zone)
			    (ecase (valign zone)
			      (:top 0)
			      (:center (/ height 2))
			      (:baseline (clim3-ext:baseline zone))
			      (:bottom height))))))

;;; Return a zone that shows ZONE in such a way that the part of it that
;;; HALIGN and VALIGN name is at the point X, Y.
(defun clim3:at (x y zone &key (halign :left) (valign :top))
  (check-type x real)
  (check-type y real)
  (check-type halign (member :left :center :right))
  (check-type valign (member :top :center :baseline :bottom))
  (make-instance 'clim3:at
    :x x :y y :halign halign :valign valign :children zone))

(defmethod clim3-ext:places-itself-p ((zone clim3:at))
  t)
