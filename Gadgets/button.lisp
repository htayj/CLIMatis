(cl:in-package #:clim3-gadgets)

;;; Return true if GADGET is about to be clicked on, which is the case while
;;; the button of the mouse is down and the pointer is on GADGET.
(defgeneric pressed-p (gadget))

(defmethod pressed-p ((gadget release-action))
  (and (not (null (armed-button gadget))) (entered-p gadget)))

;;; The edges of a button.  It is sunk while it is pressed, and otherwise it
;;; is raised, or flat if RAISED-P is false.
(defclass button-edges (part)
  ((%raised-p :initform t :initarg :raised-p :reader raised-p)))

(defun edge-kind (edges)
  (cond ((pressed-p (gadget edges)) :sunk)
	((raised-p edges) :raised)
	(t nil)))

(defmethod clim3-ext:appearance ((zone button-edges))
  (list (edge-kind zone)
	(raise-border-opacity *theme*) (raise-border-thickness *theme*)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone button-edges))
  :clipped)

(defmethod clim3-ext:paint ((zone button-edges))
  (let ((thickness (raise-border-thickness *theme*))
	(light (white (raise-border-opacity *theme*)))
	(dark (black (raise-border-opacity *theme*))))
    (ecase (edge-kind zone)
      (:raised (paint-edges zone thickness light dark))
      (:sunk (paint-edges zone thickness dark light))
      ((nil) nil))))

(defclass button (clim3:pile release-action)
  ((%highlight-wrap :accessor highlight-wrap)))

;;; BUTTON (subclass of PILE)
;;;   BORDER (same thickness as the raise border)
;;;     PILE
;;;       CENTER
;;;         BORDER (surrounding label)
;;;           label
;;;       WRAP (for highlighting)
;;;   BUTTON-EDGES
;;;   BASE
;;;   FOCUS-MARK
;;;   COVER (for dimming)

(defmethod initialize-instance :after
    ((gadget button) &key label &allow-other-keys)
  (let* ((base-color (clim3-gadgets:foreground-color clim3-gadgets:*theme*))
	 (base (clim3:opaque base-color))
	 (edges (make-instance 'button-edges :gadget gadget))
	 (wrap (clim3:wrap))
	 (t1 (clim3-gadgets:icon-border-thickness clim3-gadgets:*theme*))
	 (b1 (clim3:border t1 label))
	 (c (clim3:center b1))
	 (p1 (clim3:pile* c wrap))
	 (t2 (clim3-gadgets:raise-border-thickness clim3-gadgets:*theme*))
	 (b2 (clim3:border t2 p1)))
    (setf (clim3:depth base) 100)
    (setf (clim3:depth wrap) 100)
    (setf (highlight-wrap gadget) wrap)
    (setf (clim3:children gadget)
	  (list b2 edges base
		(make-instance 'focus-mark :gadget gadget)
		(make-instance 'cover :gadget gadget)))))

(defmethod clim3:highlight ((zone button))
  (let ((color (clim3-gadgets:highlight-color clim3-gadgets:*theme*))
	(opacity (clim3-gadgets:highlight-opacity clim3-gadgets:*theme*)))
    (setf (clim3:children (highlight-wrap zone))
	  (clim3:translucent color opacity))))

(defmethod clim3:unhighlight ((zone button))
  (setf (clim3:children (highlight-wrap zone))
	nil))

(defun button (label action &key (enabled-p t))
  (make-instance 'button
    :label label
    :action action
    :enabled-p enabled-p))
