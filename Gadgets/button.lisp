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
  (list (edge-kind zone) (treatment :button) (outline-color *theme*)
        (edge-light) (edge-shadow) (raise-border-opacity *theme*) (metric :raise)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone button-edges))
  :clipped)

(defmethod clim3-ext:paint ((zone button-edges))
  (let ((thickness (metric :raise))
        (kind (edge-kind zone)))
    (when kind
      (if (eq (treatment :button) :rule)
          (paint-band (if (eq kind :sunk) (+ 2 thickness) thickness)
                      (outline-color *theme*) (clim3:width zone) (clim3:height zone))
          (paint-relief zone thickness (raise-border-opacity *theme*) (eq kind :raised))))))

(defclass button-feedback (part) ())

(defmethod clim3-ext:appearance ((zone button-feedback))
  (list (treatment :button) (highlight-color *theme*) (highlight-opacity *theme*)
        (outline-color *theme*)))
(defmethod clim3-ext:looks-the-same-anywhere-p ((zone button-feedback)) :clipped)
(defmethod clim3-ext:paint ((zone button-feedback))
  (if (eq (treatment :button) :rule)
      (paint-band 1 (outline-color *theme*) (clim3:width zone) (clim3:height zone))
      (clim3:paint-translucent (highlight-color *theme*) (highlight-opacity *theme*))))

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
  (let* ((base (theme-fill :foreground))
	 (edges (make-instance 'button-edges :gadget gadget))
	 (wrap (clim3:wrap))
         (b1 (metric-border :icon (if (stringp label) (text label) label)))
	 (c (clim3:center b1))
	 (p1 (clim3:pile* c wrap))
         (b2 (metric-border :raise p1)))
    (setf (clim3:depth base) 100)
    (setf (clim3:depth wrap) 100)
    (setf (highlight-wrap gadget) wrap)
    (setf (clim3:children gadget)
	  (list b2 edges base
		(make-instance 'focus-mark :gadget gadget)
		(make-instance 'cover :gadget gadget)))))

(defmethod clim3:highlight ((zone button))
  (setf (clim3:children (highlight-wrap zone))
        (make-instance 'button-feedback :gadget zone)))

(defmethod clim3:unhighlight ((zone button))
  (setf (clim3:children (highlight-wrap zone))
	nil))

(defun button (label action &key (enabled-p t))
  (make-instance 'button
    :label label
    :action action
    :enabled-p enabled-p))
