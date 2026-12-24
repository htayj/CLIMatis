;;; The focus of the keyboard.

(cl:in-package #:clim3-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FOCUSABLE.
;;;
;;; This class is a mixin.  In each window, at most one zone has the
;;; focus, and it is always an instance of FOCUSABLE.  Events of the
;;; keyboard are offered to that zone and then to the zones that contain
;;; it, innermost zone first.  If none has the focus, they are offered to
;;; the root zone.
;;;
;;; A key that no zone accepts is offered to the application.  Before
;;; that, the tab key moves the focus to the next focusable zone of the
;;; window, and to the previous one together with the shift key.
;;;
;;; When the zone that has the focus is removed from the window, the
;;; focus goes to the innermost zone that contained it, that is
;;; focusable, and that is still in the window.  If there is none, no
;;; zone has the focus.
;;;
;;; While a layer is open, only the zones in it can have the focus.  What
;;; had it before gets it back when the layer is closed.
;;;
;;; The gesture :SELECT gives the focus to the zone that it is for.

(defclass clim3:focusable () ())

;;; These functions are called when a zone gets the focus and when it no
;;; longer has it.  FOCUS-LOST is also called when the zone has already
;;; been removed.
(defgeneric clim3:focus-gained (zone)
  (:method-combination progn))

(defmethod clim3:focus-gained progn (zone)
  (declare (ignore zone))
  nil)

(defgeneric clim3:focus-lost (zone)
  (:method-combination progn))

(defmethod clim3:focus-lost progn (zone)
  (declare (ignore zone))
  nil)

;;; Return the zone that has the focus in the window that shows the
;;; hierarchy with the root zone ROOT, or NIL if there is none.  PORT is
;;; NIL if ROOT is not connected.
(defgeneric clim3-ext:focused-zone (port root))

(defmethod clim3-ext:focused-zone (port root)
  (declare (ignore port root))
  nil)

;;; Give the focus to ZONE, which is NIL or a focusable zone.
(defgeneric (setf clim3-ext:focused-zone) (zone port root))

(defmethod (setf clim3-ext:focused-zone) (zone (port null) root)
  (declare (ignore zone root))
  nil)

(defun clim3:focused-zone (root)
  (clim3-ext:focused-zone (clim3-ext:parent root) root))

(defun (setf clim3:focused-zone) (zone root)
  (setf (clim3-ext:focused-zone (clim3-ext:parent root) root) zone))

;;; Give the focus of its window to ZONE.  Return true if ZONE then has
;;; the focus, which is not the case if it is not in any window.
(defun clim3:focus (zone)
  (check-type zone clim3:focusable)
  (let ((root (clim3-ext:root-zone zone)))
    (setf (clim3:focused-zone root) zone)
    (eq (clim3:focused-zone root) zone)))

(defun focusable-zones (root)
  (let ((zones '()))
    (labels ((traverse (zone)
	       (when (typep zone 'clim3:focusable)
		 (push zone zones))
	       (clim3-ext:map-over-children #'traverse zone)))
      (traverse root))
    (nreverse zones)))

;;; Give the focus to the zone that comes after the one that has it in
;;; ZONES, or to the first one if there is none.  Return that zone, or
;;; NIL if ZONES is empty.
(defun focus-successor (root zones)
  (let* ((focused (clim3:focused-zone root))
	 (rest (rest (member focused zones :test #'eq)))
	 (zone (first (or rest zones))))
    (when (and (not (null zone)) (clim3:focus zone))
      zone)))

;;; Only zones inside CONTAINER are considered.
(defun clim3:focus-next (root &optional (container root))
  (focus-successor root (focusable-zones container)))

(defun clim3:focus-previous (root &optional (container root))
  (focus-successor root (reverse (focusable-zones container))))

(defmethod clim3-ext:accepts-press-p ((zone clim3:focusable) event)
  (or (call-next-method) (clim3:event-matches-p event :select)))

(defmethod clim3:handle-event :before
    ((zone clim3:focusable) (event clim3:button-press-event))
  (when (clim3:event-matches-p event :select)
    (clim3:focus zone)))

(defmethod clim3:handle-event
    ((zone clim3:focusable) (event clim3:button-press-event))
  (or (call-next-method)
      (clim3:event-matches-p event :select)))
