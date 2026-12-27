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
;;; The gesture :SELECT gives the focus to the zone that it is for, unless
;;; PRESS-GIVES-FOCUS-P says otherwise.

(defclass clim3:focusable () ())

;;; Return true if ZONE, which is focusable, can be given the focus right
;;; now.  A zone that already has the focus keeps it when this function
;;; starts to return false.
(defgeneric clim3:accepts-focus-p (zone))

(defmethod clim3:accepts-focus-p ((zone clim3:focusable))
  t)

;;; Return true if the press EVENT gives the focus to ZONE.
(defgeneric clim3-ext:press-gives-focus-p (zone event))

(defmethod clim3-ext:press-gives-focus-p ((zone clim3:focusable) event)
  (and (clim3:event-matches-p event :select)
       (clim3:accepts-focus-p zone)))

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

;;; This function is called when ZONE has been given the focus other than by
;;; the pointer, and it makes sure that the user can see where the focus is.
;;; The method for FOCUSABLE scrolls ZONE into view.
(defgeneric clim3-ext:show-focus (zone))

;;; This function is called when ZONE has the focus and has accepted a key or
;;; a text, which can happen while it is out of view.  A method makes the
;;; part visible that the next key is for.  The one for FOCUSABLE shows all
;;; of ZONE, but does nothing if ZONE is larger than the view and a part of
;;; it is visible.
(defgeneric clim3-ext:show-focus-area (zone))

;;; Like FOCUS, but no view moves.  This is for zones that the user points
;;; at, because what the pointer is on must stay there, and for giving the
;;; focus back, because the user can have scrolled away meanwhile.
(defun clim3-ext:focus-in-place (zone)
  (check-type zone clim3:focusable)
  (let ((root (clim3-ext:root-zone zone)))
    (setf (clim3:focused-zone root) zone)
    (eq (clim3:focused-zone root) zone)))

;;; Give the focus of its window to ZONE and show it.  Return true if ZONE
;;; then has the focus, which is not the case if it is not in any window or
;;; if it does not accept the focus.
(defun clim3:focus (zone)
  (when (clim3-ext:focus-in-place zone)
    (clim3-ext:show-focus zone)
    t))

(defun focusable-zones (root)
  (let ((zones '()))
    (labels ((traverse (zone)
	       (when (typep zone 'clim3:focusable)
		 (push zone zones))
	       (clim3-ext:map-over-children #'traverse zone)))
      (traverse root))
    (nreverse zones)))

;;; Give the focus to the zone that comes after the one that has it in
;;; ZONES, or to the first one if there is none.  The zones that do not
;;; accept the focus are left out.  Return the zone, or NIL if there is
;;; none.
(defun focus-successor (root zones)
  (let* ((focused (clim3:focused-zone root))
	 (rest (rest (member focused zones :test #'eq)))
	 (zone (or (find-if #'clim3:accepts-focus-p rest)
		   (find-if #'clim3:accepts-focus-p zones))))
    (when (and (not (null zone)) (clim3:focus zone))
      zone)))

;;; Only zones inside CONTAINER are considered.
(defun clim3:focus-next (root &optional (container root))
  (focus-successor root (focusable-zones container)))

(defun clim3:focus-previous (root &optional (container root))
  (focus-successor root (reverse (focusable-zones container))))

;;; False while it is asked whether a press does more than to give the focus.
(defvar *focus-counts-p* t)

(defmethod clim3-ext:accepts-press-p ((zone clim3:focusable) event)
  (or (call-next-method)
      (and *focus-counts-p* (clim3-ext:press-gives-focus-p zone event))))

(defmethod clim3-ext:press-effect ((zone clim3:focusable) event)
  (if (let ((*focus-counts-p* nil))
	(clim3-ext:accepts-press-p zone event))
      (call-next-method)
      :focus))

(defmethod clim3:handle-event :before
    ((zone clim3:focusable) (event clim3:button-press-event))
  (when (clim3-ext:press-gives-focus-p zone event)
    (clim3-ext:focus-in-place zone)))

(defmethod clim3:handle-event
    ((zone clim3:focusable) (event clim3:button-press-event))
  (or (call-next-method)
      (clim3-ext:press-gives-focus-p zone event)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text.
;;;
;;; What the user types is not the same as the keys that are pressed: it
;;; can take several keys to make a character, or an input method that has
;;; a window of its own.  A zone that wants the text gets instances of
;;; TEXT-INPUT-EVENT and COMPOSITION-EVENT when it has the focus.
;;;
;;; A port that supports this does not offer the key press for a character
;;; to any zone meanwhile, because the text follows.  Another port offers
;;; the key press as always, so a zone that wants text must accept both.

;;; Return true if ZONE wants text right now, and :HIDDEN if the text must
;;; not be seen by others.
(defgeneric clim3:accepts-text-p (zone))

(defmethod clim3:accepts-text-p (zone)
  (declare (ignore zone))
  nil)

;;; Return the position relative to ZONE, the width, and the height of the
;;; place where the next character goes, as four values.
(defgeneric clim3:text-cursor-area (zone))

(defmethod clim3:text-cursor-area (zone)
  (values 0 0 (clim3:width zone) (clim3:height zone)))
