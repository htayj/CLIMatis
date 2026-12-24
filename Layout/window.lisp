(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class WINDOW.
;;;
;;; A window is a wrap that is meant to be connected to a port.  It has a
;;; title and an icon, and the port shows them if the window system can.
;;; Both can change at any time.
;;;
;;; The title is a string, or NIL if the port is to choose one.  The icon
;;; is a two-dimensional array of pixels as for the function IMAGE, or NIL.

(defclass clim3:window (clim3:wrap)
  ((%title :initform nil :initarg :title :reader clim3:title)
   (%icon :initform nil :initarg :icon :reader clim3:icon)
   ;; The most recent one, which is on top, is the first one.
   (%layers :initform '() :accessor clim3-ext:layers)))

(defmethod clim3-ext:slot-roles append ((zone clim3:window))
  '((%layers :derived)))

(defmethod (setf clim3:title) (new-title (window clim3:window))
  (check-type new-title (or null string))
  (setf (slot-value window '%title)
	(if (null new-title) nil (copy-seq new-title)))
  new-title)

(defmethod (setf clim3:icon) (new-icon (window clim3:window))
  (setf (slot-value window '%icon)
	(if (null new-icon) nil (clim3-color::copy-image-array new-icon)))
  new-icon)

(defmethod initialize-instance :after
    ((window clim3:window) &key title icon)
  (setf (clim3:title window) title)
  (setf (clim3:icon window) icon))

(defun clim3:window (child &key title icon)
  (make-instance 'clim3:window :child child :title title :icon icon))
