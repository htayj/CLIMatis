(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Modal zones.
;;;
;;; A modal zone is on top of a window, and as long as it is there, no
;;; other zone in any window of the port gets input.  Nothing is asked for
;;; when BODY starts, so no command can be supplied either.  BODY can ask
;;; for something itself, and then the modal zone is where the answer
;;; comes from.

(defun call-with-modal-zone (thunk zone &key window title on-return)
  (let* ((window (clim3-gadgets:transient-window window))
	 (layer (make-instance 'clim3-gadgets:transient-layer
		  :press-dismisses-p nil :on-return on-return)))
    (clim3-gadgets:call-with-transient-layer
     (clim3-ext:parent window) window layer
     (lambda ()
       (clim3-gadgets:show-transient-zone
	layer (if (null title) zone (titled-zone title zone)) :side :center)
       (funcall thunk)))))

;;; A column is a VBOX that wants to be as wide as the widest one of its
;;; children.  The buttons below a message do not make it narrower.
(defclass column (clim3:vbox) ())

(defmethod clim3-ext:compute-hsprawl ((zone column))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(clim3-sprawl:combine-by-maximum
	 (mapcar #'clim3:hsprawl (clim3:children zone)))))

(defun column (&rest zones)
  (make-instance 'column :children zones))

(defun titled-zone (title zone)
  (column
   (clim3-gadgets:framed
    (clim3:border 5 (clim3:center (clim3-gadgets:text title)))
    :thickness 0
    :background (clim3-gadgets:background-color clim3-gadgets:*theme*))
   zone))

;;; Show ZONE in the center of WINDOW while BODY is executed, and return
;;; what BODY returns.  Return NIL if the user makes the gesture :ABORT, or
;;; if the window is closed.  WINDOW is a window or any zone in it, and by
;;; default the window that the pointer is in.
(defmacro clim3:with-modal-zone ((zone &key window title) &body body)
  `(call-with-modal-zone (lambda () ,@body)
			 ,zone :window ,window :title ,title))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function NOTIFY-USER.

(defparameter *message-width* 320)

(defun message-zone (message)
  (if (stringp message)
      (clim3:paragraph
       message
       :style (clim3-gadgets:gadget-text-style clim3-gadgets:*theme*)
       :color (clim3-gadgets:gadget-text-color clim3-gadgets:*theme*)
       :preferred-width *message-width*)
      message))

(defun choice-buttons (choices chooser)
  (clim3:hbox
   (cons (clim3:sponge)
	 (loop for (label . value) in choices
	       collect (clim3:hbrick 8)
	       collect (clim3:hsnug
			(clim3-gadgets:button
			 (clim3:border 4 (clim3-gadgets:text label))
			 (funcall chooser value)))))))

;;; Show MESSAGE, which is a string or a zone, and wait until the user has
;;; chosen one of CHOICES.  Each choice is a cons of a label and a value.
;;; The return key stands for the first choice, unless some zone with the
;;; focus wants it.  Return the value, or NIL if the user makes the gesture
;;; :ABORT.
(defun clim3:notify-user
    (message &key (choices '(("OK" . t))) title window)
  (check-type choices cons)
  (let ((tag (list 'choice)))
    (flet ((chooser (value)
	     (lambda (&optional gadget)
	       (declare (ignore gadget))
	       (throw tag value))))
      (catch tag
	(call-with-modal-zone
	 (lambda ()
	   (clim3:event-loop clim3:*port*)
	   nil)
	 (clim3:border
	  14 (column (message-zone message)
		     (clim3:vbrick 14)
		     (clim3:vsnug (choice-buttons choices #'chooser))))
	 :window window
	 :title title
	 :on-return (chooser (cdr (first choices))))))))
