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

;;; These typeouts belong to a suspended question.  When a question in
;;; the modal zone ends, only its own help should go away.
(defvar *typeouts-behind-modal-zones* '())

(defun call-with-modal-zone (thunk zone &key window title on-return)
  (let ((*typeouts-behind-modal-zones*
	  (if (and clim3:*port* (some #'argument-context-p clim3-ext:*input-context*))
	      (append (shown-typeouts clim3:*port*) *typeouts-behind-modal-zones*)
	      *typeouts-behind-modal-zones*))
	(previous (clim3-ext:current-request))
	(returned-p nil)
	(window (clim3-gadgets:transient-window window))
	(layer (make-instance 'clim3-gadgets:transient-layer
		 :press-dismisses-p nil :on-return on-return)))
    (unwind-protect
	 (multiple-value-prog1
	     (clim3-gadgets:call-with-transient-layer
	      (clim3-ext:parent window) window layer
	      (lambda ()
		(clim3-gadgets:show-transient-zone
		 layer (if (null title) zone (titled-zone title zone)) :side :center)
		(funcall thunk)))
	   (setf returned-p t))
      ;; A non-local exit skips the display that follows layer removal.
      (when (and previous (not returned-p))
	(clim3-presentation::resume-input-context previous nil)))))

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

;;; A frame around the one of BUTTONS that the return key presses.  That is
;;; the one that has the focus, or else the first one.
(defclass return-mark (clim3-gadgets::part)
  ((%buttons :initarg :buttons :reader buttons)))

(defun return-button (buttons)
  (or (find-if #'clim3-gadgets::focused-p buttons)
      (first buttons)))

(defun marked-p (return-mark)
  (eq (clim3-gadgets::gadget return-mark)
      (return-button (buttons return-mark))))

(defmethod clim3-ext:appearance ((zone return-mark))
  (list (marked-p zone)
	(clim3-gadgets:outline-color clim3-gadgets:*theme*)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone return-mark))
  :clipped)

(defmethod clim3-paint:even-part ((zone return-mark))
  (clim3-gadgets::part-inside-band
   (if (marked-p zone) 2 0)
   (clim3-gadgets:outline-color clim3-gadgets:*theme*) zone))

(defmethod clim3-ext:paint ((zone return-mark))
  (when (marked-p zone)
    (clim3-gadgets::paint-band
     2 (clim3-gadgets:outline-color clim3-gadgets:*theme*)
     (clim3:width zone) (clim3:height zone))))

(defun choice-buttons (choices chooser)
  (let ((buttons (loop for (label . value) in choices
		       collect (clim3-gadgets:button
				(clim3:border 4 (clim3-gadgets:text label))
				(funcall chooser value)))))
    (clim3:hbox
     (cons (clim3:sponge)
	   (loop for button in buttons
		 collect (clim3:hbrick 2)
		 collect (clim3:hsnug
			  (clim3:pile*
			   (clim3:border 3 button)
			   (make-instance 'return-mark
			     :gadget button :buttons buttons))))))))

;;; Show MESSAGE, which is a string or a zone, and wait until the user has
;;; chosen one of CHOICES.  Each choice is a cons of a label and a value.
;;; The return key stands for the first choice, unless some zone with the
;;; focus wants it, so that choice should be the harmless one.  Return the value, or NIL if the user makes the gesture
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
