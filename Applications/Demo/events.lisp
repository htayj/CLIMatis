(cl:in-package #:clim3-demo-events)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.
;;;
;;; An entry of the log is a list of a string that says what happened,
;;; and the decoded keystroke or button.  The newest entry is first.

(define-demo events
    ((%entries :initform '() :accessor entries)
     (%log-wrap :initform (clim3:wrap) :reader log-wrap)
     (%position-wrap :initform (clim3:wrap) :reader position-wrap))
  :title "Events"
  :group :input
  :documentation "Move the pointer, press buttons and keys, turn the wheel."
  :commands (log-event clear-log))

(defparameter *log-size* 60)

;;; Return the text for EVENT, which is a keystroke, a button or what the
;;; wheel did, with the names of the modifiers.
(defun event-text (event)
  (multiple-value-bind (parts modifiers)
      (if (numberp (first event))
	  (values (list (format nil "~d, ~d" (first event) (second event)))
		  (cddr event))
	  (values (list (let ((first (first event)))
			  (cond ((symbolp first) (string-capitalize first))
				((and (graphic-char-p first)
				      (char/= first #\Space))
				 (string first))
				(t (string-capitalize (char-name first))))))
		  (rest event)))
    (format nil "~{~a~^-~}"
	    (append (mapcar #'string-capitalize modifiers) parts))))

(defun show-log (demo)
  (setf (clim3:children (log-wrap demo))
	(clim3:vbox
	 (or (loop for (kind event) in (entries demo)
		   collect (clim3:hbox*
			    (clim3:hbrick 125 (clim3:left (label kind)))
			    (label (event-text event))
			    (clim3:sponge)))
	     (list (label "Nothing has happened yet."))))))

(clim3:define-command log-event ((kind string) (event list))
  (let* ((demo (current-demo))
	 (entries (cons (list kind event) (entries demo))))
    (setf (entries demo)
	  (subseq entries 0 (min *log-size* (length entries))))
    (show-log demo)))

(clim3:define-command clear-log ()
  (let ((demo (current-demo)))
    (setf (entries demo) '())
    (show-log demo)))

(defmethod keystroke-action ((demo events) keystroke)
  `(log-event "Key" ,keystroke))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Zones that light up when the pointer is inside, and that log
;;; button events and what the wheel does.

(defparameter *lit-color* (clim3:make-color 1.0 0.8 0.2))

(defparameter *tile-color* (clim3:make-color 0.75 0.78 0.88))

(defparameter *ground-color* (clim3:make-color 0.88 0.89 0.94))

(defparameter *lit-ground-color* (clim3:make-color 0.95 0.93 0.85))

(defclass listener (clim3:opaque clim3:visit clim3:clickable)
  ((%dark-color :initarg :dark-color :reader dark-color)
   (%lit-color :initarg :lit-color :reader lit-color)))

(defun listener (dark-color lit-color)
  (make-instance 'listener
    :color dark-color :dark-color dark-color :lit-color lit-color))

(defmethod clim3:enter progn ((zone listener))
  (setf (clim3:color zone) (lit-color zone))
  (clim3:attention zone))

(defmethod clim3-ext:take-over ((old listener) new)
  (declare (ignore new))
  (when (clim3-ext:attentive-p old)
    (setf (clim3:color old) (lit-color old))))

(defmethod clim3:leave progn ((zone listener))
  (setf (clim3:color zone) (dark-color zone))
  (clim3:at-ease zone))

(defmethod clim3:button-press progn ((zone listener) button)
  (clim3:supply `(log-event "Button press" ,button) 'clim3:command))

(defmethod clim3:button-release progn ((zone listener) button)
  (clim3:supply `(log-event "Button release" ,button) 'clim3:command))

(defmethod clim3:handle-event ((zone listener) (event clim3:scroll-event))
  (clim3:supply
   `(log-event "Wheel" (,(clim3:event-dx event) ,(clim3:event-dy event)
			,@(clim3:event-modifiers event)))
   'clim3:command)
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The pad.
;;;
;;; The handler of a motion zone is called no matter where in the
;;; window the pointer is, with a position relative to the zone.

(defun show-position (demo zone hpos vpos)
  (setf (clim3:children (position-wrap demo))
	(clim3:left
	 (label (format nil "Pointer: ~d, ~d~:[ (outside the pad)~;~]"
			hpos vpos
			(and (< -1 hpos (clim3:width zone))
			     (< -1 vpos (clim3:height zone))))))))

(defun make-tiles (rows columns)
  (let ((tiles (make-array (list rows columns))))
    (dotimes (index (array-total-size tiles) (clim3:grid tiles))
      (setf (row-major-aref tiles index)
	    (clim3:border 5 (listener *tile-color* *lit-color*))))))

(defun make-pad (demo)
  (let ((ground (listener *ground-color* *lit-ground-color*)))
    (setf (clim3:depth ground) 100)
    (clim3:pile*
     (clim3:motion (lambda (zone hpos vpos)
		     (show-position demo zone hpos vpos)))
     (clim3:border 6 (make-tiles 4 4))
     ground)))

(defmethod make-zone ((demo events))
  (setf (clim3:children (position-wrap demo))
	(clim3:left (label "Pointer: not seen yet")))
  (show-log demo)
  (clim3:border
   16
   (clim3:hbox*
    (clim3:sponge
     (clim3:vbox*
      (heading "Pad")
      (clim3:vbrick 8)
      (make-pad demo)
      (clim3:vbrick 8)
      (clim3:vsnug (position-wrap demo))))
    (clim3:hbrick 16)
    (clim3:sponge
     (clim3:vbox*
      (heading "Log, newest first")
      (clim3:vbrick 8)
      (clim3-gadgets:scroller (log-wrap demo))
      (clim3:vbrick 8)
      (toolbar (command-button "Clear" 'clear-log)))))))
