(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The application.  There is a single window that contains a header
;;; and below it either the launcher or the demo that is running.

(defclass demo-application (clim3:standard-application)
  (;; The name of a demo to start right away, or NIL.
   (%start :initarg :start :reader start-name)
   (%header :initform (clim3:wrap) :reader header)
   (%message :initform (clim3:wrap) :accessor message)
   (%content :initform (clim3:wrap) :reader content)
   ;; True if there is a window.
   (%window-p :initform nil :accessor window-p))
  (:default-initargs :current-view (make-instance 'launcher)))

;;; Return the demo that is running, or NIL if there is none.
(defun current-demo ()
  (if (boundp 'clim3:*application*)
      (let ((view (clim3:current-view clim3:*application*)))
	(if (typep view 'demo) view nil))
      nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The header.

(defun first-line (string)
  (subseq string 0 (position #\Newline string)))

;;; Show STRING in the header until another view becomes current.
(defun show-message (string &optional (color *ink*))
  (setf (clim3:children (message clim3:*application*))
	(clim3:left (label (first-line string) *label-style* color))))

(defun show-view (view title message button zone)
  (let ((application clim3:*application*))
    (stop-activity (clim3:current-view application))
    (setf (message application) (clim3:hscroll))
    (setf (clim3:children (header application))
	  (clim3:vbrick
	   48
	   (panel
	    (clim3:border
	     6
	     (clim3:hbox*
	      (clim3:hbrick 14)
	      (clim3:hsnug (clim3:left (label title *title-style*)))
	      (clim3:hbrick 20)
	      (message application)
	      (clim3:hbrick 14)
	      (clim3:hbrick 80 button)))
	    (clim3-gadgets:background-color clim3-gadgets:*theme*))))
    (setf (clim3:children (content application)) zone)
    (setf (clim3:current-view application) view)
    (show-message message)
    (when (window-p application)
      (start-activity view))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command start (name)
  (let* ((demo (make-instance name))
	 (zone (make-zone demo)))
    (show-view demo (title demo) (or (documentation name 'type) "")
	       (command-button "Back" 'back) zone)))

(clim3:define-command back ()
  (show-view (make-instance 'launcher) "CLIM3 demos"
	     "Click on a demo to start it.  Alt-Left returns here, and Control-q quits."
	     (command-button "Quit" 'quit) (make-launcher-zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Errors.
;;;
;;; An error in a command is reported in the header, and the demo goes
;;; on.  An error while an action is being acquired means that the
;;; zones can not be shown.  Then the demo is abandoned, because the
;;; error would happen again immediately, but an error while the
;;; launcher is shown is not handled.

(defvar *catch-errors* t)

(defun report-error (condition)
  (let ((message (substitute #\Space #\Newline
			     (format nil "Error: ~a" condition))))
    (format *error-output* "~&~a~%" message)
    (show-message message *warning-color*)))

(defmethod clim3:handle-command-error
    ((application demo-application) condition)
  (when *catch-errors*
    (let ((acquiring-p (not (null clim3-ext:*command-table*))))
      (when (and acquiring-p (not (null (current-demo))))
	(back)
	(setf acquiring-p nil))
      (unless acquiring-p
	(report-error condition)
	(clim3:abort)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keystrokes.

(defmethod clim3:unbound-keystrokes ((application demo-application) sequence)
  (let ((action (keystroke-action (clim3:current-view application)
				  (first (last sequence)))))
    (unless (null action)
      (clim3:supply action 'clim3:command))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Entry point.

(defun make-root-zone (application)
  (clim3:frame
   0 900 nil 0 640 nil
   (panel (clim3:vbox* (header application)
		       (clim3:sponge (content application))))))

(defmethod clim3:make-application-window ((application demo-application))
  (back)
  (unless (null (start-name application))
    (start (start-name application)))
  (make-root-zone application))

;;; Run the demo application in a window on PORT, or on a new port if
;;; PORT is NIL.  If START is not NIL, it is the name of a demo to
;;; start right away.  Return when the user quits or closes the
;;; window.
(defun demo (&key port start)
  (let ((application (make-instance 'demo-application :start start)))
    (unwind-protect (clim3:run-application application :port port)
      (stop-activity (clim3:current-view application)))))

;;; A thread of a demo needs a window, and there is one when the first
;;; command is about to be read.
(defmethod clim3:command-loop-iteration :before
    ((application demo-application) view)
  (unless (window-p application)
    (setf (window-p application) t)
    (start-activity view)))
