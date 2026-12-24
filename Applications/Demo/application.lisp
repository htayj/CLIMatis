(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The application.  There is a single window that contains a header
;;; and below it either the launcher or the demo that is running.

(defclass demo-application (clim3:application)
  ((%current-view :initform (make-instance 'launcher)
		  :accessor clim3:current-view)
   (%header :initform (clim3:wrap) :reader header)
   (%message :initform (clim3:wrap) :accessor message)
   (%content :initform (clim3:wrap) :reader content)
   ;; True if there is a window.
   (%window-p :initform nil :accessor window-p)))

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
	     "Click on a demo to start it.  Escape returns here, and q quits."
	     (command-button "Quit" 'quit) (make-launcher-zone)))

(clim3:define-command quit ()
  (throw 'quit nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Errors.
;;;
;;; An error in a command is reported in the header, and the demo goes
;;; on.  A demo whose zones can not be shown is abandoned instead,
;;; because the error would happen again immediately.  An error while
;;; the launcher is shown is not handled.

(defvar *catch-errors* t)

(defvar *launcher-waiting-p* nil)

(defun report-error (condition)
  (let ((message (substitute #\Space #\Newline
			     (format nil "Error: ~a" condition))))
    (format *error-output* "~&~a~%" message)
    (show-message message *warning-color*)))

(clim3:define-command abandon-demo (condition)
  (back)
  (report-error condition))

(defmethod clim3:acquire-action :around ((view demo))
  (block nil
    (handler-bind ((error (lambda (condition)
			    (when *catch-errors*
			      (return `(abandon-demo ,condition))))))
      (call-next-method))))

(defmethod clim3:acquire-action :around ((view launcher))
  (let ((*launcher-waiting-p* t))
    (call-next-method)))

(defmethod clim3:command-loop-iteration :around
    ((application demo-application) view)
  (block nil
    (handler-bind ((error (lambda (condition)
			    (when (and *catch-errors*
				       (not *launcher-waiting-p*))
			      (return (report-error condition))))))
      (call-next-method))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keystrokes.

(defmethod keystroke-action ((launcher launcher) keystroke)
  (if (equal keystroke '(#\q)) 'quit nil))

(defun receive-keystroke (keystroke)
  (cond ((null keystroke)
	 ;; A key that does not give any keystroke, such as shift.
	 nil)
	((not (null clim3-ext:*input-context*))
	 (when (equal keystroke '(#\Esc))
	   (clim3:abort)))
	((and (equal keystroke '(#\Esc))
	      (not (null (current-demo))))
	 (throw :accept 'back))
	(t
	 (let ((action (keystroke-action
			(clim3:current-view clim3:*application*) keystroke)))
	   (unless (null action)
	     (throw :accept action))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Entry point.

(defun make-root-zone (application)
  (clim3:frame
   0 900 nil 0 640 nil
   (panel (clim3:vbox* (header application)
		       (clim3:sponge (content application))))))

;;; Run the demo application in a window on PORT, or on a new port if
;;; PORT is NIL.  If START is not NIL, it is the name of a demo to
;;; start right away.  Return when the user quits or closes the
;;; window.
(defun demo (&key port start)
  (let* ((clim3:*port* (or port (clim3:make-port :default)))
	 (clim3:*application* (make-instance 'demo-application))
	 (clim3:*button-handler* clim3:*null-button-handler*)
	 (clim3:*key-handler*
	   (make-instance 'clim3:read-keystroke-key-handler
	     :receiver #'receive-keystroke))
	 (root (make-root-zone clim3:*application*)))
    (back)
    (unless (null start)
      (start start))
    (clim3:connect root clim3:*port*)
    (unwind-protect
	 (catch 'quit
	   (setf (window-p clim3:*application*) t)
	   (start-activity (clim3:current-view clim3:*application*))
	   (handler-case (clim3:command-loop)
	     (clim3:close-requested () nil)))
      (unwind-protect
	   (stop-activity (clim3:current-view clim3:*application*))
	(clim3:disconnect root clim3:*port*)))
    nil))
