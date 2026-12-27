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
   ;; The name of the command that was chosen last, or NIL.
   (%chosen-command :initform nil :accessor chosen-command)
   ;; The name of the command that waits for an argument, or NIL.
   (%waiting-command :initform nil :accessor waiting-command)
   ;; What the header says when the last command said nothing.
   (%state-text :initform "" :accessor state-text)
   ;; True if the last command has said something.
   (%message-shown-p :initform nil :accessor message-shown-p)
   ;; What to say about a command that was given up, or NIL.
   (%given-up-text :initform nil :accessor given-up-text)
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

;;; Show STRING in the header until another command has been executed.
(defun show-message (string &optional (color *ink*))
  (setf (message-shown-p clim3:*application*) t)
  (setf (clim3:children (message clim3:*application*))
	(clim3:left (label (format nil "~a~@[  ~a~]"
				   (first-line string)
				   (given-up-text clim3:*application*))
			   *label-style* color))))

;;; Show STRING, which says how things are, in the header.  It comes back
;;; after a command that says nothing.
(defun show-state (string)
  (setf (state-text clim3:*application*) string)
  (show-message string))

(defparameter *header-height* 48)

(defun show-view (view title message button zone)
  (let ((application clim3:*application*))
    (stop-activity (clim3:current-view application))
    (setf (given-up-text application) nil)
    (setf (message application) (clim3:hscroll))
    (setf (clim3:children (header application))
	  (clim3:vbrick
	   *header-height*
	   (panel
	    (limit-width
	     *header-width*
	     (clim3:border
	      6
	      (clim3:hbox*
	       (clim3:hbrick 14)
	       (clim3:hsnug (clim3:left (label title *title-style*)))
	       (clim3:hbrick 20)
	       (message application)
	       (clim3:hbrick 14)
	       (clim3:hbrick 80 button))))
	    (clim3-gadgets:background-color clim3-gadgets:*theme*))))
    (setf (clim3:children (content application))
	  (let ((zone (limit-width (page-width view) zone))
		(height (page-height view)))
	    (if (null height) zone (make-page height zone))))
    (setf (clim3:current-view application) view)
    (show-state message)
    (when (window-p application)
      (start-activity view))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands that wait for an argument.
;;;
;;; A prompt pane says what is asked for.  When the user presses the escape
;;; key, or chooses another command meanwhile, the header says that the
;;; command was given up.

(defmethod clim3-presentation:note-requests :after
    ((application demo-application))
  (let ((request (first (clim3-presentation:requests-of application))))
    (unless (or (null request)
		(typep (clim3:input-context-type request) 'clim3:command-type))
      (setf (waiting-command application) (chosen-command application)))))

(defun report-given-up (application command-name)
  (let ((text (format nil "~a was given up."
		      (clim3:command-label command-name))))
    (setf (given-up-text application) nil)
    (show-message text)
    (setf (given-up-text application) text)))

;;; If a command is still waiting when an action is returned, then that
;;; action takes its place.
(defmethod clim3:acquire-action :around ((view demo))
  (let* ((application clim3:*application*)
	 (action (call-next-method))
	 (name (if (consp action) (first action) action))
	 (waiting (shiftf (waiting-command application) nil)))
    (setf (given-up-text application) nil)
    (setf (message-shown-p application) nil)
    (unless (or (null waiting) (eq waiting name))
      (report-given-up application waiting))
    (setf (chosen-command application) name)
    action))

(defmethod clim3:redisplay-application :after
    ((application demo-application))
  (setf (waiting-command application) nil)
  (unless (message-shown-p application)
    (show-state (state-text application))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command start (name)
  (let* ((demo (make-instance name))
	 (zone (let ((*demo-in-preparation* demo)) (make-zone demo))))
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
  (setf (waiting-command application) nil)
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

;;; Return the page that APPLICATION shows, or NIL if it cannot be scrolled.
(defun page (application)
  (let ((zone (clim3:children (content application))))
    (if (typep zone 'page) zone nil)))

(clim3:define-command scroll-page ((count integer))
  (let ((page (page clim3:*application*)))
    (unless (null page)
      (clim3:scroll-by-units (page-view page) :vertical :page count))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Entry point.

;;; The tab key visits the zones in the order of the children.  The header
;;; is the last child, so that the first zone it comes to is one of the
;;; demo, and not the button for leaving it.
(defun make-root-zone (application)
  (clim3:frame
   0 900 nil 0 640 nil
   (panel (clim3:pile*
	   (clim3:vbox* (clim3:vbrick *header-height*)
			(clim3:sponge (content application)))
	   (clim3:vbox* (header application)
			(clim3:sponge))))))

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
;;; command is about to be read.  A command that is waiting then has been
;;; aborted.
(defmethod clim3:command-loop-iteration :before
    ((application demo-application) view)
  (unless (window-p application)
    (setf (window-p application) t)
    (start-activity view))
  (let ((waiting (shiftf (waiting-command application) nil)))
    (unless (null waiting)
      (report-given-up application waiting)))
  ;; What is asked for from now on is not for the last command.
  (setf (chosen-command application) nil))
