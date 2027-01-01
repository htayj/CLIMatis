(cl:in-package #:clim3-listener)

(clim3:define-rendition listener-error (:inherit clim3:error-message))

(defparameter *command-table*
  (clim3:make-command-table
   :commands '(clim3:evaluate-form describe-object describe-class
	       describe-function describe-package set-package
	       list-directory show-file help clim3:quit)
   :menu '(("Listener" ("Set package" set-package) ("Help" help) ("Quit" clim3:quit))
	   ("Describe" ("Object" describe-object) ("Class" describe-class)
	    ("Function" describe-function) ("Package" describe-package))
	   ("Files" ("List directory" list-directory) ("Show file" show-file)))))

(clim3:define-application listener ()
  ((%package :initarg :package :accessor working-package)
   (%package-button :initform (clim3:wrap) :reader package-button))
  (:default-initargs :package (find-package '#:cl-user))
  (:command-table *command-table*)
  (:title "Common Lisp Listener")
  (:size 1024 680)
  (:panes
   (controls (toolbar clim3:*application*))
   (results (clim3:output-pane :lines 24 :limit nil))
   (input (clim3:command-pane :prompt "Listener" :columns 64
			      :transcript-lines 4 :grow-transcript-p t))
   (inspection (clim3:wrap
		(clim3:paragraph "Click a value to inspect it here. Click a slot value to follow it."
				 :rendition 'clim3:informational-message)))
   (mode (clim3:status-pane))
   (hints (clim3:pointer-documentation-pane
	   :default "Click a value to inspect it. Shift-drag to mark; Ctrl-C copies.")))
  (:layouts
   (main
    (clim3-gadgets:initial-workspace
     (clim3-gadgets:hsplit
      (list (clim3-gadgets:vsplit
             (list (clim3-gadgets:themed-pane results :label "Listener")
                   (clim3-gadgets:themed-pane input))
             :default '(4 1))
            (clim3-gadgets:themed-pane inspection :label "Inspector"))
      :default '(2 1))
     controls mode hints))))

(defun inspector (listener)
  (clim3:find-pane 'inspection listener))

(defun show-package (listener)
  (let ((name (package-name (working-package listener))))
    (setf (clim3:application-status listener)
	  (format nil "Lisp Listener  |  ~a  |  Type a command or a Lisp form. Tab completes." name)
	  (clim3:child (package-button listener))
	  (clim3-gadgets:button (clim3-gadgets:text (format nil "Package: ~a" name))
				'set-package))))

;;; The reader as well as the command needs the package.  A form can change it.
(defmethod clim3:command-loop-iteration :around ((listener listener) view)
  (let* ((*package* (working-package listener))
	 (name (package-name *package*)))
    (unwind-protect (call-next-method)
      (when (null (package-name *package*))
	(setf *package* (find-package '#:cl-user)))
      (unless (and (eq *package* (working-package listener))
		   (equal name (package-name *package*)))
	(setf (working-package listener) *package*)
	(show-package listener)))))

(defmethod clim3:handle-command-error ((listener listener) condition)
  (when (null clim3-ext:*input-context*)
    (let ((stream (clim3:interactor-stream listener))
	  (*print-circle* t)
	  (*print-level* 6)
	  (*print-length* 20)
	  (*print-readably* nil))
      (clim3:with-rendition (stream 'listener-error)
	(format stream "~&Error: ~a~%"
		(handler-case (princ-to-string condition)
		  (error () "The condition could not be printed.")))))
    (clim3:abort)))

(defun toolbar (listener)
  (show-package listener)
  (clim3:hsponge
   (clim3:hbox* (clim3:menu-bar-pane)
		(clim3:hbrick 10)
		(package-button listener)
		(clim3:sponge)
		(clim3-gadgets:button (clim3-gadgets:text "Help") 'help)
		(clim3:hbrick 6)
		(clim3-gadgets:button (clim3-gadgets:text "Quit") 'clim3:quit))))

(defun listener (&key port new-process (package '#:cl-user))
  "Run a Listener in PACKAGE. Forms run in this Lisp image, without a sandbox."
  (let ((package (or (find-package package) (error "No package named ~a." package))))
    (clim3:run-application (make-instance 'listener :package package)
			   :port port :new-process new-process)))
