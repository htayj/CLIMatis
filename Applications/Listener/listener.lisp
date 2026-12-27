(cl:in-package #:clim3-listener)

(defparameter *command-table*
  (clim3:make-command-table
   :commands '(clim3:evaluate-form describe-object describe-class
	       describe-function describe-package set-package
	       list-directory show-file help clim3:quit)))

(defclass listener (clim3:standard-application)
  ((%package :initarg :package :accessor working-package)
   (%package-button :initform (clim3:wrap) :reader package-button)
   (%inspector :initform (clim3:wrap) :reader inspector))
  (:default-initargs
   :package (find-package '#:cl-user)
   :command-table *command-table*))

(defun show-package (listener)
  (let ((name (package-name (working-package listener))))
    (setf (clim3:child (package-button listener))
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
      (clim3:with-text-color (stream (clim3:make-color 0.7 0.1 0.1))
	(format stream "~&Error: ~a~%"
		(handler-case (princ-to-string condition)
		  (error () "The condition could not be printed.")))))
    (clim3:abort)))

(defun toolbar (listener)
  (clim3:hsponge
   (clim3:hbox* (package-button listener)
		(clim3:hbrick 10)
		(clim3-gadgets:text "Type a command or a Lisp form.  Tab completes.")
		(clim3:sponge)
		(clim3-gadgets:button (clim3-gadgets:text "Help") 'help)
		(clim3:hbrick 6)
		(clim3-gadgets:button (clim3-gadgets:text "Quit") 'clim3:quit))))

(defmethod clim3:make-application-window ((listener listener))
  (show-package listener)
  (setf (clim3:child (inspector listener))
	(clim3:paragraph "Click a value to inspect it here. Click a slot value to follow it."))
  (let ((line (clim3:interactor-pane :command-prompt "Listener" :focused-p t
				     :columns 64 :transcript-lines 160
				     :transcript-limit 10000)))
    (clim3:window
     (clim3:frame
      0 1024 nil 0 680 nil
      (clim3-gadgets:framed
       (clim3:vbox*
	(clim3:vsnug (toolbar listener))
	(clim3:vbrick 10)
	(clim3:sponge
	 (clim3-gadgets:hsplit
	  (list (clim3:hsponge line)
		(clim3:border 8 (clim3-gadgets:labelled (inspector listener) "Inspector")))
	  :default '(2 1))))
       :thickness 0 :padding 12 :background (clim3:make-color 1 1 1)))
     :title "Common Lisp Listener")))

(defun listener (&key port new-process (package '#:cl-user))
  "Run a Listener in PACKAGE. Forms run in this Lisp image, without a sandbox."
  (let ((package (or (find-package package) (error "No package named ~a." package))))
    (clim3:run-application (make-instance 'listener :package package)
			   :port port :new-process new-process)))
