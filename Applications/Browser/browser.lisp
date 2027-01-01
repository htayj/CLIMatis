(cl:in-package #:clim3-browser)

;;;; An application that shows what a package exports.  It has two layouts,
;;;; and it uses each kind of pane.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The model.

(defclass entry ()
  ((%object :initarg :object :reader object)))

(defmethod clim3:unparse (type (object entry) stream view)
  (declare (ignore type view))
  (write-string (string-downcase (symbol-name (object object))) stream))

(defun package-entries (package)
  (let ((symbols '()))
    (do-external-symbols (symbol package)
      (push symbol symbols))
    (loop for symbol in (sort symbols #'string<)
	  collect (make-instance 'entry :object symbol))))

;;; Return a list of descriptions of what SYMBOL names.  Each one consists of
;;; a title and strings.
(defun descriptions (symbol)
  (flet ((lambda-list (function)
	   (format nil "Arguments: ~:[none~;~:*~(~{~a~^ ~}~)~]"
		   (clim3-application::operator-lambda-list function)))
	 (documentation-of (kind)
	   (let ((string (documentation symbol kind)))
	     (if (null string) '() (list string)))))
    (append
     (cond ((not (fboundp symbol))
	    '())
	   ((not (null (macro-function symbol)))
	    (list (list* "Macro" (lambda-list (macro-function symbol))
			 (documentation-of 'function))))
	   ((typep (fdefinition symbol) 'generic-function)
	    (list (list* "Generic function"
			 (lambda-list (fdefinition symbol))
			 (format nil "Methods: ~d"
				 (length (closer-mop:generic-function-methods
					  (fdefinition symbol))))
			 (documentation-of 'function))))
	   (t
	    (list (list* "Function" (lambda-list (fdefinition symbol))
			 (documentation-of 'function)))))
     (if (null (find-class symbol nil))
	 '()
	 (list (list* "Class"
		      (format nil "Superclasses: ~(~{~s~^ ~}~)"
			      (mapcar #'class-name
				      (closer-mop:class-direct-superclasses
				       (find-class symbol))))
		      (documentation-of 'type))))
     (if (boundp symbol)
	 (list (list* "Variable" (documentation-of 'variable)))
	 '()))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the panes show.

(defun entries-zone (application)
  (clim3:border
   6 (clim3:vbox (loop for entry in (entries application)
		       collect (clim3:vsnug (clim3:left (clim3:present entry)))))))

(defun title-zone (string)
  (clim3:vsnug
   (clim3:left (clim3-text:text string nil nil :rendition 'clim3:heading))))

(defun paragraph-zone (string)
  (clim3:vsnug (clim3:paragraph string :rendition 'clim3:ordinary-text)))

(defun details-zone (application)
  (let ((entry (chosen application)))
    (clim3:border
     10
     (clim3:vbox
      (if (null entry)
	  (list (paragraph-zone "Nothing is chosen."))
	  (cons (title-zone (clim3:present-to-string entry))
		(or (loop for (title . lines) in (descriptions (object entry))
			  collect (clim3:vbrick 10)
			  collect (title-zone title)
			  append (mapcar #'paragraph-zone lines))
		    (list (paragraph-zone "This is only a symbol.")))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command show-all ()
  (setf (clim3:current-layout clim3:*application*) 'both))

(clim3:define-command show-list ()
  (setf (clim3:current-layout clim3:*application*) 'list-only))

(clim3:define-command choose-entry ((entry entry))
  (setf (chosen clim3:*application*) entry)
  (setf (clim3:application-status clim3:*application*)
	(format nil "~a is chosen." (clim3:present-to-string entry))))

(defparameter *command-table*
  (clim3:make-command-table
   :commands '(show-all show-list choose-entry clim3:quit)
   :keystrokes '((((#\a)) show-all) (((#\l)) show-list) (((#\q)) clim3:quit))
   :menu '(("File" ("Quit" clim3:quit))
	   ("View" ("List and details" show-all) ("List only" show-list)))))

(clim3:define-translator choose (entry clim3:command)
    (:command-table *command-table*
     :documentation (lambda (entry stream)
		      (format stream "Show ~a" (clim3:present-to-string entry))))
  (entry)
  `(choose-entry ,entry))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The application.

(defun browser-frame (bar content help status)
  (clim3-gadgets:surround
   (clim3:vbox*
    bar (clim3:sponge content)
    (clim3:vsnug (clim3-gadgets:themed-pane help :role 'clim3:pointer-documentation-label))
    (clim3:vsnug (clim3-gadgets:themed-pane status :role 'clim3:mode-line)))))

(clim3:define-application browser ()
  ((%entries :initarg :entries :reader entries)
   (%chosen :initform nil :accessor chosen))
  (:command-table *command-table*)
  (:panes (bar (clim3:menu-bar-pane))
	  (entries :display #'entries-zone :redisplay :explicit)
	  (details :display #'details-zone)
	  (help (clim3:pointer-documentation-pane))
	  (status (clim3:status-pane :default "Click on an entry.")))
  (:layouts
   (both (browser-frame
	  bar (clim3:hbox* (clim3:hframe 150 250 250 (clim3:vscroll entries))
			   (clim3:sponge (clim3:vscroll details)))
	  help status))
   (list-only (browser-frame bar (clim3:vscroll entries) help status)))
  (:size 900 640))

;;; Show what PACKAGE exports.
(defun browse (&key (package '#:clim3) port)
  (clim3:run-application
   (make-instance 'browser
     :entries (package-entries package)
     :title (format nil "Package ~(~a~)" (package-name package)))
   :port port))
