(cl:in-package #:clim3-demo-typeout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The tools that some neighbours lend each other.  The window has no
;;; place for questions and none for lists.  A question appears at the
;;; bottom of the window, and a list at the top, and both go away again.

(define-demo typeout
    (;; The most recent one first.
     (%loans :initform '() :accessor loans)
     ;; All that has happened, as strings, the most recent one first.
     (%events :initform '() :accessor events)
     (%shelf :initform (clim3:wrap) :reader shelf))
  :title "Typein and typeout"
  :group :input
  :page-width 1000
  :documentation "Questions come at the bottom, and lists at the top."
  :commands (lend describe-tool take-back show-loans show-history)
  :keystrokes (((#\l) lend)
	       ((#\t) take-back)
	       ((#\s) show-loans)
	       ((#\h) show-history)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tools and neighbours.

(defclass named-object ()
  ((%name :initarg :name :reader name)))

(defmethod clim3:unparse (type (object named-object) stream view)
  (declare (ignore type view))
  (clim3:write-token (name object) stream))

(defclass tool (named-object) ())

(defclass neighbour (named-object) ())

(defun make-named-objects (class names)
  (loop for name in names
	collect (make-instance class :name name)))

(defparameter *tools*
  (make-named-objects
   'tool '("angle grinder" "axe" "belt sander" "bench vice" "bolt cutter"
	   "chisel set" "circular saw" "clamp" "crowbar" "drill" "extension lead"
	   "file" "garden hose" "glue gun" "hammer" "hand saw" "hedge trimmer"
	   "jack" "jigsaw" "ladder" "lawn mower" "level" "mallet" "mitre box"
	   "multimeter" "paint roller" "plane" "pliers" "pressure washer" "rake"
	   "router" "shovel" "socket set" "soldering iron" "spade" "spanner set"
	   "staple gun" "step stool" "tape measure" "tile cutter" "toolbox"
	   "trowel" "wheelbarrow" "wire brush" "workbench")))

(defparameter *neighbours*
  (make-named-objects
   'neighbour '("Ada" "Ben" "Cleo" "Dana" "Emma" "Finn" "Gwen" "Hugo")))

(defclass loan ()
  ((%tool :initarg :tool :reader tool-of)
   (%neighbour :initarg :neighbour :reader neighbour-of)))

(defun find-loan (tool &optional (demo (current-demo)))
  (find tool (loans demo) :key #'tool-of :test #'eq))

(clim3:define-presentation-type any-neighbour (clim3:member-type) ()
  (:default-initargs :choices *neighbours* :name-key #'name))

(defmethod clim3:describe-type ((type any-neighbour) stream)
  (write-string "a neighbour" stream))

;;; Which tools are lent is not always the same, so the names are looked up
;;; each time.
(clim3:define-presentation-type tool-type () ())

(defgeneric tools-of-type (type))

(defmethod tools-of-type ((type tool-type))
  *tools*)

(clim3:define-presentation-type tool-on-the-shelf (tool-type) ())

(defmethod tools-of-type ((type tool-on-the-shelf))
  (remove-if #'find-loan *tools*))

(defmethod clim3:describe-type ((type tool-on-the-shelf) stream)
  (write-string "a tool on the shelf" stream))

(clim3:define-presentation-type lent-tool (tool-type) ())

(defmethod tools-of-type ((type lent-tool))
  (mapcar #'tool-of (loans (current-demo))))

(defmethod clim3:describe-type ((type lent-tool) stream)
  (write-string "a tool that is lent" stream))

(defun tool-names (type)
  (loop for tool in (tools-of-type type)
	collect (cons (name tool) tool)))

(defmethod clim3:ptypep (object (type tool-type))
  (and (member object (tools-of-type type) :test #'eq) t))

;;; Return the only tool with a name that starts with TOKEN, or NIL.
(defun find-named-tool (token)
  (let ((tools (remove-if-not
		(lambda (tool)
		  (eql 0 (search token (name tool) :test #'char-equal)))
		*tools*)))
    (if (= (length tools) 1) (first tools) nil)))

(defun tool-text (tool)
  (let ((loan (find-loan tool)))
    (if (null loan)
	(format nil "The ~a is on the shelf." (name tool))
	(format nil "The ~a is with ~a."
		(name tool) (name (neighbour-of loan))))))

;;; If the text names a tool that can not be chosen, say where it is.
(defmethod clim3:parse ((type tool-type) buffer view)
  (declare (ignore view))
  (let ((token ""))
    (handler-bind
	((clim3:parse-error*
	   (lambda (condition)
	     (declare (ignore condition))
	     (let ((tool (find-named-tool token)))
	       (unless (or (null tool) (clim3:ptypep tool type))
		 (clim3:signal-parse-error
		  buffer :extendable-p nil :message (tool-text tool)))))))
      (clim3-presentation:parse-name
       (tool-names type) buffer
       (lambda (buffer) (setf token (clim3:read-text-token buffer)))))))

(defmethod clim3:completions ((type tool-type) buffer view)
  (declare (ignore view))
  (clim3-presentation:complete-names (tool-names type) buffer))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The shelf.

(defmethod clim3:presentation-content
    (type (object named-object) (view typeout))
  (declare (ignore type))
  (clim3:border 3 (label (name object))))

;;; In a line of text, an object is on the same baseline as the words.
(defclass line-of-text () ())

(defmethod clim3:presentation-content
    (type (object named-object) (view line-of-text))
  (declare (ignore type))
  (label (name object)))

(defparameter *lent-color* (clim3:make-color 0.6 0.6 0.65))

(defun shelf-entry (tool demo)
  (clim3:vsnug
   (clim3:left
    (if (null (find-loan tool demo))
	(clim3:present tool :type 'tool-on-the-shelf :view demo)
	(clim3:border 3 (label (name tool) *label-style* *lent-color*))))))

(defun fill-shelf (demo)
  (setf (clim3:child (shelf demo))
	(clim3:hbox
	 (loop with column-length = (ceiling (length *tools*) 3)
	       for start from 0 below (length *tools*) by column-length
	       for end = (min (length *tools*) (+ start column-length))
	       collect (clim3:vbox
			(append (loop for tool in (subseq *tools* start end)
				      collect (shelf-entry tool demo))
				(list (clim3:sponge))))))))

(defun record-event (demo control &rest arguments)
  (let ((event (apply #'format nil control arguments)))
    (push event (events demo))
    (show-message event)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

;;; The command loop asks for what is missing.
(clim3:define-command lend ((tool tool-on-the-shelf) (neighbour any-neighbour))
  (let ((demo (current-demo)))
    (push (make-instance 'loan :tool tool :neighbour neighbour) (loans demo))
    (fill-shelf demo)
    (record-event demo "~a has the ~a." (name neighbour) (name tool))))

(clim3:define-command describe-tool ((tool tool-type))
  (show-message (tool-text tool)))

(clim3:define-translator tool-description (tool-on-the-shelf clim3:command)
    (:documentation (lambda (tool stream)
		      (format stream "Describe the ~a" (name tool))))
  (tool)
  `(describe-tool ,tool))

(defun write-presentation (object type stream)
  (clim3:with-output-as-zone
      (stream (clim3:present object :type type
				    :view (make-instance 'line-of-text)))))

(defun write-loans (stream demo)
  (dolist (loan (reverse (loans demo)))
    (write-presentation (tool-of loan) 'lent-tool stream)
    (format stream " is with ")
    (write-presentation (neighbour-of loan) 'any-neighbour stream)
    (terpri stream)))

;;; The list covers the header, so it says itself how it goes away.
(defun write-how-to-close (stream)
  (format stream "~%A click, Escape or Space closes this list.~%"))

(clim3:define-command show-loans ()
  (let ((demo (current-demo)))
    (clim3:with-typeout (stream)
      (if (null (loans demo))
	  (format stream "Everything is on the shelf.~%")
	  (write-loans stream demo))
      (write-how-to-close stream))))

;;; The list is there to choose from while the question is asked.
(clim3:define-command take-back ()
  (let ((demo (current-demo)))
    (cond ((null (loans demo))
	   (show-loans))
	  (t
	   (clim3:with-typeout (stream)
	     (write-loans stream demo))
	   (let ((loan (find-loan (clim3:accept
				   'lent-tool :prompt "Which tool is back?"))))
	     (setf (loans demo) (remove loan (loans demo)))
	     (fill-shelf demo)
	     (record-event demo "~a has brought back the ~a."
			   (name (neighbour-of loan))
			   (name (tool-of loan))))))))

(clim3:define-command show-history ()
  (let ((events (events (current-demo))))
    (clim3:with-typeout (stream)
      (if (null events)
	  (format stream "Nothing has happened yet.~%")
	  (loop for event in (reverse events)
		for number from 1
		do (format stream "~d.  ~a~%" number event)))
      (write-how-to-close stream))))

;;; There is something to see from the start.
(defun lend-some-tools (demo)
  (loop for (tool-index neighbour-index) in '((9 0) (19 2) (30 5))
	for tool = (elt *tools* tool-index)
	for neighbour = (elt *neighbours* neighbour-index)
	do (push (make-instance 'loan :tool tool :neighbour neighbour)
		 (loans demo))
	   (push (format nil "~a has the ~a." (name neighbour) (name tool))
		 (events demo))))

(defmethod make-zone ((demo typeout))
  (lend-some-tools demo)
  (fill-shelf demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Lend" 'lend)
	     (command-button "Take back" 'take-back)
	     (command-button "Who has what" 'show-loans)
	     (command-button "History" 'show-history))
    (clim3:vbrick 12)
    (heading "On the shelf")
    (clim3:vbrick 6)
    (clim3:sponge (clim3:vscroll (shelf demo))))))
