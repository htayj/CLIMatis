(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class INTERACTOR-PANE.
;;;
;;; An application that has such a pane in one of its windows lets the
;;; user type the answer to a request, which is an action for the command
;;; loop, or whatever ACCEPT asks for.  The pane shows the prompt, a text
;;; field, and a line that says what is wrong or what can be typed.
;;; Without a pane, only the pointer and the keystrokes of the command
;;; table can answer the command loop, and there is a pane for a while when
;;; ACCEPT asks for something.  See the class TYPEIN.
;;;
;;; For each request there is a session with a field of its own, so an
;;; inner request does not disturb what has been typed for an outer one.

(defclass clim3:interactor-pane (listed-pane clim3:wrap)
  (;; What to show in the place of the prompt when an action is asked for.
   (%command-prompt :initarg :command-prompt :reader command-prompt)
   ;; The natural width of the field, in characters.
   (%columns :initarg :columns :reader columns)
   ;; The session for the innermost request, or NIL.
   (%session :initform nil :accessor session)
   ;; True if the next field gets the focus because the last one had it.
   (%keeps-focus-p :initarg :focused-p :accessor keeps-focus-p)
   (%prompt-wrap :initform (clim3:wrap) :reader prompt-wrap)
   (%field-wrap :initform (clim3:wrap) :reader field-wrap)
   (%status-wrap :initform (clim3:wrap) :reader status-wrap)
   ;; What the last line shows.  See SHOW-STATUS.
   (%status :initform nil :accessor status)
   ;; The zone that contains the candidates while they are what the last line
   ;; shows, and an element (CANDIDATE . ZONE) for each of those.
   (%candidate-box :initform nil :accessor candidate-box)
   (%candidate-zones :initform '() :accessor candidate-zones))
  (:default-initargs :command-prompt "Command" :columns 40 :focused-p nil))

(defmethod clim3-ext:slot-roles append ((zone clim3:interactor-pane))
  '((%session :derived) (%keeps-focus-p :derived) (%prompt-wrap :derived)
    (%field-wrap :derived) (%status-wrap :derived) (%status :derived)
    (%candidate-box :derived) (%candidate-zones :derived)))

;;; An update does not disturb the user, whose text stays in the field.
(defmethod clim3-ext:own-children-p ((zone clim3:interactor-pane))
  t)

(defmethod clim3-ext:take-over ((old clim3:interactor-pane) new)
  (declare (ignore new))
  (show-prompt old)
  (let ((field (clim3:child (field-wrap old))))
    (unless (or (null field)
		(= (columns old) (clim3-gadgets::columns field)))
      (setf (slot-value field 'clim3-gadgets::%columns) (columns old))
      (setf (clim3:hsprawl (clim3-gadgets::field-line field)) nil))))

(defclass session ()
  ((%pane :initarg :pane :reader pane)
   (%field :accessor field)
   ;; The request, and one that is the same except that it has no default.
   ;; The default can only be chosen while there is no text.
   (%request :initarg :request :reader request)
   (%request-without-default :reader request-without-default)
   ;; The requests outside this one.
   (%outer-requests :initarg :outer-requests :reader outer-requests)
   (%incomplete-command-p :initarg :incomplete-command-p
			  :reader incomplete-command-p)
   ;; The contents and the position of the caret that the pane is about.
   (%known-elements :initform nil :accessor known-elements)
   (%known-caret :initform nil :accessor known-caret)))

(defclass interactor-field (clim3-gadgets:text-field)
  ((%session :initarg :session :reader session))
  (:default-initargs :edit-table clim3-gadgets:*text-field-table*))

(defun request-type (session)
  (clim3:input-context-type (request session)))

(defun command-session-p (session)
  (typep (request-type session) 'clim3:command-type))

(defun default-of (session)
  (clim3-presentation::default (request session)))

(defmethod initialize-instance :after ((session session) &key)
  (let ((request (request session)))
    (setf (slot-value session '%request-without-default)
	  (make-instance 'clim3:input-context
	    :type (clim3:input-context-type request)
	    :prompt (clim3:input-context-prompt request)
	    :tag (clim3-presentation::tag request)))
    (setf (field session)
	  (make-instance 'interactor-field
	    :session session
	    :columns (columns (pane session))
	    :prompt (if (null (default-of session))
			nil
			(clim3:present-to-string
			 (first (default-of session)) (request-type session)))
	    :on-activate (lambda (field value)
			   (declare (ignore field value))
			   (activate session))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the pane shows.

(defun line-of-text (string)
  (clim3:hscroll (clim3:left (clim3-gadgets:text string))))

;;; What the last line shows has the same margin as a name that can be
;;; clicked on.
(defun status-line (zone)
  (clim3:hscroll (clim3:left (clim3:border 3 zone))))

(defun show-prompt (pane)
  (let ((session (session pane)))
    (setf (clim3:child (prompt-wrap pane))
	  (line-of-text
	   (cond ((null session) "")
		 ((clim3:input-context-prompt (request session)))
		 ((command-session-p session) (command-prompt pane))
		 (t (sentence (clim3-presentation:type-description
			       (request-type session)))))))))

(defun sentence (string)
  (string-upcase string :end (min 1 (length string))))

(defparameter *shown-candidate-count* 8)

;;; The name of a candidate is a presentation of it, so a click on it
;;; answers the same request as a click on any other one.
(defun shown-type (candidate)
  (let ((type (clim3-presentation::candidate-type candidate)))
    (loop while (typep type '(or clim3:and-type clim3:satisfying-type))
	  do (setf type (clim3-presentation::leading-type type)))
    type))

(defun candidate-zone (candidate)
  (make-instance 'clim3:standard-presentation
    :gem (clim3-presentation::candidate-object candidate)
    :type (shown-type candidate)
    :content (clim3:border 3 (clim3-gadgets:text
			      (clim3-presentation::candidate-name
			       candidate)))))

;;; Return true if a zone for either one of two candidates looks and does the
;;; same.
(defun same-candidate-p (candidate1 candidate2)
  (flet ((same-p (test reader)
	   (funcall test
		    (funcall reader candidate1) (funcall reader candidate2))))
    (and (same-p #'string= #'clim3-presentation::candidate-name)
	 (same-p #'eql #'clim3-presentation::candidate-object)
	 (same-p #'eq (lambda (candidate) (class-of (shown-type candidate))))
	 (same-p #'string= (lambda (candidate)
			     (clim3-presentation:type-description
			      (shown-type candidate)))))))

;;; A candidate that was there before keeps its zone, which the pointer can be
;;; on while the user types.
(defun show-candidates (pane candidates)
  (let* ((rest (nthcdr *shown-candidate-count* candidates))
	 (before (candidate-zones pane))
	 (box (or (candidate-box pane) (clim3:hbox '())))
	 (now (loop for candidate in (ldiff candidates rest)
		    for known = (find candidate before
				      :key #'car :test #'same-candidate-p)
		    collect (or known
				(cons candidate (candidate-zone candidate))))))
    (setf (clim3:children box)
	  (append (loop for (nil . zone) in now
			collect zone
			collect (clim3:hbrick 6))
		  (if (null rest)
		      '()
		      (list (clim3:border
			     3 (clim3-gadgets:text
				(format nil "and ~d more" (length rest))))))))
    (setf (candidate-zones pane) now)
    (if (null (candidate-box pane))
	(setf (candidate-box pane) box
	      (clim3:child (status-wrap pane))
	      (clim3:hscroll (clim3:left box)))
	(clim3:scroll-to (clim3:child (status-wrap pane)) 0 nil))))

(defun error-zone (message)
  (status-line
   (clim3-text:text message
		    (clim3-gadgets:gadget-text-style clim3-gadgets:*theme*)
		    (clim3-gadgets:error-color clim3-gadgets:*theme*))))

;;; STATUS is a list of one of the following keywords and its argument:
;;; :ERROR and a message, :CANDIDATES and a list of candidates, or :HINT and
;;; a string.
(defun show-status (pane status)
  (unless (same-status-p (shiftf (status pane) status) status)
    (destructuring-bind (kind argument) status
      (cond ((eq kind :candidates)
	     (show-candidates pane argument))
	    (t
	     (setf (candidate-box pane) nil
		   (candidate-zones pane) '())
	     (setf (clim3:child (status-wrap pane))
		   (ecase kind
		     (:error (error-zone argument))
		     (:hint (status-line (clim3-gadgets:text argument))))))))))

;;; What the user types often does not change what there is to say.
(defun same-status-p (status1 status2)
  (and (eq (first status1) (first status2))
       (if (eq (first status1) :candidates)
	   (and (= (length (second status1)) (length (second status2)))
		(every #'same-candidate-p (second status1) (second status2)))
	   (equal (second status1) (second status2)))))

(defun show-session (pane session &optional (status '(:hint "")))
  (setf (session pane) session)
  (show-prompt pane)
  (show-status pane status)
  (setf (clim3:child (field-wrap pane))
	(if (null session)
	    (clim3-gadgets:text-field :columns (columns pane) :enabled-p nil)
	    (field session))))

(defparameter *prompt-height* 22)

(defparameter *status-height* 28)

(defmethod initialize-instance :after ((pane clim3:interactor-pane) &key)
  (setf (clim3:child pane)
	(column
	 (clim3:vbrick *prompt-height* (prompt-wrap pane))
	 (field-wrap pane)
	 (clim3:vbrick *status-height* (status-wrap pane))))
  (show-session pane nil))

;;; Return a pane.  COMMAND-PROMPT is the prompt for a command, and COLUMNS
;;; is the natural width of the field in characters.  If FOCUSED-P is true,
;;; the first field gets the focus, whatever it is for.
(defun clim3:interactor-pane
    (&key (command-prompt "Command") (columns 40) focused-p)
  (check-type command-prompt string)
  (check-type columns (integer 1))
  (make-instance 'clim3:interactor-pane
    :command-prompt command-prompt :columns columns :focused-p focused-p))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Following what the user does.

(defclass part-request (clim3:input-context)
  ((%session :initarg :session :reader session)
   ;; The indices in the text of what the object takes the place of.
   (%range :initarg :range :reader range)))

(defmethod clim3-ext:part-request-p ((context part-request))
  t)

(defun element-index (caret indices)
  (position-if (lambda (index) (>= index caret)) indices))

(defun contents (session)
  (multiple-value-bind (elements indices)
      (clim3-gadgets:text-elements (field session))
    (values elements indices
	    (element-index (clim3-gadgets:caret-index (field session))
			   indices))))

;;; What can be supplied depends on where the caret is, so the requests are
;;; replaced while the event loop is running.  WAIT-FOR-ANSWER has bound the
;;; variable for that.
(defun set-requests (session parts indices blank-p)
  (setf clim3-ext:*input-context*
	(append
	 (loop for (type start end) in parts
	       collect (make-instance 'part-request
			 :type type
			 :prompt (format nil "Choose ~a"
					 (clim3-presentation:type-description
					  type))
			 :tag nil
			 :session session
			 :range (cons (aref indices start)
				      (aref indices end))))
	 (list (if blank-p
		   (request session)
		   (request-without-default session)))
	 (outer-requests session)))
  (clim3-presentation::note-input-context (first clim3-ext:*input-context*)))

(defun hint (session reading parts)
  (if (null (clim3-presentation::failure reading))
      "Return enters this."
      (sentence (clim3-presentation:type-description
		 (if (null parts)
		     (request-type session)
		     (first (first parts)))))))

(defun show-failure (session reading indices)
  (multiple-value-bind (start end)
      (clim3-presentation::failure-bounds reading)
    (setf (clim3-gadgets:wrong-range (field session))
	  (cons (aref indices start) (aref indices end)))
    (show-status (pane session)
		 (list :error (clim3:parse-error-message
			       (clim3-presentation::failure reading))))))

;;; Show what the contents mean.  They are parsed once.  A text that is
;;; merely incomplete is not wrong until the user presses the return key.
(defun show-reading (session elements indices caret &optional activated-p)
  (setf (known-elements session) elements
	(known-caret session) caret)
  (let* ((reading (clim3-presentation::read-contents
		   (request-type session) elements))
	 (parts (clim3-presentation::parts-at reading caret))
	 (candidates (clim3-presentation::candidates-at reading caret)))
    (set-requests session parts indices
		  (clim3-presentation::blank-p elements))
    (cond ((not (or (null (clim3-presentation::failure reading))
		    (and (not activated-p)
			 (clim3-presentation::incomplete-p reading))))
	   (show-failure session reading indices))
	  (t
	   (setf (clim3-gadgets:wrong-range (field session)) nil)
	   (show-status (pane session)
			(if (null candidates)
			    (list :hint (hint session reading parts))
			    (list :candidates candidates)))))))

;;; Return true if SESSION is what the user is being asked for right now,
;;; and not in the background of a menu or of another request.
(defun current-session-p (session)
  (let ((request (clim3-ext:current-request)))
    (and (eq session (session (pane session)))
	 (not (null request))
	 (eq (clim3-presentation::tag request)
	     (clim3-presentation::tag (request session))))))

(defun follow-contents (session)
  (when (current-session-p session)
    (multiple-value-bind (elements indices caret) (contents session)
      (unless (and (eql caret (known-caret session))
		   (= (length elements) (length (known-elements session)))
		   (every #'eql elements (known-elements session)))
	(show-reading session elements indices caret)))))

;;; All that the user can do to the field is an event for it.  This way,
;;; one of them never causes more than one call of the parser.
(defmethod clim3:handle-event :around ((field interactor-field) event)
  (declare (ignore event))
  (multiple-value-prog1 (call-next-method)
    (follow-contents (session field))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Modifying the contents on behalf of the user, who can undo it.

;;; Put TEXT, which is a string or a fragment, in the place of what is
;;; between the indices START and END, and the caret after it.
(defun replace-text (session start end text)
  (let* ((field (field session))
	 (buffer (clim3-gadgets::buffer field)))
    (clim3-gadgets::operate
     field
     (lambda ()
       (clim3-edit:delete-region buffer (cons 0 start) (cons 0 end))
       (clim3-edit:insert buffer (cons 0 start) text)
       (clim3-gadgets::put-caret
	field (cons 0 (+ start (length (clim3-edit:text-string text)))))
       (setf (clim3-gadgets::selection-kind field) nil)))))

;;; Insert TEXT as above.  If it is at the end, and something else must
;;; follow, then insert a space as well.
(defun insert-part (session start end text)
  (let ((field (field session)))
    (replace-text session start end text)
    (when (= (clim3-gadgets:caret-index field)
	     (length (clim3-gadgets:value field)))
      (let ((elements (contents session)))
	(when (clim3-presentation::incomplete-p
	       (clim3-presentation::read-contents
		(request-type session)
		(concatenate 'vector elements " ")))
	  (clim3-edit:with-edit-step
	      ((clim3-gadgets::buffer field) :amend-p t)
	    (let ((end (clim3-gadgets:caret-index field)))
	      (replace-text session end end " "))))))))

(defun object-fragment (object label)
  (let ((string (substitute #\Space #\Newline
			    (clim3:present-to-string object label))))
    (when (string= string "")
      (setf string (clim3-presentation:type-description label)))
    (clim3-edit:make-fragment
     string
     (list (list 0 (length string) (clim3:buffer-object object label))))))

;;; An object for a part of the text goes into the text.
(defmethod clim3-presentation::supply-to
    ((context part-request) object label gesture)
  (declare (ignore gesture))
  (let ((session (session context))
	(label (or label (clim3:input-context-type context))))
    (destructuring-bind (start . end) (range context)
      (insert-part session start end (object-fragment object label)))
    (follow-contents session)
    (clim3:focus (field session))
    t))

;;; Return what completes TYPED, and true if that is an entire token.
(defun completion-of (typed candidates)
  (multiple-value-bind (text only-p)
      (clim3:common-completion
       (clim3-presentation::candidate-completions candidates))
    (cond ((null text)
	   (values typed nil))
	  ((and (not only-p)
		(string/= typed "")
		(char= (char typed 0) #\")
		(or (string= text "") (char/= (char text 0) #\")))
	   ;; The user wants quotes.
	   (values (concatenate 'string "\"" text) nil))
	  (t
	   (values text only-p)))))

;;; Complete the token at the caret.  Return NIL if there is no text and
;;; nothing to complete.
(defun complete-input (session)
  (multiple-value-bind (elements indices caret) (contents session)
    (multiple-value-bind (candidates start)
	(clim3-presentation::candidates-at
	 (clim3-presentation::read-contents (request-type session) elements)
	 caret)
      (let* ((start (aref indices start))
	     (end (aref indices caret))
	     (typed (subseq (clim3-gadgets:value (field session)) start end)))
	(multiple-value-bind (text only-p) (completion-of typed candidates)
	  (cond ((and only-p (string= text typed))
		 (insert-part session end end ""))
		(only-p
		 (insert-part session start end text))
		((string/= text typed)
		 (replace-text session start end text)))
	  (not (and (clim3-presentation::blank-p elements)
		    (string= text typed))))))))

(defun erase-input (session)
  (replace-text session 0 (length (clim3-gadgets:value (field session))) ""))

;;; This method is called before the one of the text field.
(defmethod clim3:handle-event
    ((field interactor-field) (event clim3:key-press-event))
  (let ((session (session field)))
    (cond ((and (equal (clim3:event-keystroke event) '(#\Tab))
		(complete-input session))
	   t)
	  ((and (clim3:event-matches-p event :abort)
		(command-session-p session)
		(null (clim3-gadgets::selection-kind field))
		(string/= "" (clim3-gadgets:value field)))
	   (erase-input session)
	   t)
	  (t
	   (call-next-method)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The return key.

(defun answer (session object label &optional gesture)
  (clim3-presentation::supply-to (request session) object label gesture))

;;; INDICES are those of the elements that READING is about.
(defun typed-input (session reading indices)
  (let ((field (field session)))
    (make-instance 'clim3:typed-input
      :text (clim3-edit:region-text
	     (clim3-gadgets::buffer field)
	     '(0 . 0) (cons 0 (length (clim3-gadgets:value field))))
      :parts (loop for (type start end object label)
		     in (clim3-presentation::outermost-parts reading)
		   collect (list type (aref indices start) (aref indices end)
				 object label)))))

(defun read-answer (session elements)
  (let ((clim3-command::*incomplete-command-p*
	  (incomplete-command-p session)))
    (clim3-presentation::read-contents (request-type session) elements)))

;;; Answer the request if the text is right.  Otherwise, replace each token
;;; that is the beginning of a single name by that name, and try again.  A
;;; text that is right is never completed, so a name can be the beginning of
;;; another one.
(defun activate (session)
  (loop
    (multiple-value-bind (elements indices caret) (contents session)
      (when (clim3-presentation::blank-p elements)
	(cond ((not (null (default-of session)))
	       (answer session (first (default-of session)) nil))
	      ((command-session-p session)
	       (return))))
      (let ((reading (read-answer session elements)))
	(when (null (clim3-presentation::failure reading))
	  (answer session
		  (clim3-presentation::object reading)
		  (clim3-presentation::label reading)
		  (typed-input session reading indices)))
	(multiple-value-bind (text start end)
	    (clim3-presentation::unique-completion reading)
	  (when (null text)
	    (show-reading session elements indices caret t)
	    (return))
	  (replace-text session (aref indices start) (aref indices end)
			text))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sessions.

(defun focused-zone-of (zone)
  (clim3:focused-zone (clim3-ext:root-zone zone)))

(defun in-same-window-p (zone1 zone2)
  (eq (clim3-ext:root-zone zone1) (clim3-ext:root-zone zone2)))

;;; The field for an argument takes the focus, and gives it back.  The one
;;; for a command only has it if the user has put it into the pane.
;;; Otherwise the keystrokes of the command table could not be typed.
(defun call-with-session (session)
  (let* ((pane (pane session))
	 (field (field session))
	 (outer (session pane))
	 (outer-status (status pane))
	 (kept-p (shiftf (keeps-focus-p pane) nil))
	 (focused (focused-zone-of pane))
	 (clim3-ext:*input-context* clim3-ext:*input-context*))
    (show-session pane session)
    (unwind-protect
	 (progn
	   (when (or kept-p
		     (not (command-session-p session))
		     (and (not (null outer)) (eq focused (field outer))))
	     (clim3:focus field))
	   (multiple-value-bind (elements indices caret) (contents session)
	     (show-reading session elements indices caret))
	   (clim3:event-loop clim3:*port*))
      (let ((had-focus-p (eq field (focused-zone-of field))))
	(show-session pane outer outer-status)
	(when had-focus-p
	  (cond ((and (not (null outer))
		      (or (null focused) (eq focused (field outer))))
		 (clim3:focus (field outer)))
		((or (null focused) (eq focused field))
		 (setf (keeps-focus-p pane)
		       (or kept-p (command-session-p session))))
		((in-same-window-p focused pane)
		 (clim3:focus focused))))))))

;;; A zone behind a modal zone does not get any input, and one that has been
;;; removed is not seen.
(defun usable-pane-p (pane)
  (let ((port clim3:*port*))
    (and (not (null port))
	 (eq (clim3-ext:parent (clim3-ext:root-zone pane)) port)
	 (let ((layer (first (clim3-ext:layers port))))
	   (or (null layer)
	       (loop for zone = pane then (clim3-ext:parent zone)
		     while (clim3:zone-p zone)
		       thereis (eq zone layer)))))))

;;; Return the pane to use, or NIL.  One in the window that the pointer is
;;; in is preferred.  Unless TYPEIN-P is true, one that is only there for an
;;; outer request does not count.
(defun find-interactor (typein-p)
  (let ((panes (loop for pane in (reverse (listed-panes clim3:*port*))
		     when (and (typep pane 'clim3:interactor-pane)
			       (usable-pane-p pane)
			       (or typein-p
				   (not (typep pane 'typein-pane))))
		       collect pane)))
    (or (find-if (lambda (pane)
		   (eq (clim3-ext:root-zone pane)
		       (clim3-ext:pointer-window clim3:*port*)))
		 panes)
	(first panes))))

(defmethod clim3-ext:wait-for-answer
    ((application clim3:application) context &key incomplete-command-p)
  (flet ((use-pane (pane)
	   (call-with-session
	    (make-instance 'session
	      :pane pane
	      :request context
	      :outer-requests (rest clim3-ext:*input-context*)
	      :incomplete-command-p incomplete-command-p)))
	 (use-none ()
	   (call-next-method)))
    (let ((pane (find-interactor
		 (and (not incomplete-command-p)
		      (typable-p (clim3:input-context-type context))))))
      (cond ((and (null pane) incomplete-command-p)
	     (use-none))
	    (incomplete-command-p
	     (use-pane pane))
	    (t
	     (unwind-protect
		  (if (null pane)
		      (call-with-typein-for
		       application context #'use-pane #'use-none)
		      (use-pane pane))
	       (note-request-over)))))))
