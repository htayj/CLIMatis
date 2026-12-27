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

;;; The natural width of a field, in characters.
(defparameter *default-columns* 40)

(defclass clim3:interactor-pane (listed-pane clim3:wrap)
  (;; What to show in the place of the prompt when an action is asked for.
   (%command-prompt :initarg :command-prompt :reader command-prompt)
   ;; The natural width of the field, in characters.
   (%columns :initarg :columns :reader columns)
   ;; The session that is shown, or NIL, and all the sessions of the pane,
   ;; innermost first.
   (%session :initform nil :accessor session)
   (%sessions :initform '() :accessor sessions)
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
  (:default-initargs :command-prompt "Command" :columns *default-columns*
		     :focused-p nil))

(defmethod clim3-ext:slot-roles append ((zone clim3:interactor-pane))
  '((%session :derived) (%sessions :derived) (%keeps-focus-p :derived)
    (%prompt-wrap :derived) (%field-wrap :derived) (%status-wrap :derived)
    (%status :derived) (%candidate-box :derived) (%candidate-zones :derived)))

;;; An update does not disturb the user, whose text stays in the field.
(defmethod clim3-ext:own-children-p ((zone clim3:interactor-pane))
  t)

(defmethod clim3-ext:take-over ((old clim3:interactor-pane) new)
  (declare (ignore new))
  (show-prompt old)
  (let ((field (clim3:child (field-wrap old))))
    (unless (null field)
      (fit-field field old))))

;;; Give FIELD the natural width that PANE says.
(defun fit-field (field pane)
  (unless (= (columns pane) (clim3-gadgets::columns field))
    (setf (slot-value field 'clim3-gadgets::%columns) (columns pane))
    (setf (clim3:hsprawl (clim3-gadgets::field-line field)) nil)))

;;; A request that is shown in some window.  The subclasses are SESSION, for
;;; one with a field, and POINTING-QUESTION.
(defclass question ()
  ((%application :initform nil :initarg :application :reader application)
   (%port :initform clim3:*port* :reader port)
   ;; The layer that got all input when the object was asked for, or NIL.
   (%layer :initform (input-layer) :reader layer)
   ;; The typein that is only there for this question, or NIL.
   (%typein :initform nil :accessor typein)
   ;; The zone that had the focus before the question, or NIL.
   (%focused-before :initform nil :accessor focused-before)))

(defclass session (question)
  (;; Where the field is, or NIL if there is no place for it.  See
   ;; PLACE-SESSION.
   (%pane :initform nil :initarg :pane :accessor pane)
   ;; What the last line of the pane showed when the session was covered.
   (%status :initform '(:hint "") :accessor status)
   ;; True if the field got the focus because the pane was to keep it.
   (%kept-p :initform nil :accessor kept-p)
   ;; The window that the field was in when the session ended, or NIL.
   (%last-window :initform nil :accessor last-window)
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
	    :columns (if (null (pane session))
			 *default-columns*
			 (columns (pane session)))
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
  (unless (or (null pane)
	      (same-status-p (shiftf (status pane) status) status))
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
    (&key (command-prompt "Command") (columns *default-columns*) focused-p)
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
;;; variable for that.  Nothing is put into a field that nobody can see.
(defun set-requests (session parts indices blank-p)
  (setf clim3-ext:*input-context*
	(append
	 (loop for (type start end) in (if (null (pane session)) '() parts)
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
;;; While something else is asked for, the requests are left alone, and the
;;; contents are read again after that.
(defun show-reading (session elements indices caret &optional activated-p)
  (setf (known-elements session) elements
	(known-caret session) (if (current-session-p session) caret nil))
  (let* ((reading (clim3-presentation::read-contents
		   (request-type session) elements))
	 (parts (clim3-presentation::parts-at reading caret))
	 (candidates (clim3-presentation::candidates-at reading caret)))
    (when (current-session-p session)
      (set-requests session parts indices
		    (clim3-presentation::blank-p elements)))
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

(defun show-contents (session)
  (multiple-value-bind (elements indices caret) (contents session)
    (show-reading session elements indices caret)))

;;; Return true if SESSION is what the user is being asked for right now,
;;; and not in the background of a menu or of another request.
(defun current-session-p (session)
  (let ((pane (pane session)))
    (and (or (null pane) (eq session (session pane)))
	 (request-of-p session (clim3-ext:current-request)))))

;;; Two requests can have the same tag.
(defun request-of-p (session context)
  (or (eq context (request session))
      (eq context (request-without-default session))))

;;; Return true if the request of SESSION, which can be an outer one, can be
;;; answered.
(defun asked-for-p (session)
  (some (lambda (context) (request-of-p session context))
	clim3-ext:*input-context*))

(defun up-to-date-p (session)
  (multiple-value-bind (elements indices caret) (contents session)
    (declare (ignore indices))
    (and (eql caret (known-caret session))
	 (= (length elements) (length (known-elements session)))
	 (every #'eql elements (known-elements session)))))

(defun follow-contents (session)
  (when (and (current-session-p session) (not (up-to-date-p session)))
    (show-contents session)))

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

;;; An object for a part of the text goes into the text.  The user can have
;;; modified the text in one pane while something else was asked for in
;;; another one.  Then the parts are found again first.
(defmethod clim3-presentation::supply-to
    ((context part-request) object label gesture)
  (let ((session (session context)))
    (cond ((up-to-date-p session)
	   (destructuring-bind (start . end) (range context)
	     (insert-part session start end
			  (object-fragment
			   object
			   (or label (clim3:input-context-type context)))))
	   (follow-contents session)
	   (clim3:focus (field session))
	   t)
	  (t
	   (follow-contents session)
	   (and (up-to-date-p session)
		(clim3:supply object label gesture))))))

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

(defun answer (session object label)
  (clim3-presentation::supply-to (request session) object label nil))

(defun read-answer (session elements)
  (let ((clim3-command::*incomplete-command-p*
	  (incomplete-command-p session)))
    (clim3-presentation::read-contents (request-type session) elements)))

;;; BEFORE and AFTER are how much text there was after a token that has been
;;; completed, or NIL if there was none, and how much there is after the next
;;; one.  If it does not get less, completing does not help, and a type could
;;; go on with it for ever.
(defun further-on-p (before after)
  (or (null before) (< after before)))

;;; Answer the request if the text is right.  Otherwise, replace each token
;;; that is the beginning of a single name by that name, and try again.  A
;;; text that is right is never completed, so a name can be the beginning of
;;; another one.  Nothing happens while the request can not be answered.
(defun activate (session)
  (loop
    with length-after = nil
    while (asked-for-p session)
    do (multiple-value-bind (elements indices caret) (contents session)
	 (when (clim3-presentation::blank-p elements)
	   (cond ((not (null (default-of session)))
		  (answer session (first (default-of session)) nil))
		 ((command-session-p session)
		  (return))))
	 (let ((reading (read-answer session elements)))
	   (when (null (clim3-presentation::failure reading))
	     (answer session
		     (clim3-presentation::object reading)
		     (clim3-presentation::label reading)))
	   (multiple-value-bind (text start end)
	       (clim3-presentation::unique-completion reading)
	     (unless (and (not (null text))
			  (further-on-p length-after
					(- (length elements) end)))
	       (show-reading session elements indices caret t)
	       (return))
	     (setf length-after (- (length elements) end))
	     (replace-text session (aref indices start) (aref indices end)
			   text))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sessions.

(defun focused-zone-of (zone)
  (clim3:focused-zone (clim3-ext:root-zone zone)))

(defun in-same-window-p (zone1 zone2)
  (eq (clim3-ext:root-zone zone1) (clim3-ext:root-zone zone2)))

;;; The questions of this thread, innermost first.
(defvar *questions* '())

(defun only-sessions (questions)
  (remove-if-not (lambda (question) (typep question 'session)) questions))

(defun sessions-inside (session)
  (only-sessions
   (ldiff *questions* (member session *questions* :test #'eq))))

(defun show-innermost-session (pane)
  (let ((innermost (first (sessions pane)))
	(shown (session pane)))
    (unless (eq innermost shown)
      (unless (null shown)
	(setf (status shown) (status pane)))
      (if (null innermost)
	  (show-session pane nil)
	  (show-session pane innermost (status innermost))))))

;;; The field for an argument takes the focus, and gives it back.  The one
;;; for a command only has it if the user has put it into the pane.
;;; Otherwise the keystrokes of the command table could not be typed.  If an
;;; inner session has the focus, then it keeps it, and gives it to this one.
;;; FOCUSED is the zone that has it now.
(defun take-focus (session outer focused)
  (let ((taker nil)
	(argument-p (not (command-session-p session))))
    (loop for inner = (find focused (sessions-inside session)
			    :key #'field :test #'eq)
	  until (or (null focused) (null inner))
	  do (setf taker inner
		   focused (focused-before inner)))
    (setf (focused-before session) focused)
    (cond ((not (null taker))
	   (when argument-p
	     (setf (focused-before taker) (field session))))
	  ((or (kept-p session)
	       argument-p
	       (and (not (null outer)) (eq focused (field outer))))
	   (focus-field (field session))))))

(defun enter-pane (session pane)
  (let* ((inside (sessions-inside session))
	 (outer (member-if-not (lambda (other) (member other inside :test #'eq))
			       (sessions pane)))
	 (innermost-p (eq outer (sessions pane))))
    (setf (pane session) pane)
    (setf (sessions pane)
	  (append (ldiff (sessions pane) outer) (cons session outer)))
    (fit-field (field session) pane)
    (setf (kept-p session)
	  (and innermost-p (shiftf (keeps-focus-p pane) nil)))
    (let ((focused (focused-zone-of pane)))
      (show-innermost-session pane)
      (arrange-typeins)
      (take-focus session (first outer) focused))))

(defun leave-pane (session)
  (let ((pane (shiftf (pane session) nil)))
    (unless (null pane)
      (setf (sessions pane) (remove session (sessions pane) :test #'eq))
      (show-innermost-session pane))))

(defun hide-typein (question)
  (let ((typein (shiftf (typein question) nil)))
    (unless (null typein)
      (clim3-gadgets:hide-edge-zone typein))))

;;; Return the typein that shows QUESTION, or NIL.  Sessions can share one.
(defgeneric shown-typein (question))

(defmethod shown-typein ((question question))
  (typein question))

(defmethod shown-typein ((session session))
  (typein-around (pane session)))

(defun typein-around (zone)
  (loop for ancestor = zone then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	do (when (typep ancestor 'typein)
	     (return ancestor))))

;;; Return the typein that covers ZONE, or NIL.
(defun covering-typein (zone)
  (let* ((typein (typein-around zone))
	 (layer (if (null typein) nil (clim3-ext:parent typein)))
	 (top (if (null layer)
		  nil
		  (find-if (lambda (child) (typep child 'typein))
			   (clim3:children layer)))))
    (if (eq top typein) nil top)))

;;; The user would not see what is typed into a field that is covered.
(defmethod clim3:accepts-focus-p ((field interactor-field))
  (and (call-next-method) (null (covering-typein field))))

;;; A part of it can still be seen beside the prompt.
(defmethod clim3-ext:accepts-press-p ((field interactor-field) event)
  (declare (ignore event))
  (and (null (covering-typein field)) (call-next-method)))

(defmethod clim3:handle-event :around
    ((field interactor-field) (event clim3:button-press-event))
  (if (null (covering-typein field)) (call-next-method) nil))

;;; Give the focus to FIELD, or if a prompt covers it, as soon as that is
;;; gone.
(defun focus-field (field)
  (let* ((typein (covering-typein field))
	 (question (if (null typein)
		       nil
		       (find typein *questions* :key #'shown-typein))))
    (cond ((null question)
	   (clim3:focus field))
	  (t
	   (setf (focused-before question) field)
	   (setf (clim3:focused-zone (clim3-ext:root-zone field)) nil)))))

;;; Put TYPEINS, which are in LAYER, on top of each other in that order.
(defun order-typeins (layer typeins)
  (let ((children (loop with rest = typeins
			for child in (clim3:children layer)
			collect (if (member child typeins :test #'eq)
				    (pop rest)
				    child))))
    (unless (equal children (clim3:children layer))
      (setf (clim3:children layer) children))))

;;; A field that is covered by a prompt does not have the focus, because the
;;; user would not see what is typed.
(defun uncover-focus (layer typeins)
  (let* ((window (clim3-ext:parent layer))
	 (focused (clim3:focused-zone window))
	 (question (find (first typeins) *questions* :key #'shown-typein)))
    (when (and (not (null focused))
	       (some (lambda (typein) (zone-inside-p focused typein))
		     (rest typeins)))
      (cond ((typep question 'session)
	     (clim3:focus (field question)))
	    (t
	     (setf (focused-before question) focused)
	     (setf (clim3:focused-zone window) nil))))))

;;; The typeins in a window cover each other, so the one for the innermost
;;; question must be on top, whichever one was shown last.
(defun arrange-typeins ()
  (let ((typeins (remove-duplicates
		  (remove nil (mapcar #'shown-typein *questions*))
		  :from-end t)))
    (loop for layer in (remove-duplicates
			(remove nil (mapcar #'clim3-ext:parent typeins)))
	  for ordered = (remove layer typeins
				:key #'clim3-ext:parent :test-not #'eq)
	  do (order-typeins layer ordered)
	     (uncover-focus layer ordered))))

;;; Find a pane for SESSION, which has none.  If an object is asked for, and
;;; there is no pane, then there is a typein.  If there is no window either,
;;; the session goes on without a field.
(defun place-session (session)
  (let* ((argument-p (not (incomplete-command-p session)))
	 (pane (or (find-interactor
		    (and argument-p (typable-p (request-type session)))
		    (layer session))
		   (if argument-p (open-typein session) nil))))
    (unless (null pane)
      (enter-pane session pane))))

;;; Find another place for QUESTION if it was in a window that has been
;;; closed.
(defgeneric place-if-lost (question))

;;; All that the user has typed goes along.
(defmethod place-if-lost ((session session))
  (let ((pane (pane session)))
    (when (or (null pane)
	      (not (in-window-of-p pane clim3:*port*)))
      (leave-pane session)
      (hide-typein session)
      (place-session session)
      (when (and (not (eq (null pane) (null (pane session))))
		 (current-session-p session))
	(show-contents session)))))

(defun place-lost-questions ()
  (loop for question in (reverse *questions*)
	do (when (eq (port question) clim3:*port*)
	     (place-if-lost question)))
  (arrange-typeins))

(defmethod clim3-ext:note-disconnected :after ((zone clim3:window) port)
  (clim3-ext:post-event
   port (list :call nil (lambda () (place-lost-questions)))))

;;; The window can be another one than when SESSION started, and what had the
;;; focus there gets it back.  An outer session goes on with what its field
;;; contains now.
(defun end-session (session)
  (let* ((field (field session))
	 (focused (focused-before session))
	 (had-focus-p (eq field (focused-zone-of field)))
	 (pane (pane session)))
    (unless (null pane)
      (setf (last-window session) (clim3-ext:root-zone pane)))
    (leave-pane session)
    (when had-focus-p
      (let ((outer (session pane)))
	(cond ((and (not (null outer))
		    (or (null focused) (eq focused (field outer))))
	       (clim3:focus (field outer)))
	      ((null focused)
	       (setf (keeps-focus-p pane)
		     (or (kept-p session) (command-session-p session))))
	      ((in-same-window-p focused pane)
	       (clim3:focus focused)))))
    (hide-typein session)
    (place-lost-questions)
    (unless (every #'up-to-date-p (only-sessions *questions*))
      (clim3-ext:post-event
       (port session)
       (list :call nil
	     (lambda ()
	       (mapc #'follow-contents (only-sessions *questions*))))))))

(defun call-with-session (session)
  (let ((clim3-ext:*input-context* clim3-ext:*input-context*)
	(*questions* (cons session *questions*)))
    (unwind-protect
	 (progn
	   (place-session session)
	   (arrange-typeins)
	   (show-contents session)
	   (clim3:event-loop clim3:*port*))
      (pop *questions*)
      (end-session session))))

;;; Return the layer that gets all input and that contains PANE, or NIL.
(defun layer-around (pane)
  (loop for zone = pane then (clim3-ext:parent zone)
	while (clim3:zone-p zone)
	  thereis (find zone (clim3-ext:layers clim3:*port*) :test #'eq)))

;;; Return the pane to use, or NIL.  One in the window that the pointer is
;;; in is preferred.  Unless TYPEIN-P is true, one that is only there for an
;;; outer request does not count.  The pane gets input while LAYER gets all of
;;; it, or while there is no such layer if LAYER is NIL.
(defun find-interactor (typein-p &optional (layer (input-layer)))
  (let ((panes (loop for pane in (reverse (listed-panes clim3:*port*))
		     when (and (typep pane 'clim3:interactor-pane)
			       (eq (layer-around pane) layer)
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
  (let ((argument-p (not incomplete-command-p))
	(typable-p (typable-p (clim3:input-context-type context))))
    (flet ((use-session ()
	     (let ((session (make-instance 'session
			      :application application
			      :request context
			      :outer-requests (rest clim3-ext:*input-context*)
			      :incomplete-command-p incomplete-command-p)))
	       (unwind-protect (call-with-session session)
		 (when argument-p
		   (note-request-over (last-window session))))))
	   (use-none ()
	     (call-next-method)))
      (cond ((or (and argument-p typable-p)
		 (not (null (find-interactor nil))))
	     (use-session))
	    (argument-p
	     (let ((window (current-window application)))
	       (unwind-protect
		    (call-with-prompt application context #'use-none)
		 (note-request-over (if (connected-window-p window)
					window
					(current-window application))))))
	    (t
	     (use-none))))))
