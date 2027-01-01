(cl:in-package #:clim3-application)

;;; What has a line that says what is wrong or what can be typed.
(defclass status-mixin ()
  ((%status-wrap :initform (clim3:wrap) :reader status-wrap)
   ;; What the last line shows.  See SHOW-STATUS.
   (%status :initform nil :accessor status)
   ;; The zone that contains the candidates while they are what the last line
   ;; shows, and an element (CANDIDATE . ZONE) for each of those.
   (%candidate-box :initform nil :accessor candidate-box)
   (%candidate-zones :initform '() :accessor candidate-zones)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class INTERACTOR-PANE.
;;;
;;; An application that has such a pane in one of its windows lets the
;;; user type the answer to a request, which is an action for the command
;;; loop, or whatever ACCEPT asks for.  The pane shows the prompt, a text
;;; field, and a line that says what is wrong or what can be typed.
;;; Above that, it can show what has been answered before; see the file
;;; pane-transcript.lisp.
;;; Without a pane, only the pointer and the keystrokes of the command
;;; table can answer the command loop, and there is a pane for a while when
;;; ACCEPT asks for something.  See the class TYPEIN.
;;;
;;; For each request there is a session with a field of its own, so an
;;; inner request does not disturb what has been typed for an outer one.

;;; The natural width of a field, in characters.
(defparameter *default-columns* 40)

(defparameter *prompt-height* 22)
(defparameter *status-height* 28)

(defclass clim3:interactor-pane (status-mixin listed-pane clim3:wrap)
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
   (%status-frame :initform (clim3:vbrick *status-height*) :reader status-frame)
   (%entry-margin :initform (clim3:hbrick 0) :reader entry-margin)
   ;; The natural height in lines, or NIL if there is no transcript.
   (%transcript-lines :initarg :transcript-lines :reader transcript-lines)
   (%grow-transcript-p :initarg :grow-transcript-p :reader grow-transcript-p)
   ;; The largest number of lines to keep, or NIL for all of them.
   (%transcript-limit :initarg :transcript-limit :reader transcript-limit)
   (%transcript-frame :initform (clim3:vframe 0 0 0) :reader transcript-frame)
   ;; These are NIL until a transcript is shown.
   (%transcript :initform nil :accessor transcript)
   (%transcript-stream :initform nil :accessor transcript-stream)
   (%transcript-scroller :initform nil :accessor transcript-scroller)
   ;; When a session has left the pane.
   (%last-use :initform 0 :accessor last-use))
  (:default-initargs :command-prompt "Command" :columns *default-columns*
		     :focused-p nil
		     :transcript-lines nil :grow-transcript-p nil
		     :transcript-limit 2000))

(defmethod clim3-ext:slot-roles append ((zone clim3:interactor-pane))
  '((%session :derived) (%sessions :derived) (%keeps-focus-p :derived)
    (%prompt-wrap :derived) (%field-wrap :derived) (%status-wrap :derived)
    (%status-frame :derived) (%entry-margin :derived)
    (%status :derived) (%candidate-box :derived) (%candidate-zones :derived)
    (%transcript-frame :derived) (%transcript :derived)
    (%transcript-stream :derived) (%transcript-scroller :derived)
    (%last-use :derived)))

;;; An update does not disturb the user, whose text stays in the field.
(defmethod clim3-ext:own-children-p ((zone clim3:interactor-pane))
  t)

(defmethod clim3-ext:take-over ((old clim3:interactor-pane) new)
  (declare (ignore new))
  (show-prompt old)
  (show-transcript old)
  (unless (null (transcript old))
    (clim3-text::change-transcript-limit (transcript old) (transcript-limit old)))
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
   ;; Remember the window even if the pane is removed from it.
   (%last-window :initform nil :accessor last-window)
   (%field :accessor field)
   ;; The request, and one that is the same except that it has no default.
   ;; The default can only be chosen while there is no text.
   (%request :initarg :request :reader request)
   (%request-without-default :reader request-without-default)
   ;; All names, if the user has asked for them.  See POSSIBILITIES.
   (%possibilities :initform nil :accessor possibilities)
   ;; The requests outside this one.
   (%outer-requests :initarg :outer-requests :reader outer-requests)
   (%incomplete-command-p :initarg :incomplete-command-p
			  :reader incomplete-command-p)))

;;; The host is a session.
(defclass interactor-field (clim3:typed-field) ()
  (:default-initargs :command-entry-p t))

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
	    :host session
	    :type (request-type session)
	    :history (clim3-presentation::history request)
	    :columns (if (null (pane session))
			 *default-columns*
			 (columns (pane session)))
	    :prompt (clim3-presentation:default-text
		     (request-type session) (default-of session))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the pane shows.

;;; The space to the left of all lines of the pane.  Their text starts where the
;;; text in the field does.
(defparameter *line-margin* 5)

(defun line-of-text (string)
  (clim3:hbox* (clim3:hbrick *line-margin*)
	       (clim3:hscroll (clim3:left (clim3-gadgets:text string)))))

;;; The space around a name that can be clicked on.
(defparameter *candidate-margin* 3)

;;; What comes before a zone with that space around it.
(defun status-margin ()
  (clim3:hbrick (- *line-margin* *candidate-margin*)))

(defun status-line (zone)
  (clim3:hbox* (status-margin)
	       (clim3:hscroll
		(clim3:left (clim3:border *candidate-margin* zone)))))

(defun inline-command-line-p ()
  (eq (clim3-gadgets::treatment :command-line) :inline))

(defun show-prompt (pane)
  ;; Only an actual history rail pushes the input and completion lines
  ;; to the right. A stand-alone command pane retains the normal margin.
  (let* ((margin (entry-margin pane))
         (width (if (and (inline-command-line-p) (transcript-lines pane)
                         (clim3-gadgets::left-scrollbar-p))
                    (+ (clim3-gadgets::metric :scrollbar-thickness)
                       (clim3-gadgets::metric :scrollbar-gutter))
                    0)))
    (unless (= width (clim3-sprawl:size (clim3:hsprawl margin)))
      (setf (clim3:hsprawl margin) (clim3-sprawl:sprawl width width width))))
  (let* ((session (session pane))
         (prompt (cond ((null session) nil)
                       ((clim3:input-context-prompt (request session)))
                       ((command-session-p session) (command-prompt pane))
                       (t (sentence (clim3-presentation:type-description
                                     (request-type session)))))))
    (setf (clim3:child (prompt-wrap pane))
          (if (inline-command-line-p)
              (clim3-text:text (prompt-string (or prompt (command-prompt pane)))
                               nil nil :rendition 'clim3:command-prompt)
              (clim3:vbrick *prompt-height* (line-of-text (or prompt "")))))))

;;; Keep both wraps in place across theme changes. In particular detaching
;;; the field, even briefly, would end its focus and input composition.
(defclass interactor-line (column) ())

;;; Count the left text margin of the field as part of the trailing space
;;; in the prompt. A long prompt yields room to the field on small screens.
(defun prompt-width (prompt)
  (max 0 (- (clim3-sprawl:size (clim3:hsprawl prompt))
            (clim3-gadgets::metric :text-margin))))

(defmethod clim3-ext:compute-hsprawl ((line interactor-line))
  (if (inline-command-line-p)
      (destructuring-bind (prompt field) (clim3:children line)
        (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid line)
        (setf (clim3-ext:hsprawl line)
              (clim3-sprawl:sprawl
               (clim3-sprawl:min-size (clim3:hsprawl field))
               (+ *line-margin* (prompt-width prompt)
                  (clim3-sprawl:size (clim3:hsprawl field))) nil)))
      (call-next-method)))

(defun line-baselines (prompt field)
  (let ((port (clim3-ext:client field)))
    (values (clim3-text::run-dimensions port (clim3-text::text-value (clim3:child prompt)))
            (+ (clim3-gadgets::metric :line-padding)
               (clim3-text::run-dimensions
                port (clim3-gadgets::control-rendition (clim3:child field)))))))

(defmethod clim3-ext:compute-vsprawl ((line interactor-line))
  (if (inline-command-line-p)
      (destructuring-bind (prompt field) (clim3:children line)
        (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid line)
        (multiple-value-bind (p f) (line-baselines prompt field)
          (let ((height (+ (max p f)
                           (max (- (clim3-sprawl:size (clim3:vsprawl prompt)) p)
                                (- (clim3-sprawl:size (clim3:vsprawl field)) f)))))
            (setf (clim3-ext:vsprawl line) (clim3-sprawl:sprawl height height height)))))
      (call-next-method)))

(defmethod clim3-ext:impose-child-layouts ((line interactor-line))
  (if (inline-command-line-p)
      (destructuring-bind (prompt field) (clim3:children line)
        (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid line)
        (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid line)
        (let* ((width (clim3:width line))
               (room (max 0 (- width (clim3-sprawl:min-size (clim3:hsprawl field)))))
               (left (min room *line-margin*))
               (start (min room (+ left (prompt-width prompt)))))
          (multiple-value-bind (p f) (line-baselines prompt field)
            (flet ((place (zone x w y)
                     (clim3-gadgets::impose-area
                      zone x y w (min (clim3-sprawl:size (clim3:vsprawl zone))
                                      (- (clim3:height line) y)))))
              (place prompt left (- start left) (max 0 (- f p)))
              (place field start (- width start) (max 0 (- p f)))))))
      (call-next-method)))

(defun fit-status (pane)
  (let ((height (if (and (inline-command-line-p) (equal (status pane) '(:hint "")))
                    0 *status-height*)))
    (unless (= height (clim3-sprawl:size (clim3:vsprawl (status-frame pane))))
      (setf (clim3:vsprawl (status-frame pane)) (clim3-sprawl:sprawl height height height)))))

(defmethod clim3-ext:refresh-rendition ((pane clim3:interactor-pane))
  (show-prompt pane)
  (fit-status pane))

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
    :content (clim3:border *candidate-margin*
			   (clim3-gadgets:text
			    (clim3-presentation::candidate-name candidate)))))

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
	  (append (list (status-margin))
		  (loop for (nil . zone) in now
			collect zone
			collect (clim3:hbrick 6))
		  (if (null rest)
		      '()
		      (list (more-names pane (length rest))))))
    (setf (candidate-zones pane) now)
    (if (null (candidate-box pane))
	(setf (candidate-box pane) box
	      (clim3:child (status-wrap pane))
	      (clim3:hscroll (clim3:left box)))
	(clim3:scroll-to (clim3:child (status-wrap pane)) 0 nil))))

(defun error-zone (message)
  (status-line
   (clim3-text:text message nil nil :rendition 'clim3:error-message)))

;;; STATUS is a list of one of the following keywords and its argument:
;;; :ERROR and a message, :CANDIDATES and a list of candidates, or :HINT and
;;; a string.
(defun show-status (pane status)
  (unless (or (null pane)
	      (same-status-p (shiftf (status pane) status) status))
    (when (typep pane 'clim3:interactor-pane) (fit-status pane))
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
            (make-instance 'clim3-gadgets:text-field :columns (columns pane)
                           :command-entry-p t :enabled-p nil :value ""
                           :edit-table clim3-gadgets:*text-field-table*)
	    (field session))))

(defmethod initialize-instance :after ((pane clim3:interactor-pane) &key)
  (setf (clim3:child (status-frame pane)) (status-wrap pane))
  (setf (clim3:child pane)
        (column (transcript-frame pane)
                (clim3:hbox* (entry-margin pane)
                             (column (make-instance 'interactor-line
                                       :children (list (prompt-wrap pane) (field-wrap pane)))
                                     (status-frame pane)))))
  (show-transcript pane)
  (show-session pane nil))

(defun make-interactor-pane
    (class command-prompt columns focused-p
     transcript-lines grow-transcript-p transcript-limit)
  (check-type command-prompt string)
  (check-type columns (integer 1))
  (check-type transcript-lines (or null (integer 1)))
  (check-type transcript-limit (or null (integer 1)))
  (make-instance class
    :command-prompt command-prompt :columns columns :focused-p focused-p
    :transcript-lines transcript-lines :grow-transcript-p grow-transcript-p
    :transcript-limit transcript-limit))

;;; Return a pane.  COMMAND-PROMPT is the prompt for a command, and COLUMNS
;;; is the natural width of the field in characters.  If FOCUSED-P is true,
;;; the first field gets the focus, whatever it is for.  If TRANSCRIPT-LINES is
;;; not NIL, that is the natural height of the transcript, which can grow
;;; beyond it if GROW-TRANSCRIPT-P is true.  The transcript keeps the last
;;; TRANSCRIPT-LIMIT lines, or all of them if that is NIL.
(defun clim3:interactor-pane
    (&key (command-prompt "Command") (columns *default-columns*) focused-p
       transcript-lines grow-transcript-p (transcript-limit 2000))
  (make-interactor-pane 'clim3:interactor-pane command-prompt columns focused-p
			transcript-lines grow-transcript-p transcript-limit))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Following what the user does.

;;; What can be supplied depends on where the caret is, so the requests are
;;; replaced while the event loop is running.  WAIT-FOR-ANSWER has bound the
;;; variable for that.  Nothing is put into a field that nobody can see.
(defun set-requests (session part-requests blank-p)
  (setf clim3-ext:*input-context*
	(append (if (null (pane session)) '() part-requests)
		(list (if blank-p
			  (request session)
			  (request-without-default session)))
		(outer-requests session)))
  (clim3-presentation::note-input-context (first clim3-ext:*input-context*)))

;;; Return a line about the operator of the form around the caret, or NIL.
(defun operator-hint (session reading)
  (let ((operator (clim3-presentation::operator-at
		   reading (nth-value 2 (contents (field session))))))
    (if (null operator)
	nil
	(first (lines-or-error
		(lambda () (or (operator-line operator) "")))))))

(defun hint (session reading part-requests)
  (cond ((operator-hint session reading))
	((null (clim3-presentation::failure reading))
	 "Return enters this.")
	(t
	 (sentence (clim3-presentation:type-description
		    (if (null part-requests)
			(request-type session)
			(clim3:input-context-type (first part-requests))))))))

;;; While something else is asked for, the requests are left alone.
(defmethod note-reading
    ((session session) field reading part-requests candidates activated-p)
  (declare (ignore field))
  (when (current-session-p session)
    (set-requests session part-requests
		  (clim3-presentation::blank-p
		   (clim3-presentation::elements reading))))
  (show-status
   (pane session)
   (cond ((failure-shown-p reading activated-p)
	  (list :error (clim3:parse-error-message
			(clim3-presentation::failure reading))))
	 ((null candidates)
	  (list :hint (hint session reading part-requests)))
	 (t
	  (list :candidates candidates))))
  (follow-possibilities session candidates))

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

(defmethod field-current-p ((session session) field)
  (declare (ignore field))
  (current-session-p session))

(defmethod handle-key-first ((field interactor-field) event)
  (cond ((call-next-method)
	 t)
	((clim3:event-matches-p event :possibilities)
	 (toggle-possibilities (host field))
	 t)
	((clim3:event-matches-p event :show-history)
	 (toggle-list (host field) :history)
	 t)
	((clim3:event-matches-p event :help)
	 (toggle-help (host field))
	 t)
	((and (clim3:event-matches-p event :abort)
	      (list-shown-p (possibilities (host field))))
	 (hide-possibilities (host field))
	 t)
	((and (clim3:event-matches-p event :abort)
	      (command-session-p (host field))
	      (null (clim3-gadgets::selection-kind field))
	      (string/= "" (clim3-gadgets:value field)))
	 (erase-input field)
	 t)
	((and (clim3:event-matches-p event :command-dialog)
	      (command-session-p (host field)))
	 (ask-in-dialog (host field) field)
	 t)
	(t
	 (scroll-transcript (pane (host field))
			    (clim3:event-keystroke event)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The return key.

(defun answer (session object label &optional gesture)
  (clim3-presentation::supply-to (request session) object label gesture))

(defun read-answer (session elements)
  (let ((clim3-command::*incomplete-command-p*
	  (incomplete-command-p session)))
    (clim3-presentation::read-contents (request-type session) elements)))

(defmethod field-activated ((session session) field)
  (activate session field))

;;; Let the application ask for the rest of the command line, also if an
;;; argument is wrong.  If it does not have an action for it, the line stays.
(defun ask-in-dialog (session field)
  (when (asked-for-p session)
    (multiple-value-bind (command-name arguments reading)
	(clim3-command::split-abbreviated-command-line (contents field))
      ;; Without a field for it, wrong text must stay in the line.
      (if (or (null command-name)
	      (and (clim3-presentation::failure reading)
		   (null (clim3-ext:command-parameters command-name))
		   (not (clim3-command::rest-parameter-p command-name))))
	  (show-contents field t)
	  (let ((action (clim3-ext:complete-command-in-dialog
			 clim3:*application* command-name arguments)))
	    (cond ((not (null action))
		   (answer session action (clim3:ptype 'clim3:command)))
		  ((clim3-command::rest-parameter-p command-name)
		   (show-status (pane session)
				'(:error "This command has no dialog.")))))))))

;;; Nothing happens while the request can not be answered.
(defun activate (session field)
  (when (asked-for-p session)
    (if (and (clim3-presentation::blank-p (contents field))
	     (or (not (null (default-of session)))
		 (command-session-p session)))
	(unless (null (default-of session))
	  (answer session (first (default-of session)) nil))
	(let ((reading (complete-reading
			field (lambda (elements)
				(read-answer session elements)))))
	  (unless (null reading)
	    (answer session
		    (clim3-presentation::object reading)
		    (clim3-presentation::label reading)
		    (typed-input field)))))))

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

(defun fields-of-sessions ()
  (mapcar #'field (only-sessions *questions*)))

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
    (setf (pane session) pane
	  (last-window session) (clim3-ext:root-zone pane))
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
      (setf (last-use pane) (get-internal-real-time))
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
	   (clim3-ext:focus-in-place field))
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
	     (clim3-ext:focus-in-place (field question)))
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
		    (layer session)
		    (application session))
		   (if argument-p (open-typein session) nil))))
    (unless (null pane)
      (enter-pane session pane))))

;;; Find another place for QUESTION if it was in a window that has been
;;; closed, or in a pane that is not in a window any more.
(defgeneric place-if-lost (question))

;;; All that the user has typed goes along.
(defmethod place-if-lost ((session session))
  (let ((pane (pane session)))
    (when (or (null pane)
	      (not (in-window-of-p pane clim3:*port*)))
      (hide-possibilities session)
      (hide-picker (field session))
      (leave-pane session)
      (hide-typein session)
      ;; TAKE-FOCUS will remember the focus in the new window instead.
      (let ((window (last-window session))
	    (focused (focused-before session)))
	(when (and (connected-window-p window) (not (null focused))
		   (eq window (clim3-ext:root-zone focused)))
	  (give-focus-back session)))
      (setf (focused-before session) nil
	    (last-window session) nil)
      (place-session session)
      (when (and (not (eq (null pane) (null (pane session))))
		 (current-session-p session))
	(show-contents (field session))))))

(defun place-lost-questions ()
  (loop for question in (reverse *questions*)
	do (when (eq (port question) clim3:*port*)
	     (place-if-lost question)))
  (arrange-typeins))

(defun place-lost-questions-later (port)
  (clim3-ext:post-event
   port (list :call nil (lambda () (place-lost-questions)))))

(defmethod clim3-ext:note-disconnected :after ((zone clim3:window) port)
  (place-lost-questions-later port))

;;; The window can be another one than when SESSION started, and what had the
;;; focus there gets it back.  An outer session goes on with what its field
;;; contains now.
(defun end-session (session)
  (let* ((field (field session))
	 (focused (focused-before session))
	 (had-focus-p (eq field (focused-zone-of field)))
	 (pane (pane session)))
    (hide-possibilities session)
    (hide-picker field)
    (unless (null pane)
      (setf (last-window session) (clim3-ext:root-zone pane)))
    (leave-pane session)
    (when had-focus-p
      (let ((outer (session pane)))
	(cond ((and (not (null outer))
		    (or (null focused) (eq focused (field outer))))
	       (clim3-ext:focus-in-place (field outer)))
	      ((null focused)
	       (setf (keeps-focus-p pane)
		     (or (kept-p session) (command-session-p session))))
	      ((in-same-window-p focused pane)
	       (clim3-ext:focus-in-place focused)))))
    (hide-typein session)
    (place-lost-questions)
    (unless (every #'up-to-date-p (fields-of-sessions))
      (clim3-ext:post-event
       (port session)
       (list :call nil
	     (lambda ()
	       (mapc #'follow-contents (fields-of-sessions))))))))

;;; Return the window that shows QUESTION now, or NIL.  The question can move to
;;; another one.
(defun question-window (question)
  (let ((typein (shown-typein question))
	(pane (if (typep question 'session) (pane question) nil)))
    (cond ((not (null pane)) (clim3-ext:root-zone pane))
	  ((not (null typein)) (clim3-ext:root-zone typein))
	  (t nil))))

(defun call-with-session (session)
  (let ((clim3-ext:*input-context* clim3-ext:*input-context*)
	(*questions* (cons session *questions*))
	(clim3-gadgets::*question-window*
	  (lambda () (question-window session))))
    (unwind-protect
	 (progn
	   (place-session session)
	   (arrange-typeins)
	   (show-contents (field session))
	   (clim3:event-loop clim3:*port*))
      (pop *questions*)
      (end-session session))))

;;; Return the layer that gets all input and that contains PANE, or NIL.
(defun layer-around (pane)
  (loop for zone = pane then (clim3-ext:parent zone)
	while (clim3:zone-p zone)
	  thereis (find zone (clim3-ext:layers clim3:*port*) :test #'eq)))

;;; Return true if PANE is reserved for another application.
(defgeneric taken-p (pane application))

(defmethod taken-p (pane application)
  (declare (ignore pane application))
  nil)

;;; Return the pane to use, or NIL.  One in the window that the pointer is
;;; in is preferred.  Unless TYPEIN-P is true, one that is only there for an
;;; outer request does not count.  The pane gets input while LAYER gets all of
;;; it, or while there is no such layer if LAYER is NIL.
(defun find-interactor (typein-p &optional (layer (input-layer))
				   (application (current-application)))
  (let* ((usable (loop for pane in (reverse (listed-panes clim3:*port*))
		       when (and (typep pane 'clim3:interactor-pane)
				 (eq (layer-around pane) layer)
				 (not (taken-p pane application))
				 (or typein-p
				     (not (typep pane 'typein-pane))))
			 collect pane))
	 (panes (prefer-local-interactors application usable)))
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
