(cl:in-package #:clim3-demo-typed-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The desk of an office that pays its 1000 people and gives them
;;; leave.  Everything can be typed in the line at the bottom, and
;;; whatever is on the screen can be clicked on instead.  F4 opens a calendar
;;; for a day.

(define-demo typed-input
    ((%limit :initform 500 :accessor limit)
     ;; The most recent one first.
     (%entries :initform '() :accessor entries)
     (%next-number :initform 1 :accessor next-number)
     (%entries-wrap :initform (clim3:wrap) :reader entries-wrap))
  :title "Typed input"
  :group :input
  :page-width 1100
  :documentation "Type a command.  Tab completes, and a click also gives an argument."
  :commands (pay book-leave set-limit remove-entry clim3:evaluate-form))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; People.

(defclass person ()
  ((%name :initarg :name :reader name)))

(defparameter *people*
  (loop for first in '("ada" "adam" "bea" "ben" "carl" "cleo" "dana" "eli" "emma"
		       "finn" "gwen" "hugo" "ida" "ivan" "june" "kim" "lena" "liam"
		       "mara" "nils" "olga" "paul" "rosa" "sven" "tess")
	append (loop for last in '("abel" "adler" "baker" "berg" "blum" "chen"
				   "cole" "dahl" "diaz" "egger" "falk" "fox"
				   "gall" "haas" "holm" "iyer" "jung" "kern"
				   "klein" "koch" "lang" "lind" "marsh" "meyer"
				   "nagy" "noor" "olsen" "ott" "park" "petit"
				   "quist" "reed" "roth" "sato" "silva" "stein"
				   "todd" "vogel" "weiss" "young")
		     collect (make-instance 'person
			       :name (concatenate 'string first "." last)))))

(clim3:define-presentation-type member-of-staff (clim3:member-type) ()
  (:default-initargs :choices *people* :name-key #'name))

(defmethod clim3:describe-type ((type member-of-staff) stream)
  (write-string "a person" stream))

(defun name-prefix-p (token)
  (some (lambda (person)
	  (eql 0 (search token (name person) :test #'char-equal)))
	*people*))

(defmethod clim3:describe-wrong-name ((type member-of-staff) token)
  (if (name-prefix-p token)
      nil
      (format nil "Nobody has the name ~a." token)))

(defmethod clim3:unparse (type (object person) stream view)
  (declare (ignore type view))
  (clim3:write-token (name object) stream))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Amounts.  The limit can change at any time, and a parser that looks
;;; at it is always right, because nothing is remembered.

(clim3:define-presentation-type amount (clim3:integer-type) ()
  (:default-initargs :low 1))

(defmethod clim3:describe-type ((type amount) stream)
  (write-string "an amount" stream))

(defmethod clim3:parse ((type amount) buffer view)
  (declare (ignore view))
  (let ((amount (call-next-method))
	(limit (limit (current-demo))))
    (when (> amount limit)
      (clim3:signal-parse-error
       buffer :extendable-p nil
	      :message (format nil "No more than ~d can be paid at once." limit)))
    amount))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Days, and periods, the text of which contains two days.

(defclass day ()
  ((%year :initarg :year :reader year)
   (%month :initarg :month :reader month)
   (%date :initarg :date :reader date)))

(defun day-number (day)
  (+ (* 10000 (year day)) (* 100 (month day)) (date day)))

(defun month-length (year month)
  (case month
    (2 (if (and (zerop (mod year 4))
		(or (plusp (mod year 100)) (zerop (mod year 400))))
	   29
	   28))
    ((4 6 9 11) 30)
    (t 31)))

(defun make-day (year month date)
  (make-instance 'day :year year :month month :date date))

(defun next-day (day)
  (cond ((< (date day) (month-length (year day) (month day)))
	 (make-day (year day) (month day) (1+ (date day))))
	((< (month day) 12)
	 (make-day (year day) (1+ (month day)) 1))
	(t
	 (make-day (1+ (year day)) 1 1))))

;;; Return the day that a text such as 2026-12-24 stands for, or NIL.
(defun find-day (text)
  (when (and (= (length text) 10)
	     (loop for char across text
		   for index from 0
		   always (if (member index '(4 7))
			      (char= char #\-)
			      (digit-char-p char))))
    (let ((year (parse-integer text :end 4))
	  (month (parse-integer text :start 5 :end 7))
	  (date (parse-integer text :start 8)))
      (when (and (<= 1 month 12) (<= 1 date (month-length year month)))
	(make-day year month date)))))

(defmethod clim3:unparse (type (object day) stream view)
  (declare (ignore type view))
  (format stream "~4,'0d-~2,'0d-~2,'0d"
	  (year object) (month object) (date object)))

(clim3:define-presentation-type calendar-day () ())

(defmethod clim3:ptypep (object (type calendar-day))
  (typep object 'day))

(defmethod clim3:describe-type ((type calendar-day) stream)
  (write-string "a day such as 2026-12-24" stream))

(defmethod clim3:parse ((type calendar-day) buffer view)
  (declare (ignore view))
  (let ((text (clim3:read-text-token buffer)))
    (or (find-day text)
	(clim3:signal-parse-error buffer :extendable-p (< (length text) 10)))))

(defclass period ()
  ((%start :initarg :start :reader start-of)
   (%end :initarg :end :reader end-of)))

(defmethod clim3:unparse (type (object period) stream view)
  (declare (ignore type))
  (clim3:unparse 'calendar-day (start-of object) stream view)
  (write-string " to " stream)
  (clim3:unparse 'calendar-day (end-of object) stream view))

(clim3:define-presentation-type period-of-days () ())

(defmethod clim3:ptypep (object (type period-of-days))
  (typep object 'period))

(defmethod clim3:describe-type ((type period-of-days) stream)
  (write-string "a period such as 2026-12-24 to 2026-12-31" stream))

(defmethod clim3:parse ((type period-of-days) buffer view)
  (flet ((parse-part (type)
	   (nth-value 0 (clim3:parse (clim3:ptype type) buffer view))))
    (let ((position (clim3:buffer-position buffer))
	  (start (parse-part 'calendar-day))
	  (end (progn (parse-part '(member :choices ("to") :test equal))
		      (parse-part 'calendar-day))))
      (when (< (day-number end) (day-number start))
	(clim3:signal-parse-error
	 buffer :position position :extendable-p nil
		:message "The period ends before it starts."))
      (make-instance 'period :start start :end end))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What has been entered.

(defclass entry ()
  ((%number :initarg :number :reader entry-number)
   (%person :initarg :person :reader person-of)
   ;; An integer or a period.
   (%content :initarg :content :reader content-of)))

(defun entry-name (entry)
  (format nil "no.~d" (entry-number entry)))

(defun entry-names ()
  (loop for entry in (entries (current-demo))
	collect (cons (entry-name entry) entry)))

(defmethod clim3:unparse (type (object entry) stream view)
  (declare (ignore type view))
  (clim3:write-token (entry-name object) stream))

;;; The entries are not always the same, so they are looked up each time.
(clim3:define-presentation-type existing-entry () ())

(defmethod clim3:ptypep (object (type existing-entry))
  (and (member object (entries (current-demo)) :test #'eq) t))

(defmethod clim3:describe-type ((type existing-entry) stream)
  (write-string "an entry such as no.1" stream))

(defmethod clim3:parse ((type existing-entry) buffer view)
  (declare (ignore view))
  (clim3:parse-name (entry-names) buffer))

(defmethod clim3:completions ((type existing-entry) buffer view)
  (declare (ignore view))
  (clim3:complete-names (entry-names) buffer))

(defun show-entries (demo)
  (setf (clim3:child (entries-wrap demo))
	(clim3:vbox
	 (append (loop for entry in (entries demo)
		       collect (clim3:vsnug
				(clim3:left
				 (clim3:present entry :type 'existing-entry
						      :view demo))))
		 (list (clim3:sponge))))))

(defun add-entry (person content)
  (let ((demo (current-demo)))
    (push (make-instance 'entry
	    :number (next-number demo) :person person :content content)
	  (entries demo))
    (incf (next-number demo))
    (show-entries demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command pay ((person member-of-staff) (amount amount))
  (add-entry person amount)
  (show-message (format nil "~a gets ~d." (name person) amount)))

(clim3:define-command book-leave
    ((person member-of-staff) (period period-of-days))
  (add-entry person period)
  (show-message (format nil "~a has leave from ~a."
			(name person)
			(clim3:present-to-string period 'period-of-days))))

;;; The user is asked for the limit in a dialog, which shows the present one.
(clim3:define-command set-limit
    ((limit (integer :low 1)
	    :default (limit (current-demo))
	    :prompt "The most that can be paid at once"))
  (setf (limit (current-demo)) limit)
  (show-message (format nil "Up to ~d can be paid at once." limit)))

(defmethod clim3-ext:argument-style
    ((application clim3:application) (command-name (eql 'set-limit)))
  :dialog)

(clim3:define-command remove-entry ((entry existing-entry))
  (let ((demo (current-demo)))
    (setf (entries demo) (remove entry (entries demo)))
    (show-entries demo)
    (show-message (format nil "~a was removed." (entry-name entry)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones.

(defmethod clim3:presentation-content (type object (view typed-input))
  (clim3:border 3 (label (clim3:present-to-string object type view))))

(defmethod clim3:presentation-content
    (type (object entry) (view typed-input))
  (declare (ignore type))
  (let ((content (content-of object)))
    (clim3:border
     3 (label (format nil "~a   ~a   ~a"
		      (entry-name object) (name (person-of object))
		      (if (integerp content)
			  content
			  (clim3:present-to-string
			   content 'period-of-days view)))))))

(defun column (width title zone)
  (clim3:hbrick
   width
   (clim3:vbox* (heading title) (clim3:vbrick 6) (clim3:sponge zone))))

;;; A row is never lower than its text, whatever room there is.
(defun list-of-objects (objects type demo)
  (clim3:vscroll
   (clim3:vbox
    (loop for object in objects
	  collect (clim3:vsnug
		   (clim3:left
		    (clim3:present object :type type :view demo)))))))

(defparameter *first-day* (make-day 2026 12 24))

(defun shown-days ()
  (loop repeat 11
	for day = *first-day* then (next-day day)
	collect day))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The calendar beside the line, for the day at the caret.  A day in it is
;;; an ordinary presentation.

;;; Return 0 for a Monday and 6 for a Sunday.
(defun weekday (day)
  (let ((year (if (< (month day) 3) (1- (year day)) (year day))))
    (mod (+ year (floor year 4) (- (floor year 100)) (floor year 400)
	    (elt '(0 3 2 5 0 3 5 1 4 6 2 4) (1- (month day)))
	    (date day) -1)
	 7)))

;;; Return the first day of the month that is COUNT months after DAY.
(defun first-of-month (day &optional (count 0))
  (multiple-value-bind (years month)
      (floor (+ (1- (month day)) count) 12)
    (make-day (+ (year day) years) (1+ month) 1)))

;;; A function without parameters that returns the day that it is.
(defvar *today-function*
  (lambda ()
    (multiple-value-bind (second minute hour date month year)
	(get-decoded-time)
      (declare (ignore second minute hour))
      (make-day year month date))))

(defun same-day-p (day other-day)
  (and (not (null other-day))
       (= (day-number day) (day-number other-day))))

(defun calendar-cell (zone)
  (clim3:hbrick 30 (clim3:vbrick 26 (clim3:center zone))))

(defparameter *chosen-day-color* (clim3:make-color 0.75 0.8 1.0))

;;; As large as the other days.
(defparameter *today-style* (clim3:text-style :free :sans :bold 12))

(defun date-zone (day chosen-day)
  (calendar-cell
   (make-instance 'clim3:standard-presentation
     :gem day
     :type (clim3:ptype 'calendar-day)
     :content (let* ((text (format nil "~d" (date day)))
		     (zone (clim3:border
			    3 (if (same-day-p day (funcall *today-function*))
				  (label text *today-style* *accent*)
				  (label text)))))
		(if (same-day-p day chosen-day)
		    (panel zone *chosen-day-color*)
		    zone)))))

(defun week-rows (first chosen-day)
  (let ((cells (append (loop repeat (weekday first)
			     collect (calendar-cell (clim3:sponge)))
		       (loop for date from 1 to (month-length (year first)
							      (month first))
			     collect (date-zone (make-day (year first) (month first)
							  date)
						chosen-day)))))
    (loop while (not (null cells))
	  collect (clim3:hbox
		   (append (loop repeat 7
				 while (not (null cells))
				 collect (pop cells))
			   (list (clim3:sponge)))))))

;;; Show the month that starts with FIRST in WRAP.
(defun show-month (wrap first chosen-day)
  (flet ((turn-button (text count)
	   (clim3-gadgets:button
	    (label text)
	    (lambda (button)
	      (declare (ignore button))
	      (show-month wrap (first-of-month first count) chosen-day)))))
    (setf (clim3:child wrap)
	  (clim3:vbox*
	   (clim3:hbox* (turn-button "<" -1)
			(clim3:sponge)
			(clim3:center (label (format nil "~4,'0d-~2,'0d"
						     (year first) (month first))
					     *heading-style* *accent*))
			(clim3:sponge)
			(turn-button ">" 1))
	   (clim3:hbox (loop for name in '("Mo" "Tu" "We" "Th" "Fr" "Sa" "Su")
			     collect (calendar-cell (label name))))
	   (clim3:vbox (week-rows first chosen-day))))))

(defmethod clim3:make-picker ((type calendar-day) day view)
  (declare (ignore view))
  (let ((wrap (clim3:wrap)))
    (show-month wrap (first-of-month (or day (funcall *today-function*))) day)
    (clim3:border 6 wrap)))

;;; A few of the people, from all over the list.
(defun shown-people ()
  (loop for index from 0 below (length *people*) by 97
	collect (elt *people* index)))

(defmethod make-zone ((demo typed-input))
  (show-entries demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Pay" 'pay)
	     (command-button "Book leave" 'book-leave)
	     (command-button "Set limit" 'set-limit)
	     (command-button "Remove entry" 'remove-entry)
	     (label "Any of 1000 people, or a Lisp form.  F4: calendar.  Alt+Return: dialog."))
    (clim3:vbrick 12)
    (clim3:sponge
     (clim3:hbox*
      (column 170 "People"
	      (list-of-objects (shown-people) 'member-of-staff demo))
      (clim3:hbrick 20)
      (column 120 "Days" (list-of-objects (shown-days) 'calendar-day demo))
      (clim3:hbrick 20)
      (clim3:sponge
       (clim3:vbox* (heading "Entries") (clim3:vbrick 6)
		    (clim3:sponge (entries-wrap demo))))))
    (clim3:vbrick 10)
    (clim3:interactor-pane :command-prompt "Command" :columns 60
			   :focused-p t :transcript-lines 5))))
