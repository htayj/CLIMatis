(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TEXT-CONTROL.
;;;
;;; The superclass of the gadgets that let the user edit text.  The value
;;; is a string.  The text, the caret, and what can be undone are in a
;;; buffer of the editing core, and instances of EDIT-LINE show it.
;;;
;;; The slots with an initarg contain what the client wants.  The others
;;; contain what the user has done.

(defclass text-control (decorated value-gadget focus-mixin)
  ((%editable-p :initarg :editable-p :initform t :accessor editable-p)
   ;; NIL, or a string that is shown while there is no text.
   (%prompt :initarg :prompt :initform nil :accessor prompt)
   (%showing-prompt-p :initform nil :accessor showing-prompt-p)
   ;; NIL stands for the style in the theme.
   (%text-style :initarg :text-style :initform nil :reader text-style)
   (%edit-table :initarg :edit-table :accessor edit-table)
   ;; True if what is inserted replaces a text that the user has selected
   ;; by setting the mark, and not only one that was selected with the
   ;; shift key or the pointer.
   (%replaces-marked-text-p :initarg :replaces-marked-text-p :initform nil
			    :accessor replaces-marked-text-p)
   ;; Performed with the index of the caret.  See SELECTION-CHANGED.
   (%on-selection-change :initarg :on-selection-change :initform nil
			 :accessor on-selection-change)
   ;; NIL, or a CONS of the indices of the start and the end of what is
   ;; wrong with the value.
   (%wrong-range :initarg :wrong-range :initform nil)
   (%buffer :initform nil :accessor buffer)
   ;; The value that the client has most recently given, or been told.
   (%known-value :initform "" :accessor known-value)
   ;; True if the user has modified the text since the last update, and not
   ;; by undoing or redoing anything.
   (%correctable-p :initform nil :accessor correctable-p)
   ;; What DESCRIBED-DIMENSIONS returned.
   (%known-dimensions :initform nil :accessor known-dimensions)
   ;; What WRONG-RANGE was most recently set to.
   (%marked-range :initform nil :accessor marked-range)
   ;; Two marks that follow that range when the text is modified, or NIL.
   (%wrong-marks :initform nil :accessor wrong-marks)
   ;; What is between the mark and the point of the buffer is selected
   ;; unless this is NIL.  If it is :MARK, then the user has set the mark,
   ;; and moving the caret by means of any command modifies the selection.
   ;; If it is :EXTENDED, only commands with the shift key do that.
   (%selection-kind :initform nil :accessor selection-kind)
   ;; A CONS of the text that is being composed and the column of the caret
   ;; in it, which can be NIL.  If there is no such text, NIL.
   (%composition :initform nil :accessor composition)
   ;; NIL, or a position between two rows of a line.  A caret there is at
   ;; the end of the first row, and not at the start of the second one.
   (%row-end-position :initform nil :accessor row-end-position)
   ;; This alternates while the caret blinks.
   (%caret-on-p :initform t :accessor caret-on-p)
   (%blink-timer :initform nil :accessor blink-timer)
   ;; While text is being selected by means of the pointer, a list of the
   ;; start and the end of what the first press selected, and of :CHARACTER,
   ;; :WORD, or :ALL.  The first two are marks, because the text can be
   ;; modified while the button is held.
   (%anchor :initform nil :accessor anchor)
   (%drag-timer :initform nil :accessor drag-timer)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What a subclass supplies.

;;; Return a new buffer that contains STRING.
(defgeneric make-control-buffer (control string))

;;; Make the edit lines show what is in the buffer.  Return true if the
;;; text is not the same as the one that they showed before.
(defgeneric sync-lines (control))

;;; The text style or the natural size is another one now.
(defgeneric forget-text-dimensions (control))

;;; Return the edit line that shows the line with the number INDEX, and
;;; the number of the line that LINE shows.
(defgeneric find-line (control index))

(defgeneric line-number (control line))

;;; Move the view, if there is one, so that a caret at POSITION would be
;;; visible, or the actual one if POSITION is NIL.
(defgeneric reveal-caret (control &optional position))

;;; Return the zone that contains the edit lines and nothing else, and the
;;; zone that shows a part of it.
(defgeneric text-zone (control))

(defgeneric view-zone (control))

;;; Return the position in the buffer of the caret that is closest to the
;;; position HPOS, VPOS, which is relative to the text zone, and as a
;;; second value the position of the character that is there.  The third
;;; value is true if the caret is at the end of a row that the line continues
;;; after.
(defgeneric position-at (control hpos vpos))

;;; Return the distance from the top of the text zone to that of LINE.
(defgeneric line-top (control line))

(defmethod line-top ((control text-control) line)
  (declare (ignore line))
  0)

(defmethod wraps-p ((control text-control))
  nil)

;;; Return the characters to display instead of CHARS, which are those of
;;; an edit line or a part of them.
(defgeneric displayed-chars (control chars))

;;; Execute the edit command COMMAND.
(defgeneric run-command (control command))

(defmethod run-command ((control text-control) command)
  (clim3-edit:execute-command command (buffer control)))

;;; Return true if the text must not be seen by others.
(defgeneric hidden-p (control))

(defmethod hidden-p ((control text-control))
  nil)

;;; Font glyphs exist for graphic characters only.
(defmethod displayed-chars ((control text-control) chars)
  (if (every #'graphic-char-p chars)
      chars
      (substitute-if-not #\Space #'graphic-char-p chars)))

(defun field-role (control)
  (if (editable-p control) 'clim3:editable-field 'clim3:read-only-field))

(defmethod control-rendition ((control text-control))
  (clim3-ext:effective-rendition
   (list (field-role control)
         (when (showing-prompt-p control) 'clim3:command-prompt)
         (when (text-style control)
           (clim3:make-rendition :text-style (text-style control))))))

(defmethod control-text-style ((control text-control))
  (clim3:rendition-text-style (control-rendition control)))

(defmethod caret-color ((control text-control))
  (role-ink (field-role control)))

(defmethod clim3-ext:refresh-rendition ((control text-control))
  (forget-text-dimensions control))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The value, and the range that is wrong.

(defmethod initialize-instance :after
    ((control text-control) &key value wrong-range)
  (setf (buffer control) (make-control-buffer control (or value "")))
  (setf (known-value control) (or value ""))
  (sync-lines control)
  (setf (wrong-range control) wrong-range))

(defmethod actions ((control text-control))
  (cons (on-selection-change control) (call-next-method)))

(defmethod value ((control text-control))
  (clim3-edit:buffer-string (buffer control)))

;;; The control whose client is being told about a value.
(defvar *told-control* nil)

(defun caret-position (control)
  (let ((point (clim3-edit:point (buffer control))))
    (cons (clim3-edit:line point) (clim3-edit:column point))))

(defun move-caret (control position)
  (let ((buffer (buffer control)))
    (clim3-edit:move-mark buffer (clim3-edit:point buffer) position)))

(defun text-end (buffer)
  (let ((line (1- (clim3-edit:line-count buffer))))
    (cons line (length (clim3-edit:buffer-line buffer line)))))

(defun limit-position (buffer position)
  (let ((line (min (car position) (1- (clim3-edit:line-count buffer)))))
    (cons line (min (cdr position)
		    (length (clim3-edit:buffer-line buffer line))))))

;;; The user can undo this.  If the client corrects a value that it has
;;; just been told about, then the correction is undone together with what
;;; the user did.  The caret stays where it is, unless it is at the end of
;;; some text or in a buffer for a single line.
(defmethod (setf value) (new-value (control text-control))
  (let* ((buffer (buffer control))
	 (string (or new-value ""))
	 (old-position (caret-position control))
	 (at-end-p (and (equal old-position (text-end buffer))
			(or (clim3-edit:one-line-p buffer)
			    (not (empty-p control))))))
    (check-type string string)
    (setf (known-value control) string)
    (unless (string= string (value control))
      (drop-composition control)
      (clim3-edit:with-edit-step
	  (buffer :amend-p (eq *told-control* control))
	(setf (clim3-edit:buffer-string buffer) string)
	(unless at-end-p
	  (move-caret control (limit-position buffer old-position))))
      (clim3-edit:end-command-sequence buffer)
      (setf (selection-kind control) nil)
      (setf (row-end-position control) nil)
      (sync-lines control)))
  new-value)

;;; Return the positions of the start and the end of what is wrong as two
;;; values, or NIL.  The mark at the start goes to the end of what is
;;; inserted there, so if there is nothing between the two marks, it can
;;; overtake the other one.
(defun wrong-positions (control)
  (if (null (wrong-marks control))
      nil
      (destructuring-bind (start end) (wrong-marks control)
	(flet ((mark-position (mark)
		 (cons (clim3-edit:line mark) (clim3-edit:column mark))))
	  (let ((start (mark-position start))
		(end (mark-position end)))
	    (values (if (before-p end start) end start) end))))))

(defgeneric wrong-range (control))

(defmethod wrong-range ((control text-control))
  (multiple-value-bind (start end) (wrong-positions control)
    (if (null start)
	nil
	(cons (clim3-edit:position-index (buffer control) start)
	      (clim3-edit:position-index (buffer control) end)))))

;;; Mark what is between two indices as wrong, or nothing if NEW-RANGE is
;;; NIL.  The mark follows the characters when the text is modified, and it
;;; stays there until this function is called again.
(defgeneric (setf wrong-range) (new-range control))

(defmethod (setf wrong-range) (new-range (control text-control))
  (check-type new-range (or null (cons (integer 0) (integer 0))))
  (let ((buffer (buffer control)))
    (loop for mark in (wrong-marks control)
	  do (clim3-edit:delete-mark buffer mark))
    (setf (slot-value control '%wrong-range) new-range)
    (setf (marked-range control) new-range)
    (setf (wrong-marks control)
	  (if (null new-range)
	      nil
	      (destructuring-bind (start . end) new-range
		(let ((size (length (value control))))
		  (unless (<= start end)
		    (error "The range ~s ends before it starts." new-range))
		  (loop for index in (list (min start size) (min end size))
			for sticky in '(:right :left)
			for (line . column)
			  = (clim3-edit:index-position buffer index)
			collect (clim3-edit:make-mark
				 buffer line column :sticky sticky)))))))
  new-range)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The selection.

;;; Return the positions of the start and the end of the selection as two
;;; values, or NIL if nothing is selected.
(defun selection (control)
  (if (null (selection-kind control))
      nil
      (multiple-value-bind (start end) (clim3-edit:region (buffer control))
	(if (or (null start) (equal start end))
	    nil
	    (values start end)))))

;;; Return the number of characters before the caret.
(defun caret-index (control)
  (clim3-edit:position-index (buffer control) (caret-position control)))

;;; Return a CONS of the indices of the start and the end of the selection,
;;; or NIL if nothing is selected.
(defun selection-range (control)
  (multiple-value-bind (start end) (selection control)
    (if (null start)
	nil
	(cons (clim3-edit:position-index (buffer control) start)
	      (clim3-edit:position-index (buffer control) end)))))

;;; Return the positions of the caret and of the selection.
(defun selection-state (control)
  (cons (caret-position control)
	(loop for position in (multiple-value-list (selection control))
	      unless (null position)
		collect (cons (clim3-edit:line position)
			      (clim3-edit:column position)))))

;;; This function is called when the user has moved the caret or modified
;;; the selection, including by modifying the text.  It is called after
;;; VALUE-CHANGED.
(defgeneric selection-changed (control))

(defmethod selection-changed ((control text-control))
  (unless (null (on-selection-change control))
    (perform-with-value (on-selection-change control)
			control (caret-index control))))

;;; Return the text that is selected, or NIL if there is none.
(defun selected-text (control)
  (multiple-value-bind (start end) (selection control)
    (if (null start)
	nil
	(clim3-edit:region-string (buffer control) start end))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What a line looks like.

;;; The caret does not blink in a window that does not have the keyboard.
(defun caret-visible-p (control)
  (and (focused-p control)
       (caret-on-p control)
       (not (dimmed-p control))))

;;; Return a list of the columns on the line LINE-NUMBER, which has LENGTH
;;; characters, that are between two positions, or NIL if there are none.
(defun columns-on-line (line-number length start end)
  (if (<= (clim3-edit:line start) line-number (clim3-edit:line end))
      (list (if (= (clim3-edit:line start) line-number)
		(clim3-edit:column start)
		0)
	    (if (= (clim3-edit:line end) line-number)
		(clim3-edit:column end)
		length))
      nil))

(defun empty-p (control)
  (let ((buffer (buffer control)))
    (and (= 1 (clim3-edit:line-count buffer))
	 (string= "" (clim3-edit:buffer-line buffer 0)))))

(defun prompting-p (control)
  (and (not (null (prompt control)))
       (null (composition control))
       (empty-p control)))

;;; Placeholder and input fonts can have different advances. Switching
;;; between them is a change of metrics, not just a change of string.
(defun update-prompt-metrics (control)
  (let ((prompting (prompting-p control)))
    (unless (eq prompting (showing-prompt-p control))
      (setf (showing-prompt-p control) prompting)
      (forget-text-dimensions control))))

(defmethod sync-lines :after ((control text-control)) (update-prompt-metrics control))
(defmethod (setf prompt) :after (new (control text-control))
  (declare (ignore new)) (update-prompt-metrics control))
(defmethod (setf composition) :after (new (control text-control))
  (declare (ignore new)) (update-prompt-metrics control))

;;; Annotations are shown between the characters of a line, but they do not
;;; belong to the text.  They are a list with an element (COLUMN STRING) for
;;; each one, with ascending columns.  A caret at that column is after the
;;; annotation.
(defgeneric shown-annotations (control))

(defmethod shown-annotations ((control text-control))
  '())

(defun annotated-chars (chars annotations)
  (with-output-to-string (stream)
    (loop with start = 0
	  for (column string) in annotations
	  do (write-string chars stream :start start :end column)
	     (write-string string stream)
	     (setf start column)
	  finally (write-string chars stream :start start))))

;;; Return the column in the annotated characters.  If BEFORE-P is true, it is
;;; the one before an annotation at COLUMN.
(defun annotated-column (column annotations &optional before-p)
  (+ column
     (loop for (start string) in annotations
	   while (if before-p (< start column) (<= start column))
	   sum (length string))))

;;; The inverse.  Everything in an annotation is at its column.
(defun column-without-annotations (column annotations)
  (loop for (start string) in annotations
	do (cond ((<= column start) (return column))
		 ((<= column (+ start (length string))) (return start))
		 (t (decf column (length string))))
	finally (return column)))

;;; Return the annotations for the characters with the text that is being
;;; composed at COLUMN.
(defun composed-annotations (control column)
  (let ((annotations (shown-annotations control))
	(length (length (car (composition control)))))
    (if (or (null column) (zerop length))
	annotations
	(loop for (start string) in annotations
	      collect (list (if (> start column) (+ start length) start)
			    string)))))

;;; The caret is before the prompt and not on it.
(defun text-indentation (control)
  (if (prompting-p control) *caret-width* 0))

;;; Return the string that LINE displays when it shows the line with the
;;; number NUMBER, without the prompt, and the column of the caret or NIL.
(defun line-display (control line number)
  (let* ((point (clim3-edit:point (buffer control)))
	 (column (if (= number (clim3-edit:line point))
		     (clim3-edit:column point)
		     nil))
	 (chars (chars line)))
    (multiple-value-bind (displayed caret)
	(if (or (null column) (null (composition control)))
	    (values (displayed-chars control chars) column)
	    (destructuring-bind (text . cursor) (composition control)
	      (values (displayed-chars
		       control
		       (concatenate 'string (subseq chars 0 column) text
				    (subseq chars column)))
		      (+ column (or cursor (length text))))))
      (let ((annotations (composed-annotations control column)))
	(if (null annotations)
	    (values displayed caret)
	    (values (annotated-chars displayed annotations)
		    (if (null caret)
			nil
			(annotated-column caret annotations))))))))

(defmethod line-string ((control text-control) line)
  (cond ((prompting-p control)
	 (prompt control))
	((and (null (composition control)) (null (shown-annotations control)))
	 (displayed-chars control (chars line)))
	(t
	 (values (line-display control line (line-number control line))))))

;;; Hidden text is copied as the dots that the user sees.
(defmethod clim3-ext:zone-copy-text ((zone edit-line))
  (line-string (control zone) zone))

;;; Return true if a caret at POSITION would be at the end of a row.
(defun at-row-end-p (control position)
  (and (null (composition control))
       (equal position (row-end-position control))))

(defmethod line-look ((control text-control) line)
  (let* ((buffer (buffer control))
	 (number (line-number control line))
	 (length (length (chars line)))
	 (point (clim3-edit:point buffer))
	 (composition (composition control))
	 (composition-length (length (car composition)))
	 (annotations (composed-annotations
		       control
		       (if (= number (clim3-edit:line point))
			   (clim3-edit:column point)
			   nil))))
    (labels ((annotated-columns (columns)
	       (if (or (null columns) (null annotations))
		   columns
		   (destructuring-bind (start end) columns
		     (list (annotated-column start annotations)
			   (annotated-column end annotations (< start end))))))
	     (display-columns (columns)
	       ;; What is after the point moves to the right to make room for
	       ;; the text being composed.
	       (annotated-columns
		(if (= number (clim3-edit:line point))
		    (loop for column in columns
			  collect (if (> column (clim3-edit:column point))
				      (+ column composition-length)
				      column))
		    columns))))
      (multiple-value-bind (chars caret) (line-display control line number)
	(multiple-value-bind (start end) (selection control)
	  (make-look
	   :chars (if (prompting-p control) (prompt control) chars)
	   :indentation (text-indentation control)
           :color (clim3:rendition-foreground-ink (control-rendition control))
	   :selection (if (null start)
			  nil
			  (display-columns
			   (columns-on-line number length start end)))
	   :objects (loop for (start end) in (visible-extents control)
			  for columns = (columns-on-line
					 number length start end)
			  unless (or (null columns) (apply #'= columns))
			    collect (display-columns columns))
	   :selection-opacity (if (focused-p control)
				  *selection-opacity*
				  *idle-selection-opacity*)
	   :end-selected-p (and (not (null start))
				(<= (car start) number (1- (car end))))
	   :composition (if (or (null composition) (null caret))
			    nil
			    (let ((column (clim3-edit:column point)))
			      (annotated-columns
			       (list column (+ column composition-length)))))
	   :annotations (if (prompting-p control)
			    '()
			    (loop for (column string) in annotations
				  for start = (annotated-column
					       column annotations t)
				  collect (list start
						(+ start (length string)))))
	   :wrong (multiple-value-bind (start end) (wrong-positions control)
		    (if (null start)
			nil
			(display-columns
			 (columns-on-line number length start end))))
	   :caret (if (and (not (null caret))
			   (caret-visible-p control)
			   (or (null composition)
			       (not (null (cdr composition)))))
		      caret
		      nil)
	   :caret-at-row-end-p (and (not (null caret))
				    (at-row-end-p
				     control (caret-position control)))))))))

;;; Return the position and the size of the caret relative to its line, or
;;; to where the caret would be.
(defun caret-area (control)
  (let* ((number (car (caret-position control)))
	 (line (find-line control number)))
    (multiple-value-bind (chars column) (line-display control line number)
      (caret-area-in-line control line chars column
			  (at-row-end-p control (caret-position control))))))

;;; Return the width that decides where the rows of LINE end, or NIL.
(defun wrapping-width (control)
  (if (wraps-p control)
      (clim3:width (view-zone control))
      nil))

(defun caret-area-in-line (control line chars column at-row-end-p)
  (let* ((rows (wrapped-rows line chars (wrapping-width control)))
	 (row (row-of-column rows column at-row-end-p))
         (height (line-height (clim3-ext:client line) control)))
    (values (- (row-hpos line rows row column) (offset line))
	    (* row height)
	    *caret-width*
	    height)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The caret blinks while the control has the focus and its window has the
;;; keyboard.  There is no timer otherwise.

;;; The number of seconds between two changes.
(defparameter *blink-time* 53/100)

(defun stop-blinking (control)
  (let ((timer (shiftf (blink-timer control) nil)))
    (unless (null timer)
      (clim3:cancel timer)))
  (setf (caret-on-p control) t))

(defun may-blink-p (control)
  (and (focused-p control)
       (active-p control)
       (let ((root (clim3-ext:root-zone control)))
	 (clim3-ext:window-focused-p (clim3-ext:parent root) root))))

(defun schedule-blink (control)
  (setf (blink-timer control)
	(clim3:schedule control *blink-time* :tag :blink)))

;;; Show the caret, and do not let it disappear for a while.
(defun restart-blinking (control)
  (stop-blinking control)
  (when (may-blink-p control)
    (schedule-blink control)))

(defun blink (control)
  (setf (blink-timer control) nil)
  (cond ((may-blink-p control)
	 (setf (caret-on-p control) (not (caret-on-p control)))
	 (schedule-blink control))
	(t
	 (setf (caret-on-p control) t))))

(defmethod clim3:handle-event
    ((control text-control) (event clim3:focus-in-event))
  (restart-blinking control)
  (call-next-method))

(defmethod clim3:handle-event
    ((control text-control) (event clim3:focus-out-event))
  (stop-blinking control)
  (call-next-method))

(defmethod (setf enabled-p) :after (enabled-p (control text-control))
  (declare (ignore enabled-p))
  (note-activity control)
  (restart-blinking control))

(defmethod (setf editable-p) :after (editable-p (control text-control))
  (declare (ignore editable-p))
  (forget-text-dimensions control)
  (note-activity control))

;;; Whether the control can be edited can have changed.
(defun note-activity (control)
  (unless (clim3:accepts-text-p control)
    (drop-composition control))
  (unless (eq (may-blink-p control) (not (null (blink-timer control))))
    (restart-blinking control)))

;;; These methods are called before the ones of FOCUS-MIXIN.
(defmethod clim3:focus-gained progn ((control text-control))
  (setf (focused-p control) t)
  (cancel-input control)
  (clim3-edit:end-command-sequence (buffer control))
  (restart-blinking control))

(defmethod clim3:focus-lost progn ((control text-control))
  (setf (focused-p control) nil)
  (stop-blinking control)
  (set-composition control nil))

(defmethod clim3:handle-event
    ((control text-control) (event clim3:timer-event))
  (case (clim3:event-tag event)
    (:blink (blink control) t)
    (:drag (scroll-drag control) t)
    (t (call-next-method))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Operating a text control.

;;; What the user deletes from a hidden text can not be inserted anywhere
;;; else, but text from elsewhere can be inserted there, without objects.
(defun call-with-kill-ring (function control)
  (if (hidden-p control)
      (let ((clim3-edit:*kill-ring*
	      (mapcar #'clim3-edit:text-string clim3-edit:*kill-ring*)))
	(funcall function))
      (funcall function)))

;;; This function is called when the user says that the value is complete.
;;; See VALUE-CHANGED.
(defgeneric activated (control value))

;;; The function that OPERATE calls can set this to what ROW-END-POSITION
;;; will be.
(defvar *new-row-end-position*)

;;; Call FUNCTION, which does something to the buffer on behalf of the
;;; user, and update everything else before the client is told.  The view
;;; then shows SHOWN-POSITION, or the caret if that is NIL.  If
;;; UNDO-P is true, then what the client does is a step of its own.
;;; Return true, unless FUNCTION tried something that is not allowed or
;;; signaled the event :NOT-HANDLED.
(defun operate (control function &key undo-p shown-position)
  (let ((buffer (buffer control))
	(*new-row-end-position* nil)
	(selection-before (selection-state control))
	(activated-p nil)
	(refused-p nil)
	(changed-p nil))
    (drop-composition control)
    (flet ((note-event (event)
	     (when (eq (clim3-edit:event-buffer event) buffer)
	       (case (clim3-edit:event-name event)
		 (:activate (setf activated-p t))
		 ((:read-only :not-handled) (setf refused-p t))))))
      (unwind-protect
	   (handler-bind ((clim3-edit:edit-event #'note-event))
	     (call-with-kill-ring
	      (lambda ()
		(let ((clim3-edit:*read-only-p* (not (editable-p control))))
		  (clim3-edit:with-edit-step (buffer)
		    (funcall function))))
	      control))
	(setf (row-end-position control) *new-row-end-position*)
	(setf changed-p (sync-lines control))))
    (reveal-caret control shown-position)
    (restart-blinking control)
    (when changed-p
      (setf (correctable-p control) (not undo-p))
      (let ((*told-control* (if undo-p nil control))
	    (value (value control)))
	(unless (null (on-change control))
	  (setf (known-value control) value))
	(value-changed control value)))
    (unless (equal selection-before (selection-state control))
      (selection-changed control))
    (when activated-p
      (activated control (value control)))
    (not refused-p)))

;;; Commands on words and expressions would tell where those of a hidden text
;;; are.
(defparameter *commands-on-hidden-text*
  '((clim3-edit:forward-word . clim3-edit:end-of-line)
    (clim3-edit:backward-word . clim3-edit:beginning-of-line)
    (clim3-edit:kill-word . clim3-edit:kill-line)
    (clim3-edit:backward-kill-word . clim3-edit:backward-kill-line)
    (clim3-edit:forward-expression . clim3-edit:end-of-line)
    (clim3-edit:backward-expression . clim3-edit:beginning-of-line)
    (clim3-edit:kill-expression . clim3-edit:kill-line)
    (clim3-edit:backward-kill-expression . clim3-edit:backward-kill-line)
    (clim3-edit:transpose-expressions . clim3-edit:end-of-line)
    (clim3-edit:upcase-word . clim3-edit:end-of-line)
    (clim3-edit:downcase-word . clim3-edit:end-of-line)
    (clim3-edit:capitalize-word . clim3-edit:end-of-line)
    (clim3-edit:transpose-words . clim3-edit:end-of-line)))

;;; These functions are called by the function that OPERATE calls.

(defun put-caret (control position)
  (move-caret control position)
  (clim3-edit:end-command-sequence (buffer control)))

(defun delete-selection (control)
  (multiple-value-bind (start end) (selection control)
    (unless (null start)
      (let ((buffer (buffer control)))
	(clim3-edit:call-as-command
	 (lambda () (clim3-edit:delete-region buffer start end))
	 buffer)))))

;;; Something is about to be inserted at the caret.
(defun make-place (control)
  (unless (and (eq (selection-kind control) :mark)
	       (not (replaces-marked-text-p control)))
    (delete-selection control)))

;;; Say what is selected after COMMAND.
(defun adjust-selection-kind (control command extending-p)
  (setf (selection-kind control)
	(cond ((clim3-edit:changed-p (buffer control)) nil)
	      ((member command '(clim3-edit:set-mark
				 clim3-edit:exchange-point-and-mark))
	       :mark)
	      ((eq command 'clim3-edit:select-all) :extended)
	      ((eq command 'clim3-edit:copy-region) nil)
	      ((or extending-p
		   (eq (selection-kind control) :mark)
		   (eq command 'clim3-edit:activate))
	       (selection-kind control))
	      (t nil))))

(defun run-command-on-selection (control command extending-p)
  (let ((buffer (buffer control)))
    (multiple-value-bind (start end) (selection control)
      (cond ((and (not (null start))
		  (not extending-p)
		  (eq (selection-kind control) :extended)
		  (member command '(clim3-edit:forward-char
				    clim3-edit:backward-char)))
	     (put-caret control (if (eq command 'clim3-edit:forward-char)
				    end
				    start)))
	    ((and (not (null start))
		  (member command '(clim3-edit:delete-char
				    clim3-edit:delete-backward-char)))
	     (delete-selection control))
	    ((and (null start)
		  (member command '(clim3-edit:kill-region
				    clim3-edit:copy-region)))
	     ;; There can be a mark, but the user does not see it.
	     nil)
	    (t
	     (when (member command '(clim3-edit:self-insert
				     clim3-edit:newline
				     clim3-edit:yank))
	       (make-place control))
	     (when (and extending-p (null (selection-kind control)))
	       (clim3-edit:put-mark buffer (clim3-edit:point buffer))
	       (setf (selection-kind control) :extended))
	     (run-command control command))))
    (adjust-selection-kind control command extending-p)))

(defun perform-command (control command extending-p)
  (let ((command (or (if (hidden-p control)
			 (cdr (assoc command *commands-on-hidden-text*))
			 nil)
		     command)))
    (operate control
	     (lambda ()
	       (run-command-on-selection control command extending-p))
	     :undo-p (member command '(clim3-edit:undo clim3-edit:redo)))))

;;; Insert TEXT, which is a string or a fragment, at the caret.  See
;;; MAKE-PLACE for what happens to the selection.  If TYPED-P is true, then
;;; TEXT is a string, and it continues the text that was typed before.
(defun insert-text (control text typed-p)
  (operate control
	   (lambda ()
	     (let ((buffer (buffer control)))
	       (make-place control)
	       (if typed-p
		   (clim3-edit:type-string buffer text)
		   (clim3-edit:call-as-command
		    (lambda ()
		      (clim3-edit:insert
		       buffer (clim3-edit:point buffer) text))
		    buffer))
	       (setf (selection-kind control) nil)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The clipboard.  A hidden text is never copied, so nothing is cut from
;;; it either.
;;;
;;; If there are objects in the selection, then a fragment is copied.  Other
;;; programs get its text.

(defun copy-selection (control)
  (multiple-value-bind (start end) (selection control)
    (unless (or (null start) (hidden-p control))
      (setf (clim3:clipboard (clim3-ext:client control))
	    (clim3-edit:region-text (buffer control) start end)))))

(defun cut-selection (control)
  (unless (or (null (selection control)) (hidden-p control))
    (copy-selection control)
    (operate control (lambda ()
		       (delete-selection control)
		       (when (clim3-edit:changed-p (buffer control))
			 (setf (selection-kind control) nil))))))

;;; Return STRING with a newline for each of the ways to end a line.
(defun normalize-line-ends (string)
  (if (null (find #\Return string))
      string
      (with-output-to-string (stream)
	(loop for previous = nil then char
	      for char across string
	      do (cond ((char/= char #\Newline #\Return)
			(write-char char stream))
		       ((and (eql char #\Newline) (eql previous #\Return))
			nil)
		       (t
			(terpri stream)))))))

;;; Return a string or a fragment.  Another program can copy something at any
;;; time, so the clipboard is read only once.
(defun text-to-paste (control)
  (multiple-value-bind (copied kind)
      (clim3:clipboard (clim3-ext:client control))
    (if (and (typep copied 'clim3-edit:fragment) (not (hidden-p control)))
	copied
	(normalize-line-ends
	 (or (clim3-ext:text-of-contents copied kind) "")))))

;;; If nothing would be inserted, then the selection stays.
(defun paste (control)
  (let* ((text (text-to-paste control))
	 (string (clim3-edit:text-string text)))
    (unless (string= "" (if (clim3-edit:one-line-p (buffer control))
			    (string-trim '(#\Newline) string)
			    string))
      (insert-text control text nil))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Objects.
;;;
;;; A part of the text can stand for an object, and it is painted on a
;;; background of its own.  When the user modifies it, it becomes ordinary
;;; text, until that is undone.  The object of the extent in the buffer is
;;; an instance of BUFFER-OBJECT, for the parser.  There are no objects in a
;;; hidden text.

;;; Return a list with the start and the end of each object.
(defun visible-extents (control)
  (if (hidden-p control)
      '()
      (clim3-edit:buffer-extents (buffer control))))

;;; Put OBJECT, presented as TYPE, in the place of the text between the
;;; indices START and END, or in the place of the selection.  A caret in that
;;; text is after the object then.  As for (SETF VALUE), the client is not
;;; told, and the user can undo it.
(defun insert-object (control object
		      &key (type (clim3:ptype-of object)) range)
  (check-type range (or null (cons (integer 0) (integer 0))))
  (when (hidden-p control)
    (error "There can not be an object in the hidden text of ~s." control))
  (let ((buffer (buffer control))
	(string (clim3:present-to-string object type))
	(label (clim3:ptype type)))
    (when (every (lambda (char) (char= char #\Newline)) string)
      (error "The object ~s does not have a text." object))
    (drop-composition control)
    (multiple-value-bind (start end)
	(if (null range)
	    (selection control)
	    (values (clim3-edit:index-position buffer (car range))
		    (clim3-edit:index-position buffer (cdr range))))
      (let ((start (or start (caret-position control))))
	(setf start (cons (clim3-edit:line start) (clim3-edit:column start)))
	(clim3-edit:with-edit-step
	    (buffer :amend-p (eq *told-control* control))
	  (unless (null end)
	    (clim3-edit:delete-region buffer start end))
	  (clim3-edit:insert
	   buffer start
	   (clim3-edit:make-fragment
	    string
	    (list (list 0 (length string)
			(clim3:buffer-object object label))))))))
    (clim3-edit:end-command-sequence buffer)
    (setf (selection-kind control) nil)
    (setf (row-end-position control) nil)
    (sync-lines control)
    (setf (known-value control) (value control))
    (reveal-caret control))
  object)

;;; Return a vector of the characters and of the instances of BUFFER-OBJECT
;;; in the text, for MAKE-INPUT-BUFFER.  The second value is a vector of the
;;; index in the value where each of them starts, and of the length of the
;;; value.
(defun text-elements (control)
  (let ((string (value control))
	(buffer (buffer control))
	(elements '())
	(indices '())
	(index 0))
    (flet ((add (element new-index)
	     (push element elements)
	     (push index indices)
	     (setf index new-index)))
      (loop for (start end object) in (visible-extents control)
	    do (loop with start-index = (clim3-edit:position-index buffer start)
		     while (< index start-index)
		     do (add (char string index) (1+ index)))
	       (add object (clim3-edit:position-index buffer end)))
      (loop while (< index (length string))
	    do (add (char string index) (1+ index))))
    (values (coerce (nreverse elements) 'vector)
	    (coerce (nreverse (cons index indices)) 'vector))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The keyboard.

;;; Return KEYSTROKE without the modifiers that have already been taken
;;; into account to find its character.
(defun simplified-keystroke (keystroke)
  (destructuring-bind (key . modifiers) (remove :lock keystroke)
    (if (and (characterp key) (graphic-char-p key)
	     (equal modifiers '(:shift)))
	(list key)
	(cons key modifiers))))

;;; Return the name of the command for KEYSTROKE, or NIL.  The second value
;;; is true if the command extends the selection because of the shift key.
(defun command-for-keystroke (control keystroke)
  (let ((command (clim3-edit:find-edit-command
		  (edit-table control) keystroke)))
    (if (or (not (null command)) (not (member :shift (rest keystroke))))
	(values command nil)
	(values (clim3-edit:find-edit-command
		 (edit-table control)
		 (cons (first keystroke) (remove :shift (rest keystroke))))
		t))))

;;; Return true if there is something to do for the key press EVENT.
(defun handle-text-key (control event)
  (cond ((clim3:event-matches-p event :copy)
	 ;; Otherwise the window can still have a mark in printed output.
	 (when (selection control)
	   (copy-selection control)
	   t))
	((clim3:event-matches-p event :cut)
	 (cut-selection control)
	 t)
	((clim3:event-matches-p event :paste)
	 (paste control)
	 t)
	((and (eq (selection-kind control) :mark)
	      (clim3:event-matches-p event :abort))
	 (operate control (lambda () (setf (selection-kind control) nil))))
	(t
	 (let ((clim3-edit:*keystroke*
		 (simplified-keystroke (clim3:event-keystroke event))))
	   (multiple-value-bind (command extending-p)
	       (command-for-keystroke control clim3-edit:*keystroke*)
	     (if (null command)
		 nil
		 (perform-command control command extending-p)))))))

(defmethod clim3:handle-event
    ((control text-control) (event clim3:key-press-event))
  (or (and (not (null (clim3:event-keystroke event)))
	   (active-p control)
	   (handle-text-key control event))
      (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text that is typed or composed.

(defmethod clim3:accepts-text-p ((control text-control))
  (cond ((not (and (editable-p control) (active-p control)))
	 nil)
	((hidden-p control)
	 :hidden)
	(t
	 t)))

;;; Return the position of ZONE relative to CONTAINER, which contains it.  No
;;; zone between the two scales its child.
(defun zone-distance (zone container)
  (loop with hpos = 0
	with vpos = 0
	until (eq zone container)
	do (incf hpos (clim3:hpos zone))
	   (incf vpos (clim3:vpos zone))
	   (setf zone (clim3-ext:parent zone))
	finally (return (values hpos vpos))))

;;; A caret that has been scrolled out of the view counts as being at the
;;; edge of it.
(defmethod clim3:text-cursor-area ((control text-control))
  (let ((view (view-zone control)))
    (multiple-value-bind (hpos vpos width height) (caret-area control)
      (multiple-value-bind (text-hpos text-vpos)
	  (zone-distance (text-zone control) view)
	(multiple-value-bind (view-hpos view-vpos)
	    (zone-distance view control)
	  (let ((vpos (+ vpos text-vpos
			 (line-top control
				   (find-line control
					      (car (caret-position control)))))))
	    (values (+ view-hpos
		       (max 0 (min (+ hpos text-hpos) (clim3:width view))))
		    (+ view-vpos
		       (max 0 (min vpos (- (clim3:height view) height))))
		    width
		    height)))))))

(defmethod clim3-ext:show-focus-area ((control text-control))
  (multiple-value-call #'clim3-ext:scroll-area-into-view
    control (clim3:text-cursor-area control)))

(defun set-composition (control composition)
  (unless (equal composition (composition control))
    (setf (composition control) composition)
    ;; The line can be wider now.
    (setf (clim3:hsprawl (find-line control (car (caret-position control))))
	  nil)))

;;; Forget the text being composed because something else happens to the
;;; text or to the caret.
(defun drop-composition (control)
  (unless (null (composition control))
    (set-composition control nil)
    (cancel-input control)))

;;; What the input method is composing when CONTROL gets the focus was meant for
;;; another control, which may no longer be in the window.
(defun cancel-input (control)
  (let ((root (clim3-ext:root-zone control)))
    (clim3-ext:cancel-composition (clim3-ext:parent root) root)))

(defun without-control-characters (string)
  (remove-if-not #'graphic-char-p string))

(defmethod clim3:handle-event
    ((control text-control) (event clim3:text-input-event))
  (cond ((null (clim3:accepts-text-p control))
	 (call-next-method))
	(t
	 (set-composition control nil)
	 (let ((text (without-control-characters
		      (clim3:event-text event))))
	   (unless (string= text "")
	     (insert-text control text t)))
	 t)))

;;; The text being composed takes the place of the selection.
(defmethod clim3:handle-event
    ((control text-control) (event clim3:composition-event))
  (let ((text (without-control-characters (clim3:event-text event)))
	(cursor (clim3:event-cursor event)))
    (cond ((null (clim3:accepts-text-p control))
	   (call-next-method))
	  ((string= text "")
	   (set-composition control nil)
	   (restart-blinking control)
	   t)
	  (t
	   (unless (null (selection control))
	     (insert-text control "" nil))
	   ;; The client has been told, and it can have done anything.
	   (when (clim3:accepts-text-p control)
	     (set-composition control
			      (cons text
				    (if (null cursor)
					nil
					(max 0 (min cursor (length text))))))
	     (reveal-caret control)
	     (restart-blinking control))
	   t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The pointer.  A press moves the caret, and dragging selects characters.
;;; After a double click, entire words are selected, and after a triple
;;; click the entire line.

(clim3:define-gesture :extend-selection (:button-press :button-1 :shift))

(defun selecting-gesture-p (event)
  (or (clim3:event-matches-p event :select)
      (clim3:event-matches-p event :extend-selection)))

(defmethod clim3-ext:press-gives-focus-p ((control text-control) event)
  (and (selecting-gesture-p event)
       (clim3:accepts-focus-p control)))

;;; Return the start and the end of what is selected at a position.
(defun unit-bounds (control unit caret-position char-position)
  (let ((buffer (buffer control)))
    (ecase unit
      (:character
       (values caret-position caret-position))
      (:word
       (if (hidden-p control)
	   (unit-bounds control :all caret-position char-position)
	   (clim3-edit:word-bounds buffer char-position)))
      (:all
       (let ((line (car caret-position)))
	 (values (cons line 0)
		 (if (< (1+ line) (clim3-edit:line-count buffer))
		     (cons (1+ line) 0)
		     (text-end buffer))))))))

(defun before-p (position1 position2)
  (or (< (car position1) (car position2))
      (and (= (car position1) (car position2))
	   (< (cdr position1) (cdr position2)))))

;;; Let a drag start with the text between two positions.
(defun place-anchor (control start end unit)
  (forget-anchor control)
  (setf (anchor control)
	(flet ((mark-at (position)
		 (clim3-edit:make-mark (buffer control)
				       (clim3-edit:line position)
				       (clim3-edit:column position)
				       :sticky :left)))
	  (list (mark-at start) (mark-at end) unit))))

(defun forget-anchor (control)
  (loop for mark in (butlast (shiftf (anchor control) nil))
	do (clim3-edit:delete-mark (buffer control) mark)))

;;; Return the start and the end as positions, and the unit.
(defun anchor-bounds (control)
  (destructuring-bind (start end unit) (anchor control)
    (values (cons (clim3-edit:line start) (clim3-edit:column start))
	    (cons (clim3-edit:line end) (clim3-edit:column end))
	    unit)))

;;; Select everything from the anchor to a position.  The view shows that
;;; position, and not the end of the word or the line.  If it did, then the
;;; text would move under the pointer, and the next motion would select more.
(defun select-to (control caret-position char-position
		  &optional at-row-end-p)
  (multiple-value-bind (anchor-start anchor-end unit) (anchor-bounds control)
    (multiple-value-bind (start end)
	(unit-bounds control unit caret-position char-position)
      (operate control
	       (lambda ()
		 (cond ((before-p start anchor-start)
			(clim3-edit:put-mark (buffer control) anchor-end)
			(put-caret control start))
		       (t
			(clim3-edit:put-mark (buffer control) anchor-start)
			(put-caret control (if (before-p end anchor-end)
					       anchor-end
					       end))))
		 (when at-row-end-p
		   (setf *new-row-end-position* caret-position))
		 (setf (selection-kind control) :extended))
	       :shown-position caret-position))))

;;; Return the position of the pointer relative to the text zone.
(defun pointer-in-text (control)
  (clim3-ext:pointer-position (clim3-ext:client control) (text-zone control)))

(defun drag-selection (control)
  (multiple-value-bind (hpos vpos) (pointer-in-text control)
    (unless (or (null hpos) (null (anchor control)))
      (multiple-value-call #'select-to control
	(position-at control hpos vpos)))))

;;; The number of seconds between two steps while the pointer is outside of
;;; the view.
(defparameter *drag-scroll-time* 1/20)

;;; Return -1, 0, or 1 for each dimension.
(defun pointer-direction (control)
  (let ((view (view-zone control)))
    (multiple-value-bind (hpos vpos)
	(clim3-ext:pointer-position (clim3-ext:client control) view)
      (flet ((direction (position size)
	       (cond ((minusp position) -1)
		     ((>= position size) 1)
		     (t 0))))
	(if (null hpos)
	    (values 0 0)
	    (values (direction hpos (clim3:width view))
		    (direction vpos (clim3:height view))))))))

(defun stop-drag-timer (control)
  (let ((timer (shiftf (drag-timer control) nil)))
    (unless (null timer)
      (clim3:cancel timer))))

(defun adjust-drag-timer (control)
  (multiple-value-bind (horizontal vertical) (pointer-direction control)
    (cond ((and (zerop horizontal) (zerop vertical))
	   (stop-drag-timer control))
	  ((null (drag-timer control))
	   (setf (drag-timer control)
		 (clim3:schedule control *drag-scroll-time*
				 :tag :drag :repeat *drag-scroll-time*))))))

;;; The farther away the pointer is, the farther the caret moves.  It moves
;;; by at least one character, unless nothing is hidden there.
(defun scroll-drag (control)
  (let ((before (caret-position control)))
    (drag-selection control)
    (let ((horizontal (pointer-direction control))
	  (after (caret-position control)))
      (when (and (equal before after)
		 (not (null (anchor control)))
		 (not (wraps-p control))
		 (not (zerop horizontal)))
	(let ((next (cons (car after)
			  (max 0 (+ (cdr after) horizontal)))))
	  (select-to control
		     (limit-position (buffer control) next)
		     (limit-position (buffer control) next)))))))

(defun end-drag (control)
  (stop-drag-timer control)
  (forget-anchor control))

(defun start-drag (control event)
  (drop-composition control)
  (multiple-value-bind (caret-position char-position at-row-end-p)
      (multiple-value-call #'position-at control
	(clim3:event-position event (text-zone control)))
    (let ((unit (case (clim3:event-click-count event)
		  (1 :character)
		  (2 :word)
		  (t :all))))
      (if (clim3:event-matches-p event :extend-selection)
	  (let ((start (if (null (selection control))
			   (caret-position control)
			   (clim3-edit:mark (buffer control)))))
	    (place-anchor control start start :character))
	  (multiple-value-bind (start end)
	      (unit-bounds control unit caret-position char-position)
	    (place-anchor control start end unit)))
      (clim3:track-pointer control
	:motion (lambda (hpos vpos)
		  (declare (ignore hpos vpos))
		  (drag-selection control)
		  (adjust-drag-timer control))
	:end (lambda (hpos vpos)
	       (declare (ignore hpos vpos))
	       (end-drag control)))
      (select-to control caret-position char-position at-row-end-p))))

(defmethod clim3-ext:accepts-press-p ((control text-control) event)
  (or (and (selecting-gesture-p event) (active-p control))
      (call-next-method)))

(defmethod clim3:handle-event
    ((control text-control) (event clim3:button-press-event))
  (cond ((and (selecting-gesture-p event) (active-p control))
	 (start-drag control event)
	 t)
	(t
	 (call-next-method))))
