(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TEXT-ROWS.
;;;
;;; The edit lines of a text editor, below each other.

(defclass text-rows (clim3:vtree)
  ((%control :initarg :control :reader control)))

(defun control-line-height (control)
  (clim3-ext:with-scale-of (control)
    (line-height (clim3-ext:client control) (control-text-style control))))

(defmethod clim3:scroll-step
    ((rows text-rows) (orientation (eql :vertical)) (unit (eql :line)))
  (control-line-height (control rows)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TEXT-VIEW.
;;;
;;; This scroll zone has the natural size that the client gave the editor.
;;; Its child is at least as wide as the view, so that the end of a line
;;; that is selected can be shown as such.
;;;
;;; When the size or the scale of the view changes, the next layout moves the
;;; rows so that the caret is still visible.  It does not do that if the user
;;; was looking at another part of the text.

(defclass text-view (clim3:scroll)
  ((%control :initarg :control :reader control)
   ;; What the view showed before the first change since the last layout:
   ;; :CARET, :OTHER-TEXT, or NIL if nothing has changed.
   (%shown-before :initform nil :accessor shown-before))
  (:default-initargs :hsprawl nil :vsprawl nil))

(defmethod clim3-ext:compute-hsprawl ((zone text-view))
  (let* ((control (control zone))
	 (char-width (average-char-width control (clim3-ext:client zone))))
    (setf (clim3-ext:hsprawl zone)
	  (clim3-sprawl:sprawl
	   (* char-width (min *smallest-column-count* (columns control)))
	   (+ (* char-width (columns control))
	      *caret-width* (* 2 *text-margin*))
	   nil))))

(defmethod clim3-ext:compute-vsprawl ((zone text-view))
  (let ((height (line-height (clim3-ext:client zone)
			     (control-text-style (control zone)))))
    (setf (clim3-ext:vsprawl zone)
	  (clim3-sprawl:sprawl height
			       (* height (row-count (control zone)))
			       nil))))

(defun forget-natural-size (view)
  (setf (clim3:hsprawl view) nil)
  (setf (clim3:vsprawl view) nil))

(defmethod (setf clim3-ext:client) :before (new-client (zone text-view))
  (unless (eq new-client (clim3-ext:client zone))
    (forget-natural-size zone)))

(defmethod (setf clim3-ext:scale) :before (new-scale (zone text-view))
  (declare (ignore new-scale))
  (note-what-is-shown zone)
  (forget-natural-size zone))

(defmethod (setf clim3-ext:width) :before (new-width (zone text-view))
  (unless (= new-width (clim3:width zone))
    (note-what-is-shown zone)))

(defmethod (setf clim3-ext:height) :before (new-height (zone text-view))
  (unless (= new-height (clim3:height zone))
    (note-what-is-shown zone)))

;;; What the view showed before does not matter after it has been moved.
(defmethod clim3:scroll-to :around ((zone text-view) hpos vpos)
  (declare (ignore hpos vpos))
  (flet ((place ()
	   (list (clim3-ext:scroll-position zone :horizontal)
		 (clim3-ext:scroll-position zone :vertical))))
    (let ((old-place (place)))
      (multiple-value-prog1 (call-next-method)
	(unless (equal old-place (place))
	  (setf (shown-before zone) nil))))))

(defmethod clim3-ext:impose-child-layouts ((zone text-view))
  (let ((rows (clim3:children zone)))
    (clim3-ext:ensure-hsprawl-valid rows)
    (clim3-ext:ensure-vsprawl-valid rows)
    (multiple-value-bind (width height) (clim3:natural-size rows)
      (clim3-ext:impose-size rows (max width (clim3:width zone)) height))
    (when (eq (shiftf (shown-before zone) nil) :caret)
      (multiple-value-bind (hpos vpos) (revealing-place (control zone))
	(setf (clim3-ext:hpos rows) (- hpos))
	(setf (clim3-ext:vpos rows) (- vpos))))
    (clim3-layout::limit-child-position zone rows)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TEXT-EDITOR.
;;;
;;; A text editor shows several lines in a scroller.  The view moves so
;;; that the caret is visible when the user does something to the text, but
;;; the user can look at another part of the text in between.
;;;
;;; When the text is modified, only the edit lines for the lines that are
;;; not the same are modified, so that a long text can be edited.

(defclass text-editor (text-control)
  ((%rows :reader rows)
   (%view :reader view-zone)
   ;; The natural size, in characters and in lines.
   (%columns :initarg :columns :initform 40 :reader columns)
   (%row-count :initarg :row-count :initform 10 :reader row-count)
   ;; The horizontal position that the caret returns to while it moves
   ;; vertically.
   (%goal-hpos :initform 0 :accessor goal-hpos))
  (:default-initargs :before *text-frame-size* :after *text-frame-size*))

(defmethod initialize-instance :before ((control text-editor) &key)
  (let ((rows (make-instance 'text-rows :control control)))
    (setf (slot-value control '%rows) rows)
    (setf (slot-value control '%view)
	  (make-instance 'text-view :control control :children rows))))

(defmethod initialize-instance :after ((control text-editor) &key)
  (install-text-content control (make-scroller (view-zone control))))

(defmethod text-zone ((control text-editor))
  (rows control))

(defmethod find-line ((control text-editor) index)
  (clim3:find-zone (rows control) index))

(defmethod line-number ((control text-editor) line)
  (declare (ignore control))
  (clim3:zone-index line))

(defmethod make-control-buffer ((control text-editor) string)
  (declare (ignore control))
  (let ((buffer (clim3-edit:make-buffer string)))
    (clim3-edit:move-mark buffer (clim3-edit:point buffer) (cons 0 0))
    buffer))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The lines.

(defun set-line-chars (line chars)
  (unless (string= chars (chars line))
    (setf (chars line) chars)
    (setf (clim3:hsprawl line) nil)))

(defmethod forget-text-dimensions ((control text-editor))
  (forget-natural-size (view-zone control))
  (dotimes (index (clim3:zone-count (rows control)))
    (forget-dimensions (clim3:find-zone (rows control) index))))

;;; Show the lines of the buffer from START to NEW-END in the place of the
;;; edit lines from START to OLD-END.
(defun replace-lines (control start old-end new-end)
  (let ((rows (rows control))
	(end (min old-end new-end)))
    (flet ((line-chars (index)
	     (clim3-edit:buffer-line (buffer control) index)))
      (loop for index from start below end
	    do (set-line-chars (clim3:find-zone rows index)
			       (line-chars index)))
      (loop for index downfrom (1- old-end) to end
	    do (clim3:delete-zone rows index))
      (loop for index from end below new-end
	    do (clim3:insert-zone rows
				  (make-instance 'edit-line
				    :control control :chars (line-chars index))
				  index)))))

;;; Leave out the lines at the start and at the end that are the same.
(defmethod sync-lines ((control text-editor))
  (let ((rows (rows control))
	(buffer (buffer control)))
    (multiple-value-bind (start old-end new-end)
	(clim3-edit:take-changes buffer)
      (cond ((zerop (clim3:zone-count rows))
	     (replace-lines control 0 0 (clim3-edit:line-count buffer))
	     t)
	    ((null start)
	     nil)
	    (t
	     (flet ((same-p (old-index new-index)
		      (string= (chars (clim3:find-zone rows old-index))
			       (clim3-edit:buffer-line buffer new-index))))
	       (loop while (and (< start (min old-end new-end))
				(same-p start start))
		     do (incf start))
	       (loop while (and (< start (min old-end new-end))
				(same-p (1- old-end) (1- new-end)))
		     do (decf old-end)
			(decf new-end)))
	     (replace-lines control start old-end new-end)
	     (< start (max old-end new-end)))))))

;;; A line never needs more space than its text.
(defmethod line-hsprawl ((control text-editor) line)
  (let* ((chars (if (null (composition control))
		    (displayed-chars control (chars line))
		    (values (line-display control line
					  (line-number control line)))))
	 (width (+ (clim3:text-width (clim3-ext:client line)
				     (control-text-style control) chars)
		   *caret-width* (* 2 *text-margin*))))
    (clim3-sprawl:sprawl width width nil)))

(defmethod arrange-line ((control text-editor) line)
  (declare (ignore control line))
  nil)

(defmethod position-at ((control text-editor) hpos vpos)
  (let* ((last (1- (clim3-edit:line-count (buffer control))))
	 (number (max 0 (min last (floor vpos (control-line-height control)))))
	 (line (find-line control number)))
    (multiple-value-bind (caret-column char-column)
	(column-at line (displayed-chars control (chars line)) hpos)
      (values (cons number caret-column) (cons number char-column)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving the view and moving by lines.

;;; Return the scroll position closest to POSITION for which what is from
;;; START to END is visible, or its start if there is not enough space.
(defun position-showing (position start end size)
  (min start (max position (- end size))))

(defun position-area (control position)
  (let ((line (find-line control (car position))))
    (values (column-position line (displayed-chars control (chars line))
			     (cdr position))
	    0
	    *caret-width*
	    (control-line-height control))))

;;; Return the scroll positions for which POSITION, or the caret if that is
;;; NIL, is visible.
(defun revealing-place (control &optional position)
  (let ((view (view-zone control)))
    (multiple-value-bind (hpos vpos width height)
	(if (null position)
	    (caret-area control)
	    (position-area control position))
      (let ((top (+ vpos (* height (car (or position
					    (caret-position control)))))))
	(values (position-showing (clim3-ext:scroll-position view :horizontal)
				  (- hpos *text-margin*)
				  (+ hpos width *text-margin*)
				  (clim3:width view))
		(position-showing (clim3-ext:scroll-position view :vertical)
				  top (+ top height) (clim3:height view)))))))

(defmethod reveal-caret ((control text-editor) &optional position)
  (unless (null (clim3-ext:client control))
    (let* ((view (view-zone control))
	   (changed-p (shown-before view)))
      (multiple-value-call #'clim3:scroll-to
	view (revealing-place control position))
      ;; The next layout can give the view another size.
      (when (and changed-p (null position))
	(setf (shown-before view) :caret)))))

;;; Return true if at least a part of the caret is in the view.  The line of
;;; the caret still has its old scale when the one of the view changes.
(defun caret-in-view-p (control)
  (let ((view (view-zone control))
	(rows (rows control))
	(number (car (caret-position control))))
    (clim3-ext:with-scale-of ((find-line control number))
      (multiple-value-bind (hpos vpos width height) (caret-area control)
	(let ((left (+ hpos (clim3:hpos rows)))
	      (top (+ vpos (* number height) (clim3:vpos rows))))
	  (and (< (- width) left (clim3:width view))
	       (< (- height) top (clim3:height view))))))))

;;; While the view is being connected, it has a client before its lines do.
;;; Nothing has been shown to that client.
(defun note-what-is-shown (view)
  (let* ((control (control view))
	 (line (find-line control (car (caret-position control))))
	 (client (clim3-ext:client view)))
    (unless (or (shown-before view)
		(null client)
		(not (eq client (clim3-ext:client line))))
      (setf (shown-before view)
	    (if (caret-in-view-p control) :caret :other-text)))))

;;; Move the caret by COUNT lines.  It goes to the column that is closest
;;; to the horizontal position that it had at first, because characters do
;;; not all have the same width.
(defun move-vertically (control count)
  (let ((buffer (buffer control)))
    (clim3-edit:call-as-command
     (lambda ()
       (destructuring-bind (number . column) (caret-position control)
	 (unless (eq (clim3-edit:previous-command-kind buffer) :vertical)
	   (let ((line (find-line control number)))
	     (setf (goal-hpos control)
		   (column-position
		    line (displayed-chars control (chars line)) column))))
	 (setf (clim3-edit:command-kind buffer) :vertical)
	 (let* ((last (1- (clim3-edit:line-count buffer)))
		(target (max 0 (min last (+ number count))))
		(line (find-line control target)))
	   (move-caret control
		       (cons target
			     (column-at line
					(displayed-chars control (chars line))
					(goal-hpos control)))))))
     buffer)))

;;; One line of the old page remains visible.
(defun lines-per-page (control)
  (max 1 (1- (floor (clim3:height (view-zone control))
		    (control-line-height control)))))

(defun move-by-pages (control count)
  (let ((count (* count (lines-per-page control))))
    (clim3:scroll-by (view-zone control)
		     0 (* count (control-line-height control)))
    (move-vertically control count)))

;;; These commands make sense only where there are pages.

(clim3-edit:define-edit-command next-page (buffer count)
  (clim3-edit:signal-edit-event buffer :not-handled))

(clim3-edit:define-edit-command previous-page (buffer count)
  (clim3-edit:signal-edit-event buffer :not-handled))

(defmethod run-command
    ((control text-editor) (command (eql 'clim3-edit:next-line)))
  (move-vertically control 1))

(defmethod run-command
    ((control text-editor) (command (eql 'clim3-edit:previous-line)))
  (move-vertically control -1))

(defmethod run-command ((control text-editor) (command (eql 'next-page)))
  (move-by-pages control 1))

(defmethod run-command ((control text-editor) (command (eql 'previous-page)))
  (move-by-pages control -1))

;;; The tab key moves the focus, as it does everywhere else.
(defparameter *text-editor-table*
  (let ((table (clim3-edit:make-edit-table
		:parent clim3-edit:*standard-edit-table*)))
    (clim3-edit:bind-keystroke table '(:page-down) 'next-page)
    (clim3-edit:bind-keystroke table '(:page-up) 'previous-page)
    table))

(defun text-editor (&key (value "") prompt (columns 40) (rows 10)
		      (editable-p t) (enabled-p t) text-style wrong-range
		      (edit-table *text-editor-table*) on-change
		      on-selection-change)
  (check-type columns (integer 1))
  (check-type rows (integer 1))
  (check-type prompt (or null string))
  (make-instance 'text-editor
    :value value :prompt prompt :columns columns :row-count rows
    :editable-p editable-p :enabled-p enabled-p :text-style text-style
    :wrong-range wrong-range :edit-table edit-table :on-change on-change
    :on-selection-change on-selection-change))
