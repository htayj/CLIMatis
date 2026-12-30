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
;;;
;;; If the lines are wrapped, then the rows are as wide as the view, and it
;;; does not move horizontally.  Another width then moves what is in the
;;; view, so the next layout shows the row that was the topmost one.

(defclass text-view (clim3:scroll)
  ((%control :initarg :control :reader control)
   ;; When SHOWN-BEFORE was set, the position of the start of the topmost
   ;; visible row, and how much of that row was hidden.  They are used again
   ;; for the next width, so that the text does not creep.
   (%top-position :initform nil :accessor top-position)
   (%top-distance :initform 0 :accessor top-distance)
   ;; True if the next layout shows that row.
   (%top-noted-p :initform nil :accessor top-noted-p)
   ;; What the view showed before the first change since the last layout:
   ;; :CARET, :OTHER-TEXT, or NIL if nothing has changed.
   (%shown-before :initform nil :accessor shown-before))
  (:default-initargs :hsprawl nil :vsprawl nil))

(defmethod clim3-ext:scrollable-p
    ((zone text-view) (orientation (eql :horizontal)))
  (not (wraps-p (control zone))))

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
			       (* height (shown-row-count (control zone)))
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
	  (unless (top-noted-p zone)
	    (setf (top-position zone) nil))
	  (setf (shown-before zone) nil))))))

(defmethod clim3-ext:impose-child-layouts ((zone text-view))
  (let ((rows (clim3:children zone))
	(shown-before (shiftf (shown-before zone) nil))
	(top-noted-p (shiftf (top-noted-p zone) nil)))
    (clim3-ext:ensure-hsprawl-valid rows)
    (cond ((wraps-p (control zone))
	   (setf (clim3-ext:hpos rows) 0)
	   (clim3-ext:impose-size rows (clim3:width zone)
				  (zone-height rows (clim3:width zone)))
	   (when top-noted-p
	     (setf (clim3-ext:vpos rows) (- (noted-top zone)))))
	  (t
	   (clim3-ext:ensure-vsprawl-valid rows)
	   (multiple-value-bind (width height) (clim3:natural-size rows)
	     (clim3-ext:impose-size
	      rows (max width (clim3:width zone)) height))))
    (when (eq shown-before :caret)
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
   (%row-count :initarg :row-count :initform 10
		:reader shown-row-count)
   (%wrap-p :initarg :wrap-p :initform nil :accessor wrap-p)
   ;; What the scroller and the lines are made for.
   (%wraps-p :initform nil :accessor wraps-p)
   ;; The horizontal position that the caret returns to while it moves
   ;; vertically.
   (%goal-hpos :initform 0 :accessor goal-hpos))
  (:default-initargs :before *text-frame-size* :after *text-frame-size*))

(defmethod (setf wrap-p) :after (wrap-p (control text-editor))
  (declare (ignore wrap-p))
  (update-wrapping control))

;;; Do what the client wants.  The view gets another scroller, because the
;;; horizontal scrollbar comes or goes.  What was visible before still is.
(defun update-wrapping (control)
  (unless (eq (not (wrap-p control)) (not (wraps-p control)))
    (let* ((view (view-zone control))
	   (parent (clim3-ext:parent view)))
      (note-what-is-shown view)
      (setf (wraps-p control) (wrap-p control))
      (setf (clim3:children parent)
	    (if (listp (clim3:children parent))
		(remove view (clim3:children parent))
		(make-array '(0 0))))
      (forget-text-dimensions control)
      (install-text-content control (make-scroller view)))))

;;; The prompt can take several rows, too.
(defmethod (setf prompt) :after (prompt (control text-editor))
  (declare (ignore prompt))
  (when (wraps-p control)
    (forget-text-dimensions control)))

(defmethod initialize-instance :before ((control text-editor) &key)
  (let ((rows (make-instance 'text-rows :control control)))
    (setf (slot-value control '%rows) rows)
    (setf (slot-value control '%view)
	  (make-instance 'text-view :control control :children rows))))

(defmethod initialize-instance :after ((control text-editor) &key)
  (setf (wraps-p control) (wrap-p control))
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
  (if (wraps-p control)
      (clim3-sprawl:sprawl 0 0 nil)
      (let* ((chars (if (null (composition control))
			(displayed-chars control (chars line))
			(values (line-display control line
					      (line-number control line)))))
	     (width (+ (clim3:text-width (clim3-ext:client line)
					 (control-text-style control) chars)
		       *caret-width* (* 2 *text-margin*))))
	(clim3-sprawl:sprawl width width nil))))

(defmethod arrange-line ((control text-editor) line)
  (declare (ignore control line))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Where the lines and the rows are.
;;;
;;; When the lines are wrapped, they have different heights.  Each node of
;;; the tree remembers its height, so these functions only look at the nodes
;;; around one path.  They do not need a layout, but a width.

(defun zone-height (zone width)
  (clim3-sprawl:size (clim3-ext:vsprawl-for-width zone width)))

(defmethod line-top ((control text-editor) line)
  (if (wraps-p control)
      (loop with width = (wrapping-width control)
	    with top = 0
	    for child = line then parent
	    for parent = (clim3-ext:parent child)
	    until (eq parent (rows control))
	    do (block siblings
		 (clim3-ext:map-over-children
		  (lambda (sibling)
		    (when (eq sibling child)
		      (return-from siblings))
		    (incf top (zone-height sibling width)))
		  parent))
	    finally (return top))
      (clim3-ext:with-scale-of (line)
	(* (line-number control line)
	   (line-height (clim3-ext:client line)
			(control-text-style control))))))

;;; Return the line at VPOS and the distance from its top to VPOS.  Above the
;;; first line and below the last one, it is that line.
(defun line-at (control vpos)
  (if (wraps-p control)
      (let ((width (wrapping-width control))
	    (zone (rows control))
	    (rest vpos))
	(loop until (typep zone 'edit-line)
	      do (let ((found nil)
		       (before 0))
		   (block children
		     (clim3-ext:map-over-children
		      (lambda (child)
			(when (and (not (null found))
				   (< rest (+ before
					      (zone-height found width))))
			  (return-from children))
			(unless (null found)
			  (incf before (zone-height found width)))
			(setf found child))
		      zone))
		   (decf rest before)
		   (setf zone found)))
	(values zone rest))
      (let* ((height (control-line-height control))
	     (last (1- (clim3-edit:line-count (buffer control))))
	     (number (max 0 (min last (floor vpos height)))))
	(values (find-line control number) (- vpos (* number height))))))

(defun rows-of-line (control line)
  (wrapped-rows line (displayed-chars control (chars line))
		(wrapping-width control)))

;;; Return the distance from the top of the text to the row of POSITION.
(defun row-top (control position)
  (let* ((last (1- (clim3-edit:line-count (buffer control))))
	 (line (find-line control (min last (car position))))
	 (rows (rows-of-line control line)))
    (+ (line-top control line)
       (* (row-of-column rows (min (cdr position)
				   (length (rows-string rows))))
	  (control-line-height control)))))

(defmethod position-at ((control text-editor) hpos vpos)
  (multiple-value-bind (line rest) (line-at control vpos)
    (let* ((rows (rows-of-line control line))
	   (row (max 0 (min (1- (row-count rows))
			    (floor rest (control-line-height control)))))
	   (number (line-number control line)))
      (multiple-value-bind (caret-column char-column)
	  (column-in-row line rows row hpos)
	(values (cons number caret-column)
		(cons number char-column)
		(ends-before-line-p rows row caret-column))))))

;;; Return true if COLUMN is the end of ROW, but not that of the line.
(defun ends-before-line-p (rows row column)
  (and (< (1+ row) (row-count rows))
       (= column (row-end rows row))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving the view and moving by lines.

;;; Return the scroll position closest to POSITION for which what is from
;;; START to END is visible, or its start if there is not enough space.
(defun position-showing (position start end size)
  (min start (max position (- end size))))

(defun position-area (control position)
  (let ((line (find-line control (car position))))
    (caret-area-in-line control line (displayed-chars control (chars line))
			(cdr position) (at-row-end-p control position))))

;;; Return the scroll positions for which POSITION, or the caret if that is
;;; NIL, is visible.
(defun revealing-place (control &optional position)
  (let ((view (view-zone control)))
    (multiple-value-bind (hpos vpos width height)
	(if (null position)
	    (caret-area control)
	    (position-area control position))
      (let ((top (+ vpos (line-top
			  control
			  (find-line control
				     (car (or position
					      (caret-position control))))))))
	(values (position-showing (clim3-ext:scroll-position view :horizontal)
				  (- hpos *text-margin*)
				  (+ hpos width *text-margin*)
				  (clim3:width view))
		(position-showing (clim3-ext:scroll-position view :vertical)
				  top (+ top height) (clim3:height view)))))))

;;; As long as the view has no width, there are no rows, and the first layout
;;; does this.
(defmethod reveal-caret ((control text-editor) &optional position)
  (cond
    ((null (clim3-ext:client control))
     nil)
    ((no-rows-p control)
     (setf (shown-before (view-zone control)) :caret))
    (t
     (let* ((view (view-zone control))
	    (changed-p (shown-before view)))
       (multiple-value-call #'clim3:scroll-to
	 view (revealing-place control position))
       ;; The next layout can give the view another size.
       (when (and changed-p (null position))
	 (setf (shown-before view) :caret))))))

(defun no-rows-p (control)
  (and (wraps-p control)
       (zerop (clim3:width (view-zone control)))))

;;; Return true if at least a part of the caret is in the view.  The line of
;;; the caret still has its old scale when the one of the view changes.
(defun caret-in-view-p (control)
  (let ((view (view-zone control))
	(rows (rows control))
	(line (find-line control (car (caret-position control)))))
    (clim3-ext:with-scale-of (line)
      (multiple-value-bind (hpos vpos width height) (caret-area control)
	(let ((left (+ hpos (clim3:hpos rows)))
	      (top (+ vpos (line-top control line) (clim3:vpos rows))))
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
		(no-rows-p control)
		(not (eq client (clim3-ext:client line))))
      (note-topmost-row view)
      (setf (shown-before view)
	    (if (caret-in-view-p control) :caret :other-text)))))

;;; Return the scroll position for which the row that was noted is as it was.
(defun noted-top (view)
  (+ (row-top (control view) (top-position view)) (top-distance view)))

;;; Return true if the row that was noted before is still where the last layout
;;; has put it.  The text can have been modified since then.
(defun top-still-there-p (view)
  (let ((rows (rows (control view))))
    (and (not (null (top-position view)))
	 (not (null (clim3:height rows)))
	 (= (clim3:vpos rows)
	    (clim3-layout::limit-position (- (noted-top view))
					  (clim3:height rows)
					  (clim3:height view))))))

(defun note-topmost-row (view)
  (unless (top-still-there-p view)
    (find-topmost-row view))
  (setf (top-noted-p view) t))

(defun find-topmost-row (view)
  (let ((control (control view))
	(vpos (clim3-ext:scroll-position view :vertical)))
    (multiple-value-bind (line rest) (line-at control vpos)
      (let* ((rows (rows-of-line control line))
	     (height (clim3-ext:with-scale-of (line)
		       (line-height (clim3-ext:client line)
				    (control-text-style control))))
	     (row (min (1- (row-count rows)) (floor rest height))))
	(setf (top-position view)
	      (cons (line-number control line) (row-start rows row)))
	(setf (top-distance view) (- rest (* row height)))))))

;;; Return the line that is COUNT rows below ROW of LINE, or above it if COUNT
;;; is negative, and its row.  There is nothing before the first row and after
;;; the last one.
(defun row-at-distance (control line row count)
  (let ((last (1- (clim3-edit:line-count (buffer control))))
	(number (line-number control line)))
    (flet ((rows-in (line)
	     (if (wraps-p control)
		 (row-count (rows-of-line control line))
		 1)))
      (loop with rows = (rows-in line)
	    with target = (+ row count)
	    do (cond ((minusp target)
		      (when (zerop number)
			(return (values line 0)))
		      (setf line (find-line control (decf number))
			    rows (rows-in line))
		      (incf target rows))
		     ((>= target rows)
		      (when (= number last)
			(return (values line (1- rows))))
		      (decf target rows)
		      (setf line (find-line control (incf number))
			    rows (rows-in line)))
		     (t
		      (return (values line target))))))))

;;; Return the line of the caret, its rows, the row that the caret is on, and
;;; its column.
(defun caret-row (control)
  (destructuring-bind (number . column) (caret-position control)
    (let* ((line (find-line control number))
	   (rows (rows-of-line control line)))
      (values line rows
	      (row-of-column rows column
			     (at-row-end-p control (cons number column)))
	      column))))

(defun move-caret-in-row (control line rows row column)
  (let ((position (cons (line-number control line) column)))
    (move-caret control position)
    (when (ends-before-line-p rows row column)
      (setf *new-row-end-position* position))))

;;; Move the caret by COUNT rows.  It goes to the column that is closest to
;;; the horizontal position that it had at first, because characters do not
;;; all have the same width.
(defun move-vertically (control count)
  (let ((buffer (buffer control)))
    (clim3-edit:call-as-command
     (lambda ()
       (multiple-value-bind (line rows row column) (caret-row control)
	 (unless (eq (clim3-edit:previous-command-kind buffer) :vertical)
	   (setf (goal-hpos control) (row-hpos line rows row column)))
	 (setf (clim3-edit:command-kind buffer) :vertical)
	 (multiple-value-bind (line row)
	     (row-at-distance control line row count)
	   (let ((rows (rows-of-line control line)))
	     (move-caret-in-row
	      control line rows row
	      (values (column-in-row line rows row (goal-hpos control))))))))
     buffer)))

;;; Move the caret to the start of its row, or of its line if it is there
;;; already, and to the end in the same way.
(defun move-to-row-start (control)
  (clim3-edit:call-as-command
   (lambda ()
     (multiple-value-bind (line rows row column) (caret-row control)
       (move-caret-in-row control line rows row
			  (if (= column (row-start rows row))
			      0
			      (row-start rows row)))))
   (buffer control)))

(defun move-to-row-end (control)
  (clim3-edit:call-as-command
   (lambda ()
     (multiple-value-bind (line rows row column) (caret-row control)
       (move-caret-in-row control line rows row
			  (if (= column (row-end rows row))
			      (length (rows-string rows))
			      (row-end rows row)))))
   (buffer control)))

(defmethod run-command
    ((control text-editor) (command (eql 'clim3-edit:beginning-of-line)))
  (if (wraps-p control)
      (move-to-row-start control)
      (call-next-method)))

(defmethod run-command
    ((control text-editor) (command (eql 'clim3-edit:end-of-line)))
  (if (wraps-p control)
      (move-to-row-end control)
      (call-next-method)))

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
		      wrap-p
		      (editable-p t) (enabled-p t) text-style wrong-range
		      (edit-table *text-editor-table*) replaces-marked-text-p
		      on-change on-selection-change)
  (check-type columns (integer 1))
  (check-type rows (integer 1))
  (check-type prompt (or null string))
  (make-instance 'text-editor
    :value value :prompt prompt :columns columns :row-count rows
    :wrap-p wrap-p
    :editable-p editable-p :enabled-p enabled-p :text-style text-style
    :wrong-range wrong-range :edit-table edit-table
    :replaces-marked-text-p replaces-marked-text-p
    :on-change on-change :on-selection-change on-selection-change))
