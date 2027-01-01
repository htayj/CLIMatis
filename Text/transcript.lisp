(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The sink protocol.
;;;
;;; A text output stream sends its output to a sink.  The stream takes
;;; care of styles, colors, tabs, and newlines, and the sink decides
;;; what zones the output turns into.  In particular, the sink decides
;;; what to do with a line that is too long.

;;; Add the characters of STRING from START to END at the end of the
;;; output.  None of them is a newline.  STYLE is fully specified.
(defgeneric clim3-ext:append-text (sink string start end style color))

;;; Add ZONE at the end of the output.
(defgeneric clim3-ext:append-zone (sink zone))

;;; Make subsequent output start a new line.
(defgeneric clim3-ext:end-line (sink))

;;; Add ZONE at the end of the output as a line of its own.
(defgeneric clim3-ext:append-block (sink zone))

(defmethod clim3-ext:append-block :before (sink zone)
  (declare (ignore sink))
  (clim3-ext:check-unconnected (list zone)))

(defmethod clim3-ext:append-block (sink zone)
  (unless (clim3-ext:sink-start-line-p sink)
    (clim3-ext:end-line sink))
  (clim3-ext:append-zone sink zone)
  (clim3-ext:end-line sink))

;;; Make subsequent output on the same line start at least POSITION units to
;;; the right of the left margin.  This does not count as a character.
(defgeneric clim3-ext:append-tab (sink position))

(defmethod clim3-ext:append-tab :before (sink position)
  (declare (ignore sink))
  (check-type position distance))

(defmethod clim3-ext:append-tab (sink position)
  (declare (ignore sink position))
  nil)

;;; Remove all of the output.
(defgeneric clim3-ext:clear-sink (sink))

;;; Return the number of characters and zones since the last newline.
(defgeneric clim3-ext:sink-column (sink))

;;; Return true if nothing has been added since the last newline.  A stop
;;; does not count as a character, but it is something.
(defgeneric clim3-ext:sink-start-line-p (sink))

(defmethod clim3-ext:sink-start-line-p (sink)
  (zerop (clim3-ext:sink-column sink)))

;;; The line format of the lines that are started from now on, or NIL.  A
;;; sink that does not have one ignores it.
(defgeneric clim3-ext:sink-line-format (sink))

(defgeneric (setf clim3-ext:sink-line-format) (format sink))

(defmethod clim3-ext:sink-line-format (sink)
  (declare (ignore sink))
  nil)

(defmethod (setf clim3-ext:sink-line-format) (format sink)
  (declare (ignore sink))
  format)

;;; Return the text style and the color of a new stream as two values.
(defgeneric clim3-ext:sink-defaults (sink))

(defmethod clim3-ext:sink-defaults (sink)
  (values clim3:*default-text-style* *default-color*))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TRANSCRIPT.
;;;
;;; A transcript is a sink, and also a zone that shows the output.
;;; Each line is a zone of its own.  If the transcript wraps, then that
;;; zone is a paragraph, and it is broken so that it fits in the width of
;;; the transcript.  Otherwise, lines are not broken.  A block is a child
;;; of the transcript as well, so it gets the width of the transcript.

(defclass clim3:transcript (clim3:vtree)
  ((%layers :initarg :layers :initform :unsupplied :reader layers)
   (%style :initarg :style :reader style)
   (%color :initarg :color :reader color)
   (%wrap-p :initarg :wrap-p :initform nil :reader wrap-p)
   ;; The largest number of lines that are kept, or NIL.
   (%limit :initarg :limit :initform nil :reader limit)
   (%line-format :initform nil :accessor clim3-ext:sink-line-format)
   ;; The last line, or NIL if subsequent output starts a new one.
   (%open-line :initform nil :accessor open-line)
   ;; What KEEP-VIEW has returned.
   (%view-remainder :initform 0 :accessor view-remainder)))

;;; If LIMIT is not NIL, then the first lines are deleted when a line has
;;; ended and there are more than LIMIT of them.
(defun layered-transcript (layers wrap &optional limit)
  (let ((value (resolve-layers layers)))
    (make-instance 'clim3:transcript
      :wrap-p wrap :limit limit :layers layers
      :style (clim3:rendition-text-style value)
      :color (clim3:rendition-foreground-ink value))))

(defun clim3:transcript (&key style color wrap limit rendition)
  (check-type limit (or null (integer 1)))
  (layered-transcript (local-layers rendition style color) wrap limit))

(defun layered-defaults (sink)
  (if (eq (layers sink) :unsupplied)
      (values (style sink) (color sink))
      (let ((value (resolve-layers (layers sink))))
        (values (clim3:rendition-text-style value)
                (clim3:rendition-foreground-ink value)
                (or (layers sink) :ordinary)))))

(defmethod clim3-ext:sink-defaults ((sink clim3:transcript))
  (layered-defaults sink))

(defun add-at-end (transcript zone)
  (clim3:insert-zone transcript zone (clim3:zone-count transcript))
  zone)

(defun row-class (format wrap-p)
  (if (or wrap-p (wrapping-format-p format))
      'clim3:paragraph
      'line))

(defun line-layers (default)
  ;; Historically WITH-TEXT-STYLE alone did not change empty line height.
  (if (or (eq *writing-layers* :unsupplied) (every #'consp *writing-layers*))
      (layers default)
      *writing-layers*))

(defun add-line (transcript)
  (let ((format (clim3-ext:sink-line-format transcript))
	(wrap-p (wrap-p transcript)))
    (add-at-end transcript
		(make-instance (row-class format wrap-p)
		  :transcript-line-p t
                  :layers (line-layers transcript)
                  :style (style transcript)
		  :line-format (row-format format wrap-p)))))

(defun ensure-open-line (transcript)
  (or (open-line transcript)
      (setf (open-line transcript) (add-line transcript))))

(defmethod clim3-ext:append-text
    ((sink clim3:transcript) string start end style color)
  (when (< start end)
    (append-chars (ensure-open-line sink) string start end style color)))

(defmethod clim3-ext:append-zone ((sink clim3:transcript) zone)
  (unless (null (clim3-ext:parent zone))
    (error "The zone ~s already has a parent." zone))
  (append-child (ensure-open-line sink) zone))

(defmethod clim3-ext:append-tab ((sink clim3:transcript) position)
  (append-stop (ensure-open-line sink) position))

;;; ZONE is not shown any more.  If a stream has made it to contain output,
;;; then let the zones in it be used again.
(defgeneric release-contents (zone))

(defmethod release-contents (zone)
  (declare (ignore zone))
  nil)

(defun release-zone (zone)
  (setf (clim3-ext:parent zone) nil)
  (release-contents zone))

;;; Release what the client supplied: the block itself, or the zones that
;;; were written to a line of the transcript.
(defun release-output (child)
  (unless (null (clim3-ext:parent child))
    (setf (clim3-ext:parent child) nil))
  (cond ((and (typep child 'row) (transcript-line-p child))
	 (when (find-if #'clim3:zone-p (items child))
	   (remove-zones child)))
	((typep child 'indented)
	 (let ((block (clim3:child child)))
	   (setf (clim3:children child) nil)
	   (release-contents block)))
	(t (release-contents child))))

;;; Remove the zones, but not the text, from CONTENTS, which is a row or a
;;; transcript that a collector has made.  Whoever has the presentation that
;;; contains it can still use it.
(defun remove-zones (contents)
  (typecase contents
    (row
     (let ((zones (clim3:children contents)))
       (unless (null zones)
	 (decf (column contents) (reduce #'+ zones :key #'columns-of))
	 (let* ((items (items contents))
		(others (remove-if #'clim3:zone-p items)))
	   (replace items others)
	   (fill items nil :start (length others))
	   (setf (fill-pointer items) (length others)))
	 (mapc #'release-zone zones)
	 (note-row-changed contents))))
    (clim3:transcript
     (loop for i downfrom (1- (clim3:zone-count contents)) to 0
	   for child = (clim3:find-zone contents i)
	   do (if (and (typep child 'row) (transcript-line-p child))
		  (remove-zones child)
		  (progn (clim3:delete-zone contents i)
			 (release-output child)))))))

;;; What the user sees stays where it is when LINE, the first one, is deleted.
(defun keep-view-without (transcript line)
  (unless (or (null (clim3-ext:client transcript))
	      (null (clim3:width transcript)))
    (setf (view-remainder transcript)
	  (clim3-layout::keep-view
	   transcript
	   (clim3-ext:with-scale-of (transcript)
	     (clim3-layout::height-for-width line (clim3:width transcript)))
	   (view-remainder transcript)))))

(defun delete-first-lines (transcript)
  (unless (null (limit transcript))
    (loop while (> (clim3:zone-count transcript) (limit transcript))
	  do (let ((line (clim3:find-zone transcript 0)))
	       (keep-view-without transcript line)
	       (clim3:delete-zone transcript 0)
	       (release-output line)))))

;;; An update of a pane keeps the transcript but can change its limit.
(defun change-transcript-limit (transcript limit)
  (check-type limit (or null (integer 1)))
  (unless (eql limit (limit transcript))
    (setf (slot-value transcript '%limit) limit)
    (delete-first-lines transcript)))

(defmethod clim3-ext:end-line ((sink clim3:transcript))
  (when (null (open-line sink))
    (add-line sink))
  (setf (open-line sink) nil)
  (delete-first-lines sink))

(defmethod clim3-ext:append-block ((sink clim3:transcript) zone)
  (when (typep zone 'row)
    (setf (transcript-line-p zone) nil))
  (setf (open-line sink) nil)
  (let ((format (clim3-ext:sink-line-format sink)))
    (add-at-end sink (if (zerop (margins format))
			 zone
			 (make-instance 'indented
			   :left (left-margin format)
			   :right (right-margin format)
			   :children zone))))
  (delete-first-lines sink))

(defmethod clim3-ext:sink-column ((sink clim3:transcript))
  (if (null (open-line sink))
      0
      (column (open-line sink))))

(defmethod clim3-ext:sink-start-line-p ((sink clim3:transcript))
  (null (open-line sink)))

;;; The zones that were in the output can be used again.
(defmethod clim3-ext:clear-sink ((sink clim3:transcript))
  (dolist (child (clim3-ext:described-children sink))
    (release-output child))
  (setf (open-line sink) nil)
  (setf (2-3-tree:root sink) nil))

(defun clim3:clear-transcript (transcript)
  (clim3-ext:clear-sink transcript))

(defmethod clim3-ext:baseline ((zone clim3:transcript))
  (if (zerop (clim3:zone-count zone))
      0
      (clim3-ext:baseline (clim3:find-zone zone 0))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A paragraph is a sink as well.  It starts a new line by adding a
;;; newline.

(defmethod clim3-ext:append-text
    ((sink clim3:paragraph) string start end style color)
  (append-chars sink string start end style color))

(defmethod clim3-ext:append-zone ((sink clim3:paragraph) zone)
  (clim3-ext:check-unconnected (list zone))
  (append-child sink zone))

(defmethod clim3-ext:append-tab ((sink clim3:paragraph) position)
  (append-stop sink position))

(defmethod clim3-ext:end-line ((sink clim3:paragraph))
  (let ((last (find-if (lambda (item) (typep item 'run)) (items sink)
		       :from-end t)))
    (append-chars sink (string #\Newline) 0 1
		  (if (null last) (style sink) (style last))
                  (color (if (null last) sink last))
                  (line-layers (or last sink)))))

(defmethod clim3-ext:sink-column ((sink clim3:paragraph))
  (let ((column 0))
    (loop for item across (reverse (items sink))
	  do (etypecase item
	       (integer nil)
	       (clim3:zone (incf column (columns-of item)))
	       (run
		(let ((newline (position #\Newline (chars item) :from-end t)))
		  (unless (null newline)
		    (return (+ column (- (length (chars item)) newline 1))))
		  (incf column (length (chars item))))))
	  finally (return column))))

(defmethod clim3-ext:sink-start-line-p ((sink clim3:paragraph))
  (let ((items (items sink)))
    (or (zerop (length items))
	(let ((last (aref items (1- (length items)))))
	  (and (typep last 'run)
	       (char= (char (chars last) (1- (length (chars last))))
		      #\Newline))))))

(defmethod clim3-ext:clear-sink ((sink clim3:paragraph))
  (clear-row sink))

(defmethod clim3-ext:sink-defaults ((sink clim3:paragraph))
  (layered-defaults sink))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating a transcript.

(defmethod clim3-ext:slot-roles append ((zone clim3:transcript))
  '((%open-line :derived) (%line-format :derived)
    (%view-remainder :derived)))

(defmethod clim3-ext:take-over ((old clim3:transcript) new)
  (setf (open-line old) (clim3-ext:successor (open-line new))))
