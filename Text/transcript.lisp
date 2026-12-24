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

;;; Remove all of the output.
(defgeneric clim3-ext:clear-sink (sink))

;;; Return the number of characters and zones since the last newline.
(defgeneric clim3-ext:sink-column (sink))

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
;;; the transcript.  Otherwise, lines are not broken.

(defclass clim3:transcript (clim3:vtree)
  ((%style :initarg :style :reader style)
   (%color :initarg :color :reader color)
   (%wrap-p :initarg :wrap-p :initform nil :reader wrap-p)
   ;; The last line, or NIL if subsequent output starts a new one.
   (%open-line :initform nil :accessor open-line)))

(defun clim3:transcript (&key style color wrap)
  (make-instance 'clim3:transcript
    :wrap-p wrap
    :style (if (null style)
	       clim3:*default-text-style*
	       (clim3:merge-text-styles style))
    :color (or color *default-color*)))

(defmethod clim3-ext:sink-defaults ((sink clim3:transcript))
  (values (style sink) (color sink)))

(defun add-line (transcript)
  (let ((line (make-instance (if (wrap-p transcript) 'clim3:paragraph 'line)
		:style (style transcript))))
    (clim3:insert-zone transcript line (clim3:zone-count transcript))
    line))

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

(defmethod clim3-ext:end-line ((sink clim3:transcript))
  (when (null (open-line sink))
    (add-line sink))
  (setf (open-line sink) nil))

(defmethod clim3-ext:sink-column ((sink clim3:transcript))
  (if (null (open-line sink))
      0
      (column (open-line sink))))

;;; The zones that were in the output can be used again.
(defmethod clim3-ext:clear-sink ((sink clim3:transcript))
  (dotimes (i (clim3:zone-count sink))
    (clim3-ext:map-over-children
     (lambda (zone) (setf (clim3-ext:parent zone) nil))
     (clim3:find-zone sink i)))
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

(defmethod clim3-ext:end-line ((sink clim3:paragraph))
  (let ((last (find-if (lambda (item) (typep item 'run)) (items sink)
		       :from-end t)))
    (append-chars sink (string #\Newline) 0 1
		  (if (null last) (style sink) (style last))
		  (color (if (null last) sink last)))))

(defmethod clim3-ext:sink-column ((sink clim3:paragraph))
  (let ((column 0))
    (loop for item across (reverse (items sink))
	  do (if (clim3:zone-p item)
		 (incf column)
		 (let ((newline (position #\Newline (chars item) :from-end t)))
		   (unless (null newline)
		     (return (+ column (- (length (chars item)) newline 1))))
		   (incf column (length (chars item)))))
	  finally (return column))))

(defmethod clim3-ext:clear-sink ((sink clim3:paragraph))
  (clim3-ext:map-over-children
   (lambda (zone) (setf (clim3-ext:parent zone) nil))
   sink)
  (setf (fill-pointer (items sink)) 0)
  (setf (column sink) 0)
  (note-row-changed sink))

(defmethod clim3-ext:sink-defaults ((sink clim3:paragraph))
  (values (style sink) (color sink)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating a transcript.

(defmethod clim3-ext:slot-roles append ((zone clim3:transcript))
  '((%open-line :derived)))

(defmethod clim3-ext:take-over ((old clim3:transcript) new)
  (setf (open-line old) (clim3-ext:successor (open-line new))))
