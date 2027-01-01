(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TEXT-OUTPUT-STREAM.
;;;
;;; The cursor of the stream is always at the end of the output.

(defclass text-output-stream (trivial-gray-streams:fundamental-character-output-stream)
  ((%sink :initarg :sink :accessor sink)
   (%layers :initarg :layers :accessor layers)
   (%line-format :initform nil :accessor line-format)))

;;; Return a stream that sends its output to SINK, which is typically a
;;; transcript.
(defun clim3:make-text-output-stream (sink &key style color rendition)
  (multiple-value-bind (default-style default-color defaults) (clim3-ext:sink-defaults sink)
    (let ((layers (extend-layers (case defaults
                            (:ordinary nil)
                            ((nil) (local-layers nil default-style default-color))
                            (t defaults))
                          (local-layers rendition style color))))
      (resolve-layers layers)
      (make-instance 'text-output-stream :sink sink :layers layers))))

(defmethod style ((stream text-output-stream))
  (clim3:rendition-text-style (resolve-layers (layers stream))))

(defmethod color ((stream text-output-stream))
  (clim3:rendition-foreground-ink (resolve-layers (layers stream))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Gray stream methods.

(defparameter *tab-width* 8)

;;; Several streams can write to the same sink, so this is called each time
;;; that something is written.
(defun prepared-sink (stream)
  (let ((sink (sink stream))
	(format (line-format stream)))
    (unless (eq (clim3-ext:sink-line-format sink) format)
      (setf (clim3-ext:sink-line-format sink) format))
    sink))

(defun write-part (stream string start end)
  (when (< start end)
    (let* ((*writing-layers* (layers stream))
           (value (resolve-layers *writing-layers*)))
      (clim3-ext:append-text (prepared-sink stream) string start end
                             (clim3:rendition-text-style value)
                             (clim3:rendition-foreground-ink value)))))

(defun write-spaces (stream count)
  (write-part stream (make-string count :initial-element #\Space) 0 count))

(defun write-newline (stream)
  (let ((*writing-layers* (layers stream)))
    (clim3-ext:end-line (prepared-sink stream))))

(defun control-character-p (char)
  (member char '(#\Newline #\Tab #\Return)))

;;; A return character is ignored, so that a line can end with a return
;;; and a newline.
(defun write-control-character (stream char)
  (ecase char
    (#\Newline (write-newline stream))
    (#\Tab
     (write-spaces stream
		   (- *tab-width*
		      (mod (clim3-ext:sink-column (sink stream))
			   *tab-width*))))
    (#\Return
     nil)))

(defmethod trivial-gray-streams:stream-write-string
    ((stream text-output-stream) string &optional (start 0) end)
  (loop with end = (or end (length string))
	for control = (position-if #'control-character-p string
				   :start start :end end)
	do (write-part stream string start (or control end))
	until (null control)
	do (write-control-character stream (char string control))
	   (setf start (1+ control)))
  string)

(defmethod trivial-gray-streams:stream-write-char ((stream text-output-stream) char)
  (if (control-character-p char)
      (write-control-character stream char)
      (write-part stream (string char) 0 1))
  char)

(defmethod trivial-gray-streams:stream-line-column ((stream text-output-stream))
  (clim3-ext:sink-column (sink stream)))

(defmethod trivial-gray-streams:stream-start-line-p ((stream text-output-stream))
  (clim3-ext:sink-start-line-p (sink stream)))

(defmethod trivial-gray-streams:stream-terpri ((stream text-output-stream))
  (write-newline stream)
  nil)

(defmethod trivial-gray-streams:stream-fresh-line ((stream text-output-stream))
  (if (trivial-gray-streams:stream-start-line-p stream)
      nil
      (progn (write-newline stream)
	     t)))

(defmethod trivial-gray-streams:stream-advance-to-column
    ((stream text-output-stream) column)
  (let ((count (- column (trivial-gray-streams:stream-line-column stream))))
    (when (plusp count)
      (write-spaces stream count)))
  t)

;;; What is written next on this line starts at least POSITION units to the
;;; right of the left margin.  This also works before the text can be
;;; measured, and in a proportional font.
(defun clim3:tab-to (stream position)
  (check-type position distance)
  (clim3-ext:append-tab (prepared-sink stream) position)
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macros WITH-TEXT-STYLE and WITH-TEXT-COLOR.

(defun call-with-layers (stream added thunk)
  (let* ((saved (layers stream)) (new (extend-layers saved added)))
    (resolve-layers new)
    (setf (layers stream) new)
    (unwind-protect (funcall thunk)
      (setf (layers stream) saved))))

(defmacro clim3:with-rendition ((stream designator) &body body)
  `(call-with-layers ,stream (local-layers ,designator nil nil) (lambda () ,@body)))

(defun clim3-ext:call-with-text-style (stream style thunk)
  (call-with-layers stream (local-layers nil style nil) thunk))

;;; Execute BODY.  The components of STYLE replace those of the text
;;; style of STREAM for the output of BODY.
(defmacro clim3:with-text-style ((stream style) &body body)
  `(clim3-ext:call-with-text-style ,stream ,style (lambda () ,@body)))

(defun clim3-ext:call-with-text-color (stream color thunk)
  (call-with-layers stream (local-layers nil nil color) thunk))

(defmacro clim3:with-text-color ((stream color) &body body)
  `(clim3-ext:call-with-text-color ,stream ,color (lambda () ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macros WITH-MARGINS and WITH-FILLED-OUTPUT.

(defun call-with-line-format (stream new-format thunk)
  (let ((format (line-format stream)))
    (setf (line-format stream) new-format)
    (unwind-protect (funcall thunk)
      (setf (line-format stream) format))))

(defun clim3-ext:call-with-margins (stream left right thunk)
  (check-type left distance)
  (check-type right distance)
  (let* ((format (line-format stream))
	 (width (wrap-width format)))
    (call-with-line-format
     stream
     (clim3-ext:make-line-format
      :left (+ (left-margin format) left)
      :right (+ (right-margin format) right)
      :wrap (wrapping-format-p format)
      :width (if (null width) nil (max 0 (- width left right))))
     thunk)))

;;; Execute BODY.  The lines that its output starts have margins of LEFT and
;;; RIGHT units in addition to those that there are already.  A width that
;;; the output fills includes the margins that are added to it.
(defmacro clim3:with-margins
    ((stream &key (left 0) (right 0)) &body body)
  `(clim3-ext:call-with-margins
    ,stream ,left ,right (lambda () ,@body)))

(defun clim3-ext:call-with-filled-output (stream width thunk)
  (let ((format (line-format stream)))
    (call-with-line-format
     stream
     (clim3-ext:make-line-format :left (left-margin format)
				 :right (right-margin format)
				 :wrap t :width width)
     thunk)))

;;; Execute BODY.  The lines that its output starts are broken between words,
;;; also if the sink does not do that.  They are not wider than WIDTH.  If
;;; that is NIL, then they fill the space between the margins of a sink that
;;; wraps, and of one that is *FILL-WIDTH* units wide otherwise.
(defmacro clim3:with-filled-output ((stream &key width) &body body)
  `(clim3-ext:call-with-filled-output ,stream ,width (lambda () ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Macros WITH-OUTPUT-TO-ZONE and WITH-OUTPUT-AS-ZONE.

;;; Call THUNK, and send what it writes to STREAM to NEW-SINK, at first
;;; without margins.
(defun call-with-sink (stream new-sink thunk)
  (let ((sink (sink stream))
	(format (line-format stream)))
    (setf (sink stream) new-sink
	  (line-format stream) nil)
    (unwind-protect (funcall thunk)
      (setf (sink stream) sink
	    (line-format stream) format))))

;;; Call THUNK, and return the zone that a new collector makes of what it
;;; writes to STREAM.
(defun collect-output (stream thunk &rest initargs)
  (let ((collector (apply #'make-instance 'collector
                          :layers (layers stream) :style (style stream) :color (color stream)
			  initargs)))
    (call-with-sink stream collector thunk)
    (collected-zone collector)))

;;; Call THUNK, and return a new zone that shows what it writes to STREAM.
;;; It is a line, or a paragraph if WRAP is true, unless the output
;;; contains a newline or a block.  Then it is a transcript.
(defun clim3-ext:call-with-output-to-zone (stream thunk &key wrap)
  (collect-output stream thunk :wrap-p wrap))

;;; Execute BODY, and return a new zone that shows what it writes to
;;; STREAM.
(defmacro clim3:with-output-to-zone ((stream &key wrap) &body body)
  `(clim3-ext:call-with-output-to-zone
    ,stream (lambda () ,@body) :wrap ,wrap))

(defun insert-zone-at-cursor (stream zone &key block)
  (if block
      (clim3-ext:append-block (prepared-sink stream) zone)
      (clim3-ext:append-zone (prepared-sink stream) zone))
  zone)

;;; Call THUNK, and collect what it writes to STREAM in a new
;;; transcript instead of in the sink of the stream.  Then call
;;; MAKE-ZONE with the transcript, and insert the zone that it returns
;;; at the cursor, or as a line of its own if BLOCK is true.  Nothing is
;;; inserted if control is transferred out of this function.
(defun clim3-ext:call-with-output-as-zone
    (stream thunk make-zone &key block)
  (let ((transcript (layered-transcript (layers stream) nil)))
    (call-with-sink stream transcript thunk)
    (insert-zone-at-cursor stream (funcall make-zone transcript)
			   :block block)))

;;; Nobody else can use ZONE yet, or it would show the contents elsewhere.
(defun add-contents (zone contents)
  (clim3-ext:check-unconnected (list zone))
  (setf (clim3:children zone)
	(if (typep zone 'clim3-ext:at-most-one-child-mixin)
	    contents
	    (append (clim3:children zone) (list contents))))
  zone)

;;; Insert ZONE at the cursor of STREAM, on the baseline of the text.
;;; If BLOCK is true, then ZONE becomes a line of its own instead, which is
;;; as wide as the transcript.  If there is a BODY, then the output of the
;;; body becomes the only child of ZONE, or the last one if ZONE can have
;;; several.  Return ZONE.
(defmacro clim3:with-output-as-zone ((stream zone &key block) &body body)
  (if (null body)
      `(insert-zone-at-cursor ,stream ,zone :block ,block)
      (let ((zone-variable (gensym)))
	`(let ((,zone-variable ,zone))
	   (clim3-ext:call-with-output-as-zone
	    ,stream
	    (lambda () ,@body)
	    (lambda (contents) (add-contents ,zone-variable contents))
	    :block ,block)))))
