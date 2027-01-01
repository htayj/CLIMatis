(cl:in-package #:clim3-demo-stream)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that shows one line of a response, which is typically an
;;; entire paragraph.

(defparameter *left-margin* 16)

(defparameter *right-margin* 16)

(defparameter *cursor-width* 8)

(defparameter *smallest-text-width* 60)

(defclass response-row (clim3:wrap)
  (;; One of :BLANK, :PARAGRAPH, :ITEM, :CODE, and :FENCE, which is the
   ;; first and the last line of a block of code.
   (%kind :initform :blank :accessor kind)
   (%text :initform "" :accessor text)
   ;; The zone that shows the text, or NIL if the row does not have any.
   (%paragraph :initform nil :accessor paragraph)
   (%cursor-p :initform t :accessor cursor-p)))

;;; What a row shows is given to CHANGE-ROW, and not to MAKE-INSTANCE.
(defmethod clim3-ext:slot-roles append ((row response-row))
  '((%kind :description) (%text :description) (%paragraph :description)
    (%cursor-p :description)))

(defun row-role (row)
  (if (member (kind row) '(:code :fence)) 'clim3:fixed-pitch 'clim3:ordinary-text))

(defun row-rendition (row)
  (clim3-ext:effective-rendition (row-role row)))

;;; The position of the text of ROW.
(defun text-position (row)
  (+ *left-margin* (ecase (kind row)
		     ((:blank :paragraph :fence) 0)
		     (:item 22)
		     (:code 10))))

;;; The distance between the tops of two lines of text.
(defun line-height (row)
  (let ((style (clim3:rendition-text-style (row-rendition row))))
    (+ (clim3:text-style-ascent clim3:*port* style)
       (clim3:text-style-descent clim3:*port* style)
       3)))

;;; Make new contents for ROW.  Nothing in the old ones remains marked.
(defun fill-row (row)
  (unless (null (paragraph row))
    (clim3-ext:clear-sink (paragraph row)))
  (flet ((show-nothing (height)
	   (setf (paragraph row) nil)
	   (setf (clim3:children row) (clim3:vbrick height))))
    (ecase (kind row)
      (:blank (show-nothing (floor (line-height row) 2)))
      (:fence (show-nothing (floor (line-height row) 3)))
      ((:paragraph :item :code)
       (setf (paragraph row)
	     (clim3:paragraph (text row) :rendition (row-role row) :line-spacing 2))
       (setf (clim3:children row)
	     (clim3:hbox*
	      (clim3:hbrick (text-position row))
	      (clim3:hframe *smallest-text-width* *smallest-text-width* nil
			    (paragraph row))
	      (clim3:hbrick (+ *cursor-width* *right-margin*))))))))

(defmethod initialize-instance :after ((row response-row) &key)
  (fill-row row))

;;; Paragraphs remeasure themselves. Only the spacers have a saved height.
(defmethod clim3-ext:refresh-rendition :after ((row response-row))
  (unless (paragraph row) (fill-row row)))

;;; The user can mark the text of a row.  A row without any is an empty line.
(defmethod clim3-ext:output-content ((row response-row))
  (paragraph row))

(defmethod clim3-ext:zone-copy-text ((row response-row))
  "")

;;; Change what ROW shows.  Typically, some characters have been added at
;;; the end.
(defun change-row (row kind text)
  (let* ((old-length (length (text row)))
	 (extended-p (and (eq kind (kind row))
			  (not (null (paragraph row)))
			  (eql old-length
			       (or (mismatch (text row) text) old-length)))))
    (setf (kind row) kind
	  (text row) text)
    (if extended-p
	(write-string text (clim3:make-text-output-stream (paragraph row)) :start old-length)
	(fill-row row))))

(defmethod clim3-ext:appearance ((row response-row))
  (let* ((value (row-rendition row))
	 (paper (clim3:rendition-background-ink value)))
    (list (kind row) (cursor-p row)
	  (clim3-color:ink-appearance (clim3:rendition-foreground-ink value))
	  (when paper (clim3-color:ink-appearance paper)))))

(defun paint-cursor (row)
  (multiple-value-bind (hpos vpos height)
      (if (null (paragraph row))
	  (values 0 0 (line-height row))
	  (clim3-ext:paragraph-index-position
	   (paragraph row) (length (text row))))
    (clim3:with-area ((+ (text-position row) 1 hpos) (+ 1 vpos)
		      *cursor-width* (- height 4))
      (clim3:paint-rectangle (clim3:rendition-foreground-ink (row-rendition row))))))

(defmethod clim3-ext:paint ((row response-row))
  (when (member (kind row) '(:code :fence))
    (let ((paper (clim3:rendition-background-ink (row-rendition row))))
      (when paper
	(clim3:with-area (*left-margin* 0
			  (- (clim3:width row) *left-margin* *right-margin*)
			  (clim3:height row))
	  (clim3:paint-rectangle paper)))))
  (when (eq (kind row) :item)
    (clim3:with-area ((- (text-position row) 13) 8 5 5)
      (clim3:paint-rectangle (clim3:rendition-foreground-ink (row-rendition row)))))
  (call-next-method)
  (when (cursor-p row)
    (paint-cursor row)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A transcript adds what it receives to the rows of a scroll zone.

(defclass transcript ()
  ((%scroller :initarg :scroller :reader scroller)
   ;; The characters of the last line as they were received.
   (%source :initform "" :accessor source)
   (%code-p :initform nil :accessor code-p)
   ;; The row that shows the last line.
   (%row :accessor row)))

(defun start-row (transcript)
  (setf (source transcript) ""
	(row transcript) (make-instance 'response-row))
  (when (code-p transcript)
    (change-row (row transcript) :code ""))
  (append-row (scroller transcript) (row transcript)))

(defmethod initialize-instance :after ((transcript transcript) &key)
  (start-row transcript))

(defparameter *fence* "```")

(defun prefix-p (prefix string)
  (let ((mismatch (mismatch prefix string)))
    (or (null mismatch) (= mismatch (length prefix)))))

;;; Return the kind of row that a line needs, and the text to show.  The
;;; line can be incomplete.
(defun classify-line (source code-p)
  (cond ((and (string/= source "")
	      (or (prefix-p source *fence*) (prefix-p *fence* source)))
	 (values :fence ""))
	(code-p
	 (values :code source))
	((string= source "")
	 (values :blank ""))
	((or (string= source "-") (prefix-p "- " source))
	 (values :item (subseq source (min 2 (length source)))))
	(t
	 (values :paragraph source))))

(defun receive-characters (transcript string)
  (unless (string= string "")
    (setf (source transcript)
	  (concatenate 'string (source transcript) string))
    (multiple-value-bind (kind text)
	(classify-line (source transcript) (code-p transcript))
      (change-row (row transcript) kind text))))

(defun hide-cursor (transcript)
  (setf (cursor-p (row transcript)) nil))

(defun finish-line (transcript)
  (when (prefix-p *fence* (source transcript))
    (setf (code-p transcript) (not (code-p transcript))))
  (hide-cursor transcript)
  (start-row transcript))

;;; Add STRING, which can start and end anywhere, to TRANSCRIPT.
(defun receive (transcript string)
  (loop with start = 0
	for end = (position #\Newline string :start start)
	do (receive-characters transcript (subseq string start end))
	until (null end)
	do (finish-line transcript)
	   (setf start (1+ end))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

;;; The numbers of chunks per second to choose from.
(defparameter *rates* #(2 5 10 20 40 80 160 320))

(define-demo stream
    ((%scroller :initform (make-instance 'follow-scroll
			    :children (selectable-rows))
		:reader follower)
     (%transcript :accessor transcript)
     ;; The response, and how much of it has been received.
     (%response :initform "" :accessor response)
     (%received-count :initform 0 :accessor received-count)
     ;; This many responses have been started.
     (%response-count :initform 0 :accessor response-count)
     ;; An index into *RATES*.
     (%rate-index :initform 4 :accessor rate-index)
     (%random-state :initform (clim3-runtime:seed-random-state 1)
		    :reader stream-random-state)
     ;; The thread that has chunks added, or NIL when nothing arrives.
     (%producer :initform nil :accessor producer))
  :title "Stream"
  :group :live
  :page-width 1000
  :documentation "A text that arrives in small pieces."
  :commands (start-response stop-response change-speed
	     view-lines view-pages view-oldest jump-to-bottom)
  :keystrokes (((:up) (view-lines -1))
	       ((:down) (view-lines 1))
	       ((:page-up) (view-pages -1))
	       ((:page-down) (view-pages 1))
	       ((:home) view-oldest)
	       ((:end) jump-to-bottom)
	       ((#\s) start-response)
	       ((#\x) stop-response)
	       ((#\+) (change-speed 1))
	       ((#\=) (change-speed 1))
	       ((#\-) (change-speed -1))))

(defun rate (demo)
  (elt *rates* (rate-index demo)))

(defun show-rate (demo)
  (show-state (format nil "A text that arrives in small pieces, ~d per second."
		      (rate demo))))

;;; Forget the previous response, and prepare for receiving a new one.
(defun prepare-response (demo)
  (remove-all-rows (follower demo))
  (setf (transcript demo)
	(make-instance 'transcript :scroller (follower demo)))
  (setf (response demo) (make-response (stream-random-state demo))
	(received-count demo) 0)
  (incf (response-count demo)))

(defmethod stop-activity ((demo stream))
  (unless (null (producer demo))
    (stop-producer (producer demo))
    (setf (producer demo) nil)))

(defun end-response (demo message)
  (stop-activity demo)
  (hide-cursor (transcript demo))
  (show-state (format nil "~a after ~d of ~d characters." message
			(received-count demo) (length (response demo)))))

(defun receive-chunk (demo)
  (let* ((start (received-count demo))
	 (end (min (length (response demo))
		   (+ start 1 (random 9 (stream-random-state demo))))))
    (receive (transcript demo) (subseq (response demo) start end))
    (setf (received-count demo) end)
    (when (= end (length (response demo)))
      (end-response demo "Finished"))))

;;; Chunks tend to arrive in bursts with a longer delay in between.
(defun chunk-delay (rate random-state)
  (/ (if (zerop (random 8 random-state))
	 (random 9.0 random-state)
	 (random 1.0 random-state))
     rate))

(defun run-producer (demo)
  (stop-activity demo)
  (let ((rate (rate demo))
	(random-state (clim3-runtime:seed-random-state (response-count demo))))
    (setf (producer demo)
	  (start-producer (lambda () (chunk-delay rate random-state))
			  (lambda () (receive-chunk demo))))
    (show-rate demo)))

(defmethod start-activity ((demo stream))
  (run-producer demo))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command start-response ()
  (let ((demo (current-demo)))
    (stop-activity demo)
    (prepare-response demo)
    (run-producer demo)))

(clim3:define-command stop-response ()
  (let ((demo (current-demo)))
    (unless (null (producer demo))
      (end-response demo "Stopped"))))

(clim3:define-command change-speed ((steps integer))
  (let ((demo (current-demo)))
    (setf (rate-index demo)
	  (max 0 (min (1- (length *rates*)) (+ (rate-index demo) steps))))
    (if (null (producer demo))
	(show-rate demo)
	(run-producer demo))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo stream))
  (prepare-response demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Start" 'start-response)
	     (command-button "Stop" 'stop-response)
	     (command-button "Slower" '(change-speed -1))
	     (command-button "Faster" '(change-speed 1)))
    (clim3:vbrick 12)
    (follow-zone (follower demo) "line"))))

(defmethod action-useful-p ((demo stream) action)
  (cond ((and (consp action) (eq (first action) 'change-speed))
	 (< -1 (+ (rate-index demo) (second action)) (length *rates*)))
	((eq action 'stop-response)
	 (not (null (producer demo))))
	(t t)))
