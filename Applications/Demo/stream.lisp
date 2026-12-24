(cl:in-package #:clim3-demo-stream)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that shows one line of a response, which is typically an
;;; entire paragraph, cut so that it fits.

(defparameter *text-style* (clim3:text-style :free :sans :roman 13))

(defparameter *code-style* (clim3:text-style :free :fixed :roman 12))

(defparameter *code-background* (clim3:make-color 0.92 0.93 0.96))

(defparameter *left-margin* 16)

(defparameter *right-margin* 16)

(defparameter *cursor-width* 8)

;;; The text is never cut into lines narrower than this.
(defparameter *smallest-text-width* 60)

(defclass response-row (clim3:standard-zone clim3-ext:atomic-mixin)
  (;; One of :BLANK, :PARAGRAPH, :ITEM, :CODE, and :FENCE, which is the
   ;; first and the last line of a block of code.
   (%kind :initform :blank :accessor kind)
   (%text :initform "" :accessor text)
   ;; The lines, or NIL if they have to be computed again.
   (%lines :initform nil :accessor lines)
   (%lines-width :initform nil :accessor lines-width)
   (%cursor-p :initform t :accessor cursor-p))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 0)
		     :vsprawl (clim3-sprawl:sprawl 0 0 0)))

(defun row-style (row)
  (if (eq (kind row) :code) *code-style* *text-style*))

;;; The position of the text of ROW.
(defun text-position (row)
  (+ *left-margin* (ecase (kind row)
		     ((:blank :paragraph :fence) 0)
		     (:item 22)
		     (:code 10))))

(defun available-width (row width)
  (max *smallest-text-width*
       (- width (text-position row) *cursor-width* *right-margin*)))

(defmethod fit-row ((row response-row) width)
  (let ((available-width (available-width row width))
	(line-height (line-height clim3:*port* (row-style row))))
    (unless (and (not (null (lines row)))
		 (= available-width (lines-width row)))
      (setf (lines row) (wrap-lines clim3:*port* (row-style row) (text row)
				    available-width)
	    (lines-width row) available-width))
    (set-row-size row width
		  (ecase (kind row)
		    (:blank (floor line-height 2))
		    (:fence (floor line-height 3))
		    ((:paragraph :item :code)
		     (* line-height (length (lines row))))))))

;;; Change what ROW shows.  When characters are only added at the end,
;;; only the last line is laid out again.
(defun change-row (row kind text)
  (let ((position (mismatch (text row) text))
	(old-length (length (text row))))
    (setf (lines row)
	  (if (and (eq kind (kind row))
		   (not (null (lines row)))
		   (or (null position) (= position old-length)))
	      (extend-lines clim3:*port* (row-style row) (lines row)
			    (subseq text old-length) (lines-width row))
	      nil))
    (setf (kind row) kind
	  (text row) text)))

(defmethod clim3-ext:appearance ((row response-row))
  (list* (kind row) (cursor-p row) (lines row)))

(defun paint-cursor (row)
  (let* ((style (row-style row))
	 (lines (lines row))
	 (height (line-height clim3:*port* style)))
    (clim3:with-area ((+ (text-position row) 1
			 (clim3:text-width clim3:*port* style
					   (first (last lines))))
		      (+ 1 (* height (1- (length lines))))
		      *cursor-width*
		      (- height 4))
      (clim3:paint-opaque *accent*))))

(defmethod clim3-ext:paint ((row response-row))
  (let ((position (text-position row)))
    (when (member (kind row) '(:code :fence))
      (clim3:with-area (*left-margin* 0
			(- (clim3:width row) *left-margin* *right-margin*)
			(clim3:height row))
	(clim3:paint-opaque *code-background*)))
    (when (eq (kind row) :item)
      (clim3:with-area ((- position 13) 8 5 5)
	(clim3:paint-opaque *accent*)))
    (clim3:with-position (position 0)
      (paint-lines (lines row) (row-style row) *ink*))
    (when (cursor-p row)
      (paint-cursor row))))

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
      (change-row (row transcript) kind text)
      (refit-row (scroller transcript) (row transcript)))))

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
    ((%scroller :initform (make-instance 'follow-scroll) :reader follower)
     (%transcript :accessor transcript)
     ;; The response, and how much of it has been received.
     (%response :initform "" :accessor response)
     (%received-count :initform 0 :accessor received-count)
     ;; This many responses have been started.
     (%response-count :initform 0 :accessor response-count)
     ;; An index into *RATES*.
     (%rate-index :initform 4 :accessor rate-index)
     (%random-state :initform (sb-ext:seed-random-state 1)
		    :reader stream-random-state)
     ;; The thread that has chunks added, or NIL when nothing arrives.
     (%producer :initform nil :accessor producer))
  :title "Stream"
  :group :live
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
	       ((#\-) (change-speed -1))))

(defun rate (demo)
  (elt *rates* (rate-index demo)))

(defun show-rate (demo)
  (show-message (format nil "~d chunks per second" (rate demo))))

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
  (show-message (format nil "~a after ~d of ~d characters." message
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
	(random-state (sb-ext:seed-random-state (response-count demo))))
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
