(cl:in-package #:clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Asking Fontconfig.
;;;
;;; The programs of Fontconfig are used, so that CLIM3 also works without
;;; it.  They usually answer in some hundredths of a second, but when
;;; Fontconfig has to read all font files again, it can take much longer.
;;; Therefore a program runs in a thread of its own.  Who needs the answer
;;; either waits until it is there, or only for a moment.  In the latter
;;; case, *LATE-ANSWER-FUNCTIONS* are called when it is there.
;;;
;;; The same question is not asked twice, not even if there was no answer.

;;; The number of seconds that a display waits, for all questions together.
(defparameter *short-wait* 1)

;;; The number of seconds after which a program is killed.
(defparameter *long-wait* 60)

;;; The programs do not write more octets than this.  One font takes about
;;; 1500 of them.
(defparameter *maximum-answer* (expt 2 24))

(defstruct (question (:copier nil) (:constructor %make-question))
  ;; The name of the program and its arguments.
  (command '())
  (start (get-internal-real-time))
  (limit *long-wait*)
  ;; For PROCESS, CANCELLED-P, DONE-P and AWAITED-P.
  (lock (bt:make-lock "question"))
  (process nil)
  (cancelled-p nil)
  (done-p nil)
  ;; Woken when DONE-P is true.
  (done (clim3-runtime:make-waiting-place "question"))
  ;; True if somebody has gone on without the answer.
  (awaited-p nil)
  ;; The lines that the program has written, or the empty list if there is no
  ;; such program or something else is wrong.
  (lines '())
  (thread nil))

;;; Keys are lists of the name of a program and its arguments.
(defvar *questions* (make-hash-table :test #'equal))

(defvar *questions-lock* (bt:make-lock "questions"))

;;; Functions without parameters.  They are called in an arbitrary thread
;;; when there is an answer that somebody has not waited for.
(defvar *late-answer-functions* '())

(defun internal-seconds (seconds)
  (round (* seconds internal-time-units-per-second)))

(defun seconds-until (time)
  (max 0 (/ (- time (get-internal-real-time)) internal-time-units-per-second)))

(defun continuation-octet-p (octet)
  (<= #x80 octet #xbf))

(defun next-utf-8-char (octets index end)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
	   (type fixnum index end))
  (let ((b0 (aref octets index)))
    (cond ((< b0 #x80)
	   (values (code-char b0) (1+ index)))
	  ((< b0 #xc2)
	   (values #\? (1+ index)))
	  ((< b0 #xe0)
	   (if (and (< (1+ index) end)
		    (continuation-octet-p (aref octets (1+ index))))
	       (values (code-char (logior (ash (logand b0 #x1f) 6)
					  (logand (aref octets (1+ index)) #x3f)))
		       (+ index 2))
	       (values #\? (1+ index))))
	  ((< b0 #xf0)
	   (if (and (< (1+ index) end)
		    (let ((b1 (aref octets (1+ index))))
		      (cond ((= b0 #xe0) (<= #xa0 b1 #xbf))
			    ((= b0 #xed) (<= #x80 b1 #x9f))
			    (t (continuation-octet-p b1)))))
	       (if (and (< (+ index 2) end)
			(continuation-octet-p (aref octets (+ index 2))))
		   (values (code-char
			    (logior (ash (logand b0 #x0f) 12)
				    (ash (logand (aref octets (1+ index)) #x3f) 6)
				    (logand (aref octets (+ index 2)) #x3f)))
			   (+ index 3))
		   (values #\? (+ index 2)))
	       (values #\? (1+ index))))
	  ((<= b0 #xf4)
	   (if (and (< (1+ index) end)
		    (let ((b1 (aref octets (1+ index))))
		      (cond ((= b0 #xf0) (<= #x90 b1 #xbf))
			    ((= b0 #xf4) (<= #x80 b1 #x8f))
			    (t (continuation-octet-p b1)))))
	       (if (and (< (+ index 2) end)
			(continuation-octet-p (aref octets (+ index 2))))
		   (if (and (< (+ index 3) end)
			    (continuation-octet-p (aref octets (+ index 3))))
		       (values (code-char
				(logior (ash (logand b0 #x07) 18)
					(ash (logand (aref octets (1+ index)) #x3f) 12)
					(ash (logand (aref octets (+ index 2)) #x3f) 6)
					(logand (aref octets (+ index 3)) #x3f)))
			       (+ index 4))
		       (values #\? (+ index 3)))
		   (values #\? (+ index 2)))
	       (values #\? (1+ index))))
	  (t
	   (values #\? (1+ index))))))

(defun decode-utf-8 (octets)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((end (length octets))
	(count 0))
    (declare (type fixnum end count))
    (loop with index of-type fixnum = 0
	  while (< index end)
	  do (setf index (nth-value 1 (next-utf-8-char octets index end)))
	     (incf count))
    (let ((result (make-string count)))
      (loop with index of-type fixnum = 0
	    for position of-type fixnum below count
	    do (multiple-value-bind (char next)
		   (next-utf-8-char octets index end)
		 (setf (schar result position) char
		       index next)))
      result)))

(defun join-buffers (buffers total)
  (let ((octets (make-array total :element-type '(unsigned-byte 8)))
	(position 0))
    (dolist (buffer buffers octets)
      (replace octets buffer :start1 position)
      (incf position (length buffer)))))

;;; Return everything that can be read from STREAM before END, as a string.
;;; Decode it at the end, because a character of a string takes four octets.
(defun read-answer (stream end)
  (loop with total = 0
	for left = (seconds-until end)
	for buffer = (make-array 65536 :element-type '(unsigned-byte 8))
	for count = (if (plusp left)
			(clim3-runtime:read-octets buffer stream left)
			(error "There was no answer in time."))
	collect (subseq buffer 0 count) into buffers
	do (when (> (incf total count) *maximum-answer*)
	     (error "The answer is too long."))
	until (< count (length buffer))
	finally (return (decode-utf-8 (join-buffers buffers total)))))

(defun end-process (process)
  (clim3-runtime:end-program process))

(defun read-lines (question)
  (let ((process nil))
    (unwind-protect
	 (progn
	   (clim3-runtime:without-leaving
	     (bt:with-lock-held ((question-lock question))
	       (when (question-cancelled-p question)
		 (return-from read-lines '()))
	       (setf process
		     (clim3-runtime:start-program
		      (first (question-command question))
		      (rest (question-command question)))
		     (question-process question) process)))
	   (let ((answer (read-answer (clim3-runtime:program-output process)
				      (+ (question-start question)
					 (internal-seconds
					  (question-limit question))))))
	     (if (bt:with-lock-held ((question-lock question))
		   (question-cancelled-p question))
		 '()
		 (remove "" (uiop:split-string answer :separator '(#\Newline))
			 :test #'string=))))
      (clim3-runtime:without-deadline
	(unless (null process)
	  (bt:with-lock-held ((question-lock question))
	    (setf (question-process question) nil))
	  (end-process process))))))

(defun note-done (question)
  (let ((awaited-p (bt:with-lock-held ((question-lock question))
		     (setf (question-done-p question) t)
		     (clim3-runtime:wake-all (question-done question))
		     (and (not (question-cancelled-p question))
			  (question-awaited-p question)))))
    (when awaited-p
      (mapc #'funcall *late-answer-functions*))))

(defun find-answer (question)
  (setf (question-lines question)
	(if (bt:with-lock-held ((question-lock question))
	      (question-cancelled-p question))
	    '()
	    (handler-case (read-lines question)
	      (serious-condition () '()))))
  (note-done question))

(defun ensure-question (command)
  (bt:with-lock-held (*questions-lock*)
    (or (gethash command *questions*)
	(clim3-runtime:without-leaving
	  (let ((question (%make-question :command command)))
	    (setf (question-thread question)
		  (bt:make-thread (lambda () (find-answer question))
				  :name "Fontconfig")
		  (gethash command *questions*) question))))))

(defun all-questions ()
  (bt:with-lock-held (*questions-lock*)
    (loop for question being the hash-values of *questions*
	  collect question)))

;;; Return true if the answer is there after SECONDS at the latest.
(defun wait-for-answer (question seconds)
  (let ((end (+ (get-internal-real-time) (internal-seconds seconds))))
    (bt:with-lock-held ((question-lock question))
      (loop until (question-done-p question)
	    for left = (seconds-until end)
	    while (plusp left)
	    do (clim3-runtime:wait-with-lock
		(question-done question) (question-lock question) left))
      (question-done-p question))))

;;; The time that is left before a display must go on.  All questions
;;; without an answer share it.
(defun short-wait ()
  (seconds-until
   (+ (reduce #'min (remove-if #'question-done-p (all-questions))
	      :key #'question-start
	      :initial-value (get-internal-real-time))
      (internal-seconds *short-wait*))))

;;; A program is killed when it takes too long, and this is a bit more.
(defun long-wait (question)
  (+ 5 (seconds-until (+ (question-start question)
			 (internal-seconds (question-limit question))))))

;;; Return the lines that a program writes.  If PATIENT-P is false and there is
;;; no answer yet, the second value is true.
(defun ask-fontconfig (command patient-p)
  (let ((question (ensure-question command)))
    (cond ((or (question-done-p question)
	       (wait-for-answer question (if patient-p
					     (long-wait question)
					     (short-wait))))
	   (values (question-lines question) nil))
	  (patient-p
	   (values '() nil))
	  ((bt:with-lock-held ((question-lock question))
	     (or (question-done-p question)
		 (progn (setf (question-awaited-p question) t)
			nil)))
	   (values (question-lines question) nil))
	  (t
	   (values '() t)))))

(defun awaited-questions ()
  (remove-if-not #'question-awaited-p (all-questions)))

;;; Return true if there is an answer that somebody has gone on without.
(defun late-answer-p ()
  (some #'question-done-p (awaited-questions)))

(defun take-late-answers ()
  (let ((questions (remove-if-not #'question-done-p (awaited-questions))))
    (dolist (question questions)
      (setf (question-awaited-p question) nil))
    questions))

;;; Wait until there are no more late answers.  Return true if there was one.
(defun wait-for-late-answers ()
  (let ((questions (awaited-questions)))
    (dolist (question questions)
      (wait-for-answer question (long-wait question)))
    (not (null questions))))

;;; Forget all questions, and end the programs that are still running.
(defun forget-questions ()
  (let ((questions (bt:with-lock-held (*questions-lock*)
		     (prog1 (loop for question being the hash-values of *questions*
				  collect question)
		       (clrhash *questions*)))))
    (dolist (question questions)
      (bt:with-lock-held ((question-lock question))
	(setf (question-cancelled-p question) t)
	(let ((process (question-process question)))
	  (unless (null process)
	    (clim3-runtime:kill-program process)))))
    (dolist (question questions)
      (let ((thread (question-thread question)))
	(unless (null thread)
	  (bt:join-thread thread)
	  ;; On Clozure CL JOIN-PROCESS returns just before the thread is
	  ;; exhausted and removed from ALL-PROCESSES.
	  (loop while (bt:thread-alive-p thread)
		do (bt:thread-yield)))))))

;;; An image can only be saved when there are no other threads, and no
;;; program may outlive Lisp.
(clim3-runtime:on-save 'forget-questions)
(clim3-runtime:on-exit 'forget-questions)
