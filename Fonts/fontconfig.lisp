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
  ;; For STARTING-P, PROCESS, CANCELLED-P, DONE-P and AWAITED-P.
  (lock (bt:make-lock "question"))
  (starting-p nil)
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
(defvar *questions-closed-p* nil)

;;; Functions without parameters.  They are called in an arbitrary thread
;;; when there is an answer that somebody has not waited for.
(defvar *late-answer-functions* '())

(defun internal-seconds (seconds)
  (round (* seconds internal-time-units-per-second)))

(defun seconds-until (time)
  (max 0 (/ (- time (get-internal-real-time)) internal-time-units-per-second)))

(defun decode-utf-8 (octets)
  (babel:octets-to-string octets :encoding :utf-8 :errorp nil))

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
    (clim3-runtime:without-leaving
      (unwind-protect
	   (progn
	     (bt:with-lock-held ((question-lock question))
	       (when (question-cancelled-p question)
		 (return-from read-lines '()))
	       (setf (question-starting-p question) t))
	     ;; A display that asks for the answer must not wait for startup.
	     (setf process (clim3-runtime:start-program
			    (first (question-command question))
			    (rest (question-command question))))
	     (bt:with-lock-held ((question-lock question))
	       (when (question-cancelled-p question)
		 ;; Keep STARTING-P until the program is gone.
		 (return-from read-lines '()))
	       (setf (question-process question) process
		     (question-starting-p question) nil))
	     (clim3-runtime:with-leaving-allowed
	       (let ((answer (read-answer (clim3-runtime:program-output process)
					  (+ (question-start question)
					     (internal-seconds (question-limit question))))))
		 (unless (bt:with-lock-held ((question-lock question))
			   (question-cancelled-p question))
		   (remove "" (uiop:split-string answer :separator '(#\Newline))
			   :test #'string=)))))
	(when process (end-process process))
	(bt:with-lock-held ((question-lock question))
	  (setf (question-process question) nil
		(question-starting-p question) nil))))))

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
    (when *questions-closed-p*
      (return-from ensure-question nil))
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
    (cond ((null question) (values '() nil))
	  ((or (question-done-p question)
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

;;; Exit must not wait for a callback that may need a lock we hold.
(defun cancel-questions (exiting-p)
  (clim3-runtime:without-leaving
    (let ((questions (bt:with-lock-held (*questions-lock*)
		       (when exiting-p (setf *questions-closed-p* t))
		       (prog1 (loop for question being the hash-values of *questions*
				    collect question)
			 (clrhash *questions*)))))
      (dolist (question questions)
	(bt:with-lock-held ((question-lock question))
	  (setf (question-cancelled-p question) t)
	  (let ((process (question-process question)))
	    (when process (clim3-runtime:kill-program process)))))
      questions)))

;;; A program that was being started when we looked has no handle yet.
;;; Give its thread a chance to end it before Lisp ends the thread.
(defun stop-questions ()
  (let ((questions (cancel-questions t))
	(end (+ (get-internal-real-time) (internal-seconds 1))))
    (loop while (and (plusp (seconds-until end))
		     (some (lambda (question)
			     (and (not (eq (question-thread question) (bt:current-thread)))
				  (bt:with-lock-held ((question-lock question))
				    (question-starting-p question))))
			   questions))
	  do (sleep (min 1/200 (seconds-until end))))))

(defun reopen-questions ()
  (setf *questions-closed-p* nil))

;;; For saving an image the threads must have ended, even on a Lisp where
;;; joining a thread returns before it disappears from the list of threads,
;;; or where it stays there for a moment after it has ended.  A thread that
;;; a function of *LATE-ANSWER-FUNCTIONS* keeps, or something that its
;;; program has left behind, is ended after some seconds.  A function can
;;; also have asked something new meanwhile.
(defun forget-questions ()
  (let ((end (+ (get-internal-real-time) (internal-seconds 5)))
	(patience (+ (get-internal-real-time) (internal-seconds 2)))
	(ended '()))
    (loop for threads = (append (remove (bt:current-thread)
					(mapcar #'question-thread
						(cancel-questions nil)))
				threads)
	  while (and (plusp (seconds-until end))
		     ;; The last callback could have asked a new question
		     ;; after the snapshot, just before it ended.
		     (or (some #'bt:thread-alive-p threads) (all-questions)))
	  do (unless (plusp (seconds-until patience))
	       (dolist (thread (remove-if-not #'bt:thread-alive-p
					     (set-difference threads ended)))
		 (push thread ended)
		 ;; mallet:suppress no-ignore-errors -- it can have ended
		 (ignore-errors (bt:destroy-thread thread))))
	     (sleep 1/200)
	  finally (dolist (thread threads)
		    (unless (bt:thread-alive-p thread)
		      ;; mallet:suppress no-ignore-errors -- it was ended
		      (ignore-errors (bt:join-thread thread)))))))

(clim3-runtime:on-save 'forget-questions)
(clim3-runtime:on-exit 'stop-questions)
(clim3-runtime:on-restart 'reopen-questions)
