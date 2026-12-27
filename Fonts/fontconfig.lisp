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
  ;; For DONE-P and AWAITED-P.
  (lock (sb-thread:make-mutex :name "question"))
  (done-p nil)
  ;; Signaled when DONE-P is true.
  (done (sb-thread:make-semaphore))
  ;; True if somebody has gone on without the answer.
  (awaited-p nil)
  ;; The lines that the program has written, or the empty list if there is no
  ;; such program or something else is wrong.
  (lines '())
  (thread nil))

;;; Keys are lists of the name of a program and its arguments.
(defvar *questions* (make-hash-table :test #'equal))

(defvar *questions-lock* (sb-thread:make-mutex :name "questions"))

;;; Functions without parameters.  They are called in an arbitrary thread
;;; when there is an answer that somebody has not waited for.
(defvar *late-answer-functions* '())

(defun internal-seconds (seconds)
  (round (* seconds internal-time-units-per-second)))

(defun seconds-until (time)
  (max 0 (/ (- time (get-internal-real-time)) internal-time-units-per-second)))

;;; Return everything that can be read from STREAM before END, as a string.
;;; Decode it at the end, because a character of a string takes four octets.
(defun read-answer (stream end)
  (loop with total = 0
	for left = (seconds-until end)
	for buffer = (make-array 65536 :element-type '(unsigned-byte 8))
	for count = (if (plusp left)
			(sb-sys:with-deadline (:seconds left)
			  (read-sequence buffer stream))
			(error "There was no answer in time."))
	collect (subseq buffer 0 count) into buffers
	do (when (> (incf total count) *maximum-answer*)
	     (error "The answer is too long."))
	until (< count (length buffer))
	finally (return (sb-ext:octets-to-string
			 (apply #'concatenate '(vector (unsigned-byte 8)) buffers)
			 :external-format '(:utf-8 :replacement #\?)))))

(defun end-process (process)
  (when (sb-ext:process-alive-p process)
    ;; What the program has started must not remain either.
    ;; mallet:disable no-ignore-errors -- the process can have ended
    (ignore-errors (sb-ext:process-kill process 9 :process-group))
    (ignore-errors (sb-ext:process-kill process 9))
    ;; mallet:enable no-ignore-errors
    (sb-ext:process-wait process))
  (close (sb-ext:process-output process) :abort t))

(defun read-lines (question)
  (let ((process nil))
    (unwind-protect
	 (progn
	   (sb-sys:without-interrupts
	     (setf process
		   (sb-ext:run-program
		    (first (question-command question))
		    (rest (question-command question))
		    :search t :wait nil :input nil :error nil
		    :output :stream)))
	   (remove "" (uiop:split-string
		       (read-answer (sb-ext:process-output process)
				    (+ (question-start question)
				       (internal-seconds
					(question-limit question))))
		       :separator '(#\Newline))
		   :test #'string=))
      (unless (null process)
	(end-process process)))))

(defun note-done (question)
  (let ((awaited-p (sb-thread:with-mutex ((question-lock question))
		     (setf (question-done-p question) t)
		     (question-awaited-p question))))
    (sb-thread:signal-semaphore (question-done question))
    (when awaited-p
      (mapc #'funcall *late-answer-functions*))))

(defun find-answer (question)
  (setf (question-lines question)
	(handler-case (read-lines question)
	  (serious-condition () '())))
  (note-done question))

(defun ensure-question (command)
  (sb-thread:with-mutex (*questions-lock*)
    (or (gethash command *questions*)
	(let ((question (%make-question :command command)))
	  (setf (question-thread question)
		(sb-thread:make-thread #'find-answer
				       :name "Fontconfig"
				       :arguments (list question)))
	  (setf (gethash command *questions*) question)))))

(defun all-questions ()
  (sb-thread:with-mutex (*questions-lock*)
    (loop for question being the hash-values of *questions*
	  collect question)))

;;; Return true if the answer is there after SECONDS at the latest.
(defun wait-for-answer (question seconds)
  (let ((done (question-done question)))
    (when (if (plusp seconds)
	      (sb-thread:wait-on-semaphore done :timeout seconds)
	      (sb-thread:try-semaphore done))
      ;; Others can be waiting, too.
      (sb-thread:signal-semaphore done)
      t)))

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
	  ((sb-thread:with-mutex ((question-lock question))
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
  (let ((questions (all-questions)))
    (sb-thread:with-mutex (*questions-lock*)
      (clrhash *questions*))
    (dolist (question questions)
      (let ((thread (question-thread question)))
	(unless (or (null thread) (not (sb-thread:thread-alive-p thread)))
	  ;; mallet:suppress no-ignore-errors -- the thread can have ended
	  (ignore-errors (sb-thread:terminate-thread thread))
	  (sb-thread:join-thread thread :default nil :timeout 5))))))

;;; An image can only be saved when there are no other threads.
(pushnew 'forget-questions sb-ext:*save-hooks*)
