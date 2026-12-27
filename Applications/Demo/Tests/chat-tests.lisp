(cl:in-package #:clim3-demo-test)

(in-suite :chat)

(define-standard-tests clim3-demo-chat:chat)

(defun chat-row-count (demo)
  (clim3:zone-count (clim3-demo:rows-of (clim3-demo:follower demo))))

(defun check-chat-follows ()
  (check (lambda (demo)
	   (is (clim3-demo:following-p (clim3-demo:follower demo)))
	   (is (= 0 (last-row-distance demo)))
	   (is (null (find-notice))))))

(defun check-chat-locked (unseen-count)
  (check (lambda (demo)
	   (is (not (clim3-demo:following-p (clim3-demo:follower demo))))
	   (is (= unseen-count
		  (clim3-demo:unseen-count (clim3-demo:follower demo))))
	   (is (= 1 (length (find-notice)))))))

(test chat.threads-end
  (check-threads-end 'clim3-demo-chat:chat
		     '(clim3-demo-chat::change-speed 1)))

(test chat.follows
  (run-script 'clim3-demo-chat:chat
	      `((:run-posted 100)
		(:snapshot "following")
		,(check-chat-follows)
		(:run-posted 1)
		,(check-chat-follows)
		(:resize 420 500)
		(:snapshot "narrow")
		,(check-chat-follows)
		(:resize 900 640)
		,(check-chat-follows))))

;;; The visible messages stay where they are, however the user scrolls
;;; up, while messages are added and also while others are removed.
(test chat.locked
  (dolist (events `(((:key :up))
		    ((:key :page-up))
		    ((:move 400 300) (:press 4) (:release 4))
		    (,(click-event '(clim3-demo:view-pages -1)))))
    (let ((clim3-demo-chat::*scrollback* 150)
	  (before nil))
      (run-script
       'clim3-demo-chat:chat
       `((:run-posted 150)
	 ,@events
	 ,(check-chat-locked 0)
	 ,(check (lambda (demo) (setf before (upper-view-pixels demo))))
	 (:run-posted 70)
	 (:snapshot "locked")
	 ,(check-chat-locked 70)
	 ,(check (lambda (demo)
		   (is (= 150 (chat-row-count demo)))
		   (is (equal before (upper-view-pixels demo)))))
	 ;; Now the messages that were visible are removed.
	 (:run-posted 150)
	 ,(check-chat-locked 220)
	 ,(check (lambda (demo)
		   (is (= 0 (clim3:vpos (clim3-demo:contents-of
					 (clim3-demo:follower demo)))))))
	 ,(click-event 'clim3-demo:jump-to-bottom)
	 ,(check-chat-follows)
	 (:run-posted 10)
	 ,(check-chat-follows))))))

(test chat.scrolling-back
  (run-script 'clim3-demo-chat:chat
	      `((:run-posted 100)
		(:key :home)
		,(check-chat-locked 0)
		(:run-posted 3)
		,(check-chat-locked 3)
		,@(loop repeat 10 collect '(:key :page-down))
		,(check-chat-follows)
		(:key :up)
		(:key :up)
		,(check-chat-locked 0)
		(:key :down)
		,(check-chat-locked 0)
		(:key :down)
		,(check-chat-follows)
		(:key :up)
		(:key :end)
		,(check-chat-follows))))

(test chat.commands
  (run-script 'clim3-demo-chat:chat
	      `(,(check-producers 1)
		,(click-event 'clim3-demo-chat::pause)
		,(check-producers 0)
		(:key #\Space)
		,(check-producers 1)
		,@(loop repeat 20 collect '(:key #\+))
		,(run-until (lambda (demo) (= 300 (chat-row-count demo))))
		,(check (lambda (demo)
			  (is (>= (clim3-demo-chat::rate demo) 500))))
		,@(loop repeat 20 collect '(:key #\-))
		,(check (lambda (demo)
			  (is (= 1 (clim3-demo-chat::rate demo)))))
		,(check-producers 1))))

;;; An error in a function that a thread has posted is handled like an
;;; error in the handler of a key: the demo is abandoned.
(test chat.error-in-posted-function
  (let ((failing-p nil))
    (is (eq :end-of-script
	    (run-with-errors
	     'clim3-demo-chat:chat
	     `((:run-posted 5)
	       (:call ,(lambda (demo)
			 (declare (ignore demo))
			 (clim3:call-in-event-loop
			  *script-port*
			  (lambda ()
			    (setf failing-p t)
			    (error "This function fails.")))
			 nil))
	       ,(run-until (lambda (demo) (declare (ignore demo)) failing-p))
	       ,(check (lambda (demo) (is (null demo))))
	       ,(check-producers 0)))))))

(defun check-chat-following-p (expected)
  (check (lambda (demo)
	   (is (eq expected
		   (clim3-demo:following-p (clim3-demo:follower demo)))))))

;;; Scrolling down without a pause resumes following, even if more is
;;; added between two scrolls than a scroll moves the view.
(test chat.scrolling-down-resumes
  (dolist (scroll '((:press 5) (:key :down) (:key :page-down)))
    (run-script 'clim3-demo-chat:chat
		`((:run-posted 100)
		  (:move 400 300)
		  (:press 4) (:press 4) (:press 4)
		  (:run-posted 50)
		  (:wait 5)
		  ,(check-chat-following-p nil)
		  ,scroll
		  ,(check-chat-following-p nil)
		  ;; The view was moved up by 9 lines and the messages that
		  ;; came afterwards need at least 50.
		  ,@(loop repeat (if (equal scroll '(:key :down)) 180 60)
			  append `((:run-posted 10) (:wait 9/10) ,scroll))
		  ,(check-chat-following-p t)
		  ,(check-chat-follows)))))

;;; Somebody who reads slowly on the way down is not carried away.
(test chat.slow-scrolling-stays-locked
  (let ((position nil))
    (flet ((view-position (demo)
	     (clim3:vpos (clim3-demo:contents-of (clim3-demo:follower demo)))))
      (run-script 'clim3-demo-chat:chat
		  `((:run-posted 100)
		    (:move 400 300)
		    (:press 4)
		    ,(check (lambda (demo) (setf position (view-position demo))))
		    ,@(loop repeat 20
			    append `((:run-posted 10) (:wait 1) (:press 5)
				     ,(check (lambda (demo)
					       (is (= (decf position 60)
						      (view-position demo)))))))
		    ,(check-chat-following-p nil))))))

(test chat.bar
  (check-bar-of-follower 'clim3-demo-chat:chat
			 '((:run-posted 200)) '((:run-posted 100))))

;;; The keys belong to the field while it has the focus, except for the ones
;;; that it does not use.
(test chat.say-something
  (run-script 'clim3-demo-chat:chat
	      `((:run-posted 40)
		,(click-event 'clim3-demo-chat::pause)
		(:call ,(lambda (demo)
			  (list (click-on
				 (clim3-demo-chat::message-field demo)))))
		(:key #\a) (:key #\Space) (:key #\-) (:key #\b)
		,(check (lambda (demo)
			  (is (equal "a -b"
				     (clim3-gadgets:value
				      (clim3-demo-chat::message-field demo))))
			  (is (null (clim3-demo-chat::producer demo)))))
		(:snapshot "typing")
		(:key #\Return)
		,(check (lambda (demo)
			  (is (equal "" (clim3-gadgets:value
					 (clim3-demo-chat::message-field demo))))
			  (is (= 41 (chat-row-count demo)))))
		(:snapshot "said")
		(:key :page-up)
		,(check-chat-locked 0))))

;;; What the user says is shown, also when the view was locked.
(test chat.own-message-is-shown
  (run-script
   'clim3-demo-chat:chat
   `((:run-posted 60)
     (:key :home)
     ,(check-chat-following-p nil)
     ,(click-control 'clim3-demo-chat::message-field)
     ,@(type-events "mine")
     (:key #\Return)
     ,(check-chat-following-p t)
     ,(check (lambda (demo) (is (= 0 (last-row-distance demo)))))
     (:snapshot "own-message"))))

;;; A new speed does not start the messages.
(test chat.speed-while-paused
  (run-script
   'clim3-demo-chat:chat
   `(,(check-text "Pause")
     ,(click-event 'clim3-demo-chat::pause)
     ,(check-text "Continue")
     ,(check-not-cut "Continue")
     ,(click-event '(clim3-demo-chat::change-speed 1))
     ,(check-producers 0)
     ,(check-text "Paused, 100 messages per second.")
     ,(click-event 'clim3-demo-chat::pause)
     ,(check-producers 1))))

;;; What is marked says who has said it.
(test chat.text-can-be-marked
  (run-script
   'clim3-demo-chat:chat
   `((:run-posted 40)
     ,(click-event 'clim3-demo-chat::pause)
     ,(click-control 'clim3-demo-chat::message-field)
     ,@(type-events "first")
     (:key #\Return)
     ,@(type-events "second")
     (:key #\Return)
     ,@(mark-last-texts-events)
     ,(check (lambda (demo)
	       (is (equal (format nil "you: first~%you: second")
			  (clim3:output-selection-string
			   (clim3-demo:contents-of
			    (clim3-demo:follower demo))))))))))
