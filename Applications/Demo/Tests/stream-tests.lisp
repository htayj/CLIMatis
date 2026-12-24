(cl:in-package #:clim3-demo-test)

(in-suite :stream)

(define-standard-tests clim3-demo-stream:stream)

(defun stream-rows (demo)
  (let ((rows (clim3-demo:rows-of (clim3-demo:follower demo))))
    (loop for index from 0 below (clim3:zone-count rows)
	  for row = (clim3:find-zone rows index)
	  collect (list (clim3-demo-stream::kind row)
			(clim3-demo-stream::text row)
			(clim3-demo-stream::lines row)
			(clim3:natural-size row)
			(clim3-demo-stream::cursor-p row)))))

(defun stream-following-p (demo)
  (clim3-demo:following-p (clim3-demo:follower demo)))

(test stream.threads-end
  (check-threads-end 'clim3-demo-stream:stream
		     'clim3-demo-stream::start-response))

(defun run-until-received (count)
  (run-until (lambda (demo)
	       (>= (clim3-demo-stream::received-count demo) count))))

(test stream.entire-response
  (run-script
   'clim3-demo-stream:stream
   `((:key #\+) (:key #\+) (:key #\+)
     (:run-posted 1)
     ,(run-until-received 300)
     (:snapshot "beginning")
     ,(run-until-received 2000)
     (:snapshot "following")
     ,(check (lambda (demo)
	       (is (stream-following-p demo))
	       (is (= 0 (last-row-distance demo)))
	       (is (= 1 (count t (stream-rows demo) :key #'fifth)))))
     ;; The thread ends by itself.
     ,(run-until (lambda (demo) (null (clim3-demo-stream::producer demo))))
     (:snapshot "end")
     ,(check-producers 0)
     ,(check (lambda (demo)
	       (let ((rows (stream-rows demo)))
		 (is (= 0 (last-row-distance demo)))
		 (is (= 0 (count t rows :key #'fifth)))
		 (is (= 2 (count :fence rows :key #'first)))
		 (is (= 5 (count :item rows :key #'first)))
		 (is (equal clim3-demo-stream::*code*
			    (loop for (kind text) in rows
				  when (eq kind :code) collect text)))
		 (loop for (nil text lines) in rows
		       do (is (string= text (format nil "~{~a~}" lines)))))))
     (:key #\s)
     ,(run-until-received 10)
     ,(check-producers 1)
     ,(check (lambda (demo) (is (< (length (stream-rows demo)) 5)))))))

(test stream.locked
  (let ((before nil))
    (run-script
     'clim3-demo-stream:stream
     `(,(run-until-received 2000)
       (:key :page-up)
       ,(check (lambda (demo)
		 (is (not (stream-following-p demo)))
		 (is (= 1 (length (find-notice))))
		 (setf before (upper-view-pixels demo))))
       (:run-posted 100)
       (:snapshot "locked")
       ,(check (lambda (demo)
		 (is (equal before (upper-view-pixels demo)))))
       ,(click-event 'clim3-demo:jump-to-bottom)
       (:run-posted 20)
       ,(check (lambda (demo)
		 (is (stream-following-p demo))
		 (is (= 0 (last-row-distance demo)))))
       (:key :home)
       ,(check (lambda (demo) (is (not (stream-following-p demo)))))
       ,@(loop repeat 100 collect '(:key :down))
       ,(check (lambda (demo) (is (stream-following-p demo))))))))

(test stream.commands
  (run-script
   'clim3-demo-stream:stream
   `((:run-posted 10)
     ,(click-event 'clim3-demo-stream::stop-response)
     (:snapshot "stopped")
     ,(check-producers 0)
     ,(click-event '(clim3-demo-stream::change-speed -1))
     ,(check-producers 0)
     ,(check (lambda (demo)
	       (is (= 20 (clim3-demo-stream::rate demo)))
	       (is (= 0 (count t (stream-rows demo) :key #'fifth)))))
     ,(click-event 'clim3-demo-stream::start-response)
     ,(click-event '(clim3-demo-stream::change-speed 1))
     ,(check-producers 1)
     (:run-posted 10))))

;;; Return the rows of a transcript after it has received CHUNKS in a
;;; view that is WIDTH pixels wide.
(defun transcript-rows (chunks width)
  (let* ((scroller (make-instance 'clim3-demo:follow-scroll))
	 (transcript (make-instance 'clim3-demo-stream::transcript
		       :scroller scroller))
	 (rows (clim3-demo:rows-of scroller)))
    (clim3-ext:impose-size scroller width 300)
    (clim3-ext:impose-child-layouts scroller)
    (dolist (chunk chunks)
      (clim3-demo-stream::receive transcript chunk))
    (loop for index from 0 below (clim3:zone-count rows)
	  for row = (clim3:find-zone rows index)
	  collect (list (clim3-demo-stream::kind row)
			(clim3-demo-stream::lines row)
			(multiple-value-list (clim3:natural-size row))
			(clim3-demo-stream::cursor-p row)))))

(defun random-chunks (string maximum-length random-state)
  (loop with start = 0
	while (< start (length string))
	collect (let ((end (min (length string)
				(+ start (random (1+ maximum-length)
						 random-state)))))
		  (prog1 (subseq string start end)
		    (setf start end)))))

;;; How a response is cut into chunks does not make any difference.
(test stream.chunks
  (loop with clim3:*port* = (make-instance 'script-port)
	with random-state = (sb-ext:seed-random-state 7)
	for maximum-length in '(1 2 5 20 300)
	for width in '(700 90 250 400 1000)
	for response = (clim3-demo-stream::make-response random-state)
	do (is (equal (transcript-rows (list response) width)
		      (transcript-rows (random-chunks response maximum-length
						      random-state)
				       width)))))

(test stream.bar
  (check-bar-of-follower 'clim3-demo-stream:stream
			 (list (run-until-received 1500))
			 '((:run-posted 40))))
