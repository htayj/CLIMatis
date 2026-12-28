;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The event loop in a thread of its own, with input that comes from SDL.

(defvar *lock* (sb-thread:make-mutex))

;;; The times at which a buffer was handed over, newest first.
(defvar *commits* '())

(defvar *calls* (make-hash-table :synchronized t))

;;; The microseconds that the processor spent on the event loop.
(defvar *processor-time* 0)

(defun thread-microseconds ()
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix:clock-gettime sb-unix:clock-thread-cputime-id)
    (+ (* 1000000 seconds) (/ nanoseconds 1000d0))))

(defparameter *counted-functions*
  '(clim3-framebuffer::update-entry-once clim3-framebuffer::repaint-entry
    clim3:process-events clim3-framebuffer::dispatch-event))

(defun watch-the-loop ()
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'clim3-sdl::hand-over 'measure
			(lambda (function output buffer)
			  (multiple-value-prog1 (funcall function output buffer)
			    (unless (null buffer)
			      (let ((time (microseconds)))
				(sb-thread:with-mutex (*lock*)
				  (push time *commits*)))))))
    (sb-int:encapsulate 'clim3:process-events 'time
			(lambda (function &rest arguments)
			  (let ((start (thread-microseconds)))
			    (multiple-value-prog1 (apply function arguments)
			      (let ((time (- (thread-microseconds) start)))
				(sb-thread:with-mutex (*lock*)
				  (incf *processor-time* time)))))))
    (dolist (name *counted-functions*)
      (let ((name name))
	(sb-int:encapsulate name 'count
			    (lambda (function &rest arguments)
			      (sb-ext:with-locked-hash-table (*calls*)
				(incf (gethash name *calls* 0)))
			      (apply function arguments)))))))

(defun forget-counts ()
  (clrhash *calls*)
  (sb-thread:with-mutex (*lock*)
    (setf *commits* '())
    (setf *processor-time* 0)))

;;; INPUT-COUNT is NIL if there was no input.
(defun print-counts (&optional input-count)
  (sleep 1/10)
  (unless (null input-count)
    (format t "        processor ~,2f ms for each input~%"
	    (milliseconds (/ (sb-thread:with-mutex (*lock*) *processor-time*)
			     input-count))))
  (format t "        ~{~(~a~) ~d~^, ~}, commits ~d~%"
	  (loop for name in *counted-functions*
		collect name
		collect (gethash name *calls* 0))
	  (length *commits*))
  (finish-output))

(defun last-commit ()
  (sb-thread:with-mutex (*lock*)
    (or (first *commits*) 0)))

;;; Return the time from START to the next commit, or NIL if there is none.
(defun time-to-commit (start)
  (loop until (> (last-commit) start)
	do (when (> (- (microseconds) start) 2000000)
	     (return nil))
	   (sleep 1/4000)
	finally (return (- (last-commit) start))))

(defun print-latencies (title latencies)
  (let ((times (remove nil latencies)))
    (format t "~&    ~a: p50 ~,2f, p99 ~,2f, worst ~,2f ms, ~d inputs, ~d without a commit~%"
	    title
	    (milliseconds (median times))
	    (milliseconds (quantile 99/100 times))
	    (milliseconds (reduce #'max times))
	    (length latencies) (count nil latencies))))

;;; COLLECTIONS contains the microseconds of garbage collection that happened
;;; during each of LATENCIES.
(defun print-collections (latencies collections)
  (let ((undisturbed (loop for latency in latencies
			   for collection in collections
			   when (and latency (zerop collection))
			     collect latency))
	(times (remove 0 collections)))
    (format t "        collections during ~d inputs, mean ~,2f, worst ~,2f ms, ~
	       otherwise p50 ~,2f, p99 ~,2f ms~%"
	    (length times)
	    (milliseconds (/ (reduce #'+ times) (max 1 (length times))))
	    (milliseconds (reduce #'max times :initial-value 0))
	    (milliseconds (median undisturbed))
	    (milliseconds (quantile 99/100 undisturbed)))))

;;; Call INPUT with 0, 1, and so on, with some time in between.
(defun measure-latency (title input count)
  (forget-counts)
  (let ((state (sb-ext:seed-random-state 1))
	(latencies '())
	(collections '()))
    (dotimes (i count)
      (sleep (+ 3/100 (random 0.03 state)))
      (let ((collection-start (collection-time))
	    (start (microseconds)))
	(funcall input i)
	(push (time-to-commit start) latencies)
	(push (- (collection-time) collection-start) collections)))
    (print-latencies title latencies)
    (print-collections latencies collections))
  (print-counts count))

(defun measure-burst (title input count interval)
  (sleep 1/2)
  (forget-counts)
  (let ((start (microseconds))
	(last 0))
    (dotimes (i count)
      (funcall input i)
      (setf last (microseconds))
      (loop while (< (microseconds) (+ start (* (1+ i) interval)))))
    (sleep 3/2)
    (format t "~&    ~a, ~d in ~,2f s: last commit ~,2f ms after the last one~%"
	    title count (/ (- last start) 1000000)
	    (milliseconds (- (last-commit) last))))
  (print-counts count))

;;; Return a list of the number, the name, and the number of times that it
;;; waited, for each thread of this process.
(defun thread-switches ()
  (loop for directory in (directory "/proc/self/task/*/")
	for lines = (ignore-errors ; mallet:suppress no-ignore-errors -- the thread can have ended
		     (uiop:read-file-lines (merge-pathnames "status" directory)))
	unless (null lines)
	  collect (flet ((field (name)
			   (string-trim '(#\Space #\Tab)
					(subseq (find name lines
						      :test #'uiop:string-prefix-p)
						(1+ (length name))))))
		    (list (first (last (pathname-directory directory)))
			  (field "Name")
			  (parse-integer (field "voluntary_ctxt_switches"))))))

(defun measure-idleness ()
  (sleep 1)
  (forget-counts)
  (let ((before (thread-switches)))
    (sleep 10)
    (format t "~&    idle for 10 s: wakeups~{ ~a ~d~^,~}~%"
	    (loop for (id name count) in (thread-switches)
		  for old = (third (assoc id before :test #'equal))
		  unless (or (null old) (= old count))
		    append (list name (- count old)))))
  (print-counts))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Input that comes at fixed times, whether the event loop is ready or not.
;;; The latency of an input counts from the time at which it was due to the
;;; first commit that shows it or a later one, so work after a commit counts
;;; if it delays the next input.

(defparameter *clock-count*
  (parse-integer (or (uiop:getenv "CLIM3_CLOCK_INPUTS") "1000")))

;;; In milliseconds.
(defparameter *clock-intervals*
  (mapcar #'parse-integer
	  (uiop:split-string (or (uiop:getenv "CLIM3_CLOCK_INTERVALS") "100 33"))))

;;; The number of the last input that the event loop has handled, that the
;;; current update shows, and that the newest pixels show.
(defvar *handled-input* -1)
(defvar *painted-input* -1)
(defvar *shown-input* -1)

;;; Lists of a time and the number of the last input shown, newest first.
(defvar *numbered-commits* '())

;;; The number of the newest motion to each position.
(defvar *motions* (make-hash-table :test #'equal :synchronized t))

(defun motion-key (hpos vpos)
  (list (round (float hpos 1f0)) (round (float vpos 1f0))))

(defun watch-the-inputs ()
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'clim3-framebuffer::dispatch-event 'number
			(lambda (function port event)
			  (when (eq (first event) :motion)
			    (let ((number (gethash (motion-key (third event)
							       (fourth event))
						   *motions*)))
			      (unless (null number)
				(setf *handled-input* number))))
			  (funcall function port event)))
    (sb-int:encapsulate 'clim3-framebuffer::update-entry-once 'number
			(lambda (function &rest arguments)
			  (setf *painted-input* *handled-input*)
			  (apply function arguments)))
    (sb-int:encapsulate 'clim3-sdl::note-show 'number
			(lambda (function &rest arguments)
			  (setf *shown-input* *painted-input*)
			  (apply function arguments)))
    (sb-int:encapsulate 'clim3-sdl::hand-over 'number
			(lambda (function output buffer)
			  (let ((number *shown-input*))
			    (multiple-value-prog1
				(funcall function output buffer)
			      (unless (null buffer)
				(let ((time (microseconds)))
				  (sb-thread:with-mutex (*lock*)
				    (push (list time number)
					  *numbered-commits*))))))))))

(defun wait-until (time)
  (loop for rest = (- time (microseconds))
	while (plusp rest)
	do (sleep (/ rest 1000000))))

(defun clock-latencies (start interval count)
  (let ((commits (reverse (sb-thread:with-mutex (*lock*) *numbered-commits*))))
    (loop for i below count
	  do (loop until (or (null commits) (>= (second (first commits)) i))
		   do (pop commits))
	  collect (if (null commits)
		      nil
		      (- (first (first commits)) start (* i interval))))))

;;; Call INPUT with 0, 1, and so on, every INTERVAL microseconds.
(defun measure-on-a-clock (title input interval)
  (sleep 1)
  (sb-ext:gc :full t)
  (forget-counts)
  (clrhash *motions*)
  (setf *handled-input* -1 *painted-input* -1 *shown-input* -1)
  (sb-thread:with-mutex (*lock*)
    (setf *numbered-commits* '()))
  (let ((start (+ (microseconds) 100000))
	(collection-start (collection-time))
	(bytes (sb-ext:get-bytes-consed)))
    (dotimes (i *clock-count*)
      (wait-until (+ start (* i interval)))
      (funcall input i))
    (sleep 2)
    (let* ((latencies (clock-latencies start interval *clock-count*))
	   (times (remove nil latencies)))
      (format t "~&    CLOCK ~a every ~d ms: p50 ~,2f, p99 ~,2f, p99.9 ~,2f, worst ~,2f ms, ~
		 ~d inputs, ~d not shown~%"
	      title (round interval 1000)
	      (milliseconds (median times))
	      (milliseconds (quantile 99/100 times))
	      (milliseconds (quantile 999/1000 times))
	      (milliseconds (reduce #'max times))
	      (length latencies) (count nil latencies))
      (format t "        collections ~,1f ms, ~,2f MB for each input~%"
	      (milliseconds (- (collection-time) collection-start))
	      (/ (- (sb-ext:get-bytes-consed) bytes) 1048576 *clock-count*))
      (print-counts *clock-count*)
      (format t "        RAW ~a ~d~{ ~,1f~}~%" title (round interval 1000)
	      (mapcar #'milliseconds times))
      (finish-output))))

(defun measure-on-clocks (title input)
  (dolist (interval *clock-intervals*)
    (measure-on-a-clock title input (* 1000 interval))))

(defun position-in-window (zone)
  (let ((hpos (/ (clim3:width zone) 2))
	(vpos (/ (clim3:height zone) 2)))
    (loop for parent = (clim3-ext:parent zone)
	  while (clim3:zone-p parent)
	  do (incf hpos (clim3:hpos zone))
	     (incf vpos (clim3:vpos zone))
	     (setf zone parent))
    (values hpos vpos)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The cases.  A case is called in the thread of the event loop.  It returns
;;; a function that measures.

(defun loop-with-buttons (count &key motions-only-p)
  (lambda (show port root entry width height)
    (let ((buttons (buttons (or count (length (buttons-in-a-window width height))))))
      (funcall show (on-white (flow-of buttons)))
      (flet ((move (i offset)
	       (multiple-value-bind (hpos vpos)
		   (position-in-window (elt buttons (mod (* i 7) (length buttons))))
		 (clim3-sdl::inject-event root port :motion
					  :hpos (+ hpos offset) :vpos vpos)))
	     (resize (i)
	       (clim3-framebuffer:request-window-size
		port entry (- width (* 8 (1+ (mod i 20)))) height)))
	(lambda ()
	  (measure-latency "one motion" (lambda (i) (move i 0)) 300)
	  (measure-burst "motions" (lambda (i) (move (floor i 8) (mod i 8)))
			 2000 1000)
	  (unless motions-only-p
	    (measure-latency "one resize" #'resize 40)
	    (measure-burst "resizes" #'resize 60 8000)
	    (measure-idleness)))))))

(defun loop-with-a-slider (show port root entry width height)
  (let ((slider (clim3-gadgets:slider :min 0 :max 1 :value 0)))
    (funcall show (on-white
		   (clim3:vbox (list (clim3:brick 1000 40 slider)
				     (flow-of (buttons-in-a-window
					       width (- height 80)))))))
    (clim3-framebuffer:update-entry entry)
    (flet ((point (kind i)
	     (multiple-value-bind (hpos vpos) (position-in-window slider)
	       (clim3-sdl::inject-event root port kind
					:hpos (+ hpos -490 (* 8 (mod i 100)))
					:vpos vpos))))
      (lambda ()
	(point :motion 0)
	(point :button-press 0)
	(sleep 1/5)
	(measure-latency "one drag" (lambda (i) (point :motion (1+ i))) 300)
	(measure-burst "drags" (lambda (i) (point :motion i)) 2000 1000)
	(point :button-release 0)))))

(defun move-numbered (root port i hpos vpos)
  (setf (gethash (motion-key hpos vpos) *motions*) i)
  (clim3-sdl::inject-event root port :motion :hpos hpos :vpos vpos))

(defun motions-on-clocks (show port root entry width height)
  (declare (ignore entry))
  (let ((buttons (buttons-in-a-window width height)))
    (funcall show (on-white (flow-of buttons)))
    (watch-the-inputs)
    (lambda ()
      (measure-on-clocks
       "motion"
       (lambda (i)
	 (multiple-value-bind (hpos vpos)
	     (position-in-window (elt buttons (mod (* i 7) (length buttons))))
	   (move-numbered root port i hpos vpos)))))))

(defun drags-on-clocks (show port root entry width height)
  (let ((slider (clim3-gadgets:slider :min 0 :max 1 :value 0)))
    (funcall show (on-white
		   (clim3:vbox (list (clim3:brick 1000 40 slider)
				     (flow-of (buttons-in-a-window
					       width (- height 80)))))))
    (clim3-framebuffer:update-entry entry)
    (watch-the-inputs)
    (multiple-value-bind (hpos vpos) (position-in-window slider)
      (lambda ()
	(clim3-sdl::inject-event root port :motion :hpos (- hpos 490) :vpos vpos)
	(clim3-sdl::inject-event root port :button-press
				 :hpos (- hpos 490) :vpos vpos)
	(measure-on-clocks
	 "drag"
	 (lambda (i)
	   (move-numbered root port i
			  (+ hpos -490 (* 8 (mod (1+ i) 100))) vpos)))
	(clim3-sdl::inject-event root port :button-release
				 :hpos hpos :vpos vpos)))))

(defun changes-on-clocks (show port root entry width height)
  (declare (ignore root entry width height))
  (let* ((cells (cells 'cell))
	 (brick (clim3:child (elt cells 700))))
    (funcall show (on-white (flow-of cells)))
    (watch-the-inputs)
    (lambda ()
      (measure-on-clocks
       "change"
       (lambda (i)
	 (clim3:call-in-event-loop
	  port
	  (lambda ()
	    (setf *handled-input* i)
	    (setf (clim3:children brick)
		  (clim3-text:text (format nil "~d" (mod i 10))
				   *style* *ink*)))))))))

;;; The wheel or a scrollbar moves the contents once in each frame.
(defun scrolls-on-clocks (contents &key pointer-p)
  (lambda (show port root entry width height)
    (declare (ignore root))
    (multiple-value-bind (zone scroll) (funcall contents)
      (funcall show zone)
      (clim3:scroll-to scroll 0 2000)
      (when pointer-p
	(clim3-framebuffer:update-entry entry)
	(put-pointer-in-the-middle entry width height))
      (watch-the-inputs)
      (lambda ()
	(measure-on-clocks
	 "scroll"
	 (lambda (i)
	   (clim3:call-in-event-loop
	    port
	    (lambda ()
	      (setf *handled-input* i)
	      (scroll-back-and-forth scroll i)))))))))

(defun loop-with-an-editor (show port root entry width height)
  (typing-in-a-long-text show entry width height)
  (lambda ()
    (measure-latency "one character"
		     (lambda (i)
		       (declare (ignore i))
		       (clim3-sdl::inject-event root port :text :text "x"))
		     120)
    (measure-idleness)))

(defparameter *loop-cases*
  `(("loop-buttons" ,(loop-with-buttons nil))
    ("loop-40-buttons" ,(loop-with-buttons 40))
    ("loop-motions" ,(loop-with-buttons nil :motions-only-p t))
    ("loop-slider" loop-with-a-slider)
    ("loop-editor" loop-with-an-editor)
    ("clock-motion" motions-on-clocks)
    ("clock-drag" drags-on-clocks)
    ("clock-change" changes-on-clocks)
    ("clock-scroll-chat" ,(scrolls-on-clocks 'chat-with-many-messages))
    ("clock-scroll-rows" ,(scrolls-on-clocks 'tree-with-100000-rows))
    ("clock-scroll-buttons"
     ,(scrolls-on-clocks 'flow-with-500-buttons-in-view))
    ("clock-scroll-pointer"
     ,(scrolls-on-clocks 'flow-with-500-buttons-in-view :pointer-p t))))

(watch-the-loop)

(defun measure-loop (name function width height)
  (call-with-window
   (lambda (port root entry)
     (format t "~&~a, ~d frames a second, load ~a~%" name *rate* (load-average))
     (let ((report (funcall function
			    (lambda (zone)
			      (setf (clim3:children root) zone)
			      (clim3-framebuffer:update-entry entry))
			    port root entry width height))
	   (thread (sb-thread:make-thread
		    (lambda ()
		      (let ((clim3:*port* port))
			(clim3:event-loop port)))
		    :name "event loop")))
       (sleep 1)
       (funcall report)
       (clim3:destroy-port port)
       (sb-thread:join-thread thread :default nil :timeout 5)))
   width height 1))
