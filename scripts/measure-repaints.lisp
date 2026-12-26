(require :asdf)

(asdf:initialize-source-registry
 `(:source-registry
   (:tree ,(uiop:pathname-parent-directory-pathname
	    (uiop:pathname-directory-pathname *load-truename*)))
   :inherit-configuration))

(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (dolist (system '("clim3-sdl" "clim3-gadgets-default" "clim3-demo"))
      (asdf:load-system system))))

(when (equal (uiop:getenv "CLIM3_MEASURE_STAGE") "build")
  (uiop:quit 0))

(defun microseconds ()
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* 1000000 seconds) (/ nanoseconds 1000d0))))

(defun milliseconds (microseconds)
  (/ microseconds 1000))

(defun quantile (fraction list)
  (let ((sorted (sort (copy-list list) #'<)))
    (elt sorted (min (1- (length sorted))
		     (floor (* fraction (length sorted)))))))

(defun median (list)
  (quantile 1/2 list))

(defun setting (name default)
  (let ((value (uiop:getenv (format nil "CLIM3_MEASURE_~a" name))))
    (if (or (null value) (string= value "")) default value)))

(defparameter *seconds-per-case* (parse-integer (setting "SECONDS" "1")))

(defparameter *rate* (parse-integer (setting "RATE" "60")))

(defparameter *wanted* (uiop:split-string (setting "CASES" "") :separator ","))

(defun wanted-p (name)
  (or (null *wanted*)
      (some (lambda (wanted) (search wanted name)) *wanted*)))

(load (merge-pathnames "measure-cases.lisp" *load-truename*))

(when (equal (uiop:getenv "CLIM3_MEASURE_STAGE") "list")
  (format t "~&~{~a~%~}loop-buttons~%loop-40-buttons~%loop-motions~%loop-slider~%loop-editor~%"
	  (mapcar #'first *cases*))
  (uiop:quit 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The time that each part of an update takes.

(defparameter *parts*
  '((:layout clim3-port:layout-visible-zones)
    (:skeleton clim3-framebuffer::visible-skeleton
     clim3-framebuffer::visible-hierarchy-unchanged-p
     clim3-framebuffer::find-damage)
    (:painting clim3-framebuffer::paint-visible-area
     clim3-framebuffer::paint-damage)
    (:handing-over clim3-framebuffer:present
     clim3-framebuffer::present-damage)
    (:pointer clim3-framebuffer::refresh-entry)))

;;; Maps the name of a part to a number of microseconds.
(defvar *costs* (make-hash-table))

(defvar *inside-p* nil)

(defun call-measured (part function arguments)
  (if *inside-p*
      (apply function arguments)
      (let ((*inside-p* t)
	    (start (microseconds)))
	(multiple-value-prog1 (apply function arguments)
	  (incf (gethash part *costs* 0) (- (microseconds) start))))))

(defun call-measuring-parts (function)
  (sb-ext:without-package-locks
    (flet ((map-over-names (function)
	     (loop for (part . names) in *parts*
		   do (loop for name in names
			    do (when (fboundp name)
				 (funcall function part name))))))
      (map-over-names
       (lambda (part name)
	 (sb-int:encapsulate name 'measure
			     (lambda (function &rest arguments)
			       (call-measured part function arguments)))))
      (unwind-protect (funcall function)
	(map-over-names
	 (lambda (part name)
	   (declare (ignore part))
	   (sb-int:unencapsulate name 'measure)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; One case.

(defstruct sample microseconds bytes collection)

(defun collection-time ()
  (/ (* 1000000 sb-ext:*gc-real-time*) internal-time-units-per-second))

;;; Call FUNCTION with 3, 4, and so on, for SECONDS seconds and at least five
;;; times, and return a list of the results.
(defun repeat-for (seconds function)
  (loop with end = (+ (microseconds) (* 1000000 seconds))
	for i from 3
	while (or (< i 8) (< (microseconds) end))
	collect (funcall function i)))

(defun measure (entry change prepare)
  (flet ((run (i)
	   (unless (null prepare)
	     (funcall prepare i))
	   (let ((start (microseconds))
		 (bytes (sb-ext:get-bytes-consed))
		 (collection (collection-time)))
	     (funcall change i)
	     (clim3-framebuffer:update-entry entry)
	     (make-sample :microseconds (- (microseconds) start)
			  :bytes (- (sb-ext:get-bytes-consed) bytes)
			  :collection (- (collection-time) collection)))))
    (dotimes (i 3)
      (run i))
    (sb-ext:gc :full t)
    (let* ((samples '())
	   (work (clim3-port:call-counting-work
		  (lambda ()
		    (setf samples (repeat-for *seconds-per-case* #'run)))
		  (clim3-framebuffer:port entry)))
	   (count (length samples)))
      (values
       samples
       (loop for (name amount) on work by #'cddr
	     collect name
	     ;; Even once is worth knowing.
	     collect (if (eq name :areas-painted-again)
			 amount
			 (round amount count)))
       (call-measuring-parts
	(lambda ()
	  (let ((costs (repeat-for 1/3 (lambda (i)
				       (clrhash *costs*)
				       (run i)
				       (loop for (part) in *parts*
					     collect (gethash part *costs* 0))))))
	    (loop for (part) in *parts*
		  for column from 0
		  collect part
		  collect (median (mapcar (lambda (row) (elt row column))
					  costs))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Why the slowest updates are slow.  Time in which this thread did not run
;;; is time that it waited, for a collection or for another thread, if it
;;; gave up the processor itself, and otherwise time that another process
;;; had the processor.

(defparameter *explained-count* (parse-integer (setting "WORST" "0")))

(defun thread-microseconds ()
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix:clock-gettime sb-unix:clock-thread-cputime-id)
    (+ (* 1000000 seconds) (/ nanoseconds 1000d0))))

;;; Return how often this thread has waited, and how often another one has
;;; been given its processor.
(defun switches ()
  (flet ((entry (name)
	   (with-open-file (stream "/proc/thread-self/status")
	     (loop for line = (read-line stream)
		   when (uiop:string-prefix-p name line)
		     return (parse-integer line :start (length name))))))
    (list (entry "voluntary_ctxt_switches:")
	  (entry "nonvoluntary_ctxt_switches:"))))

;;; Return the number of buffers of the window and how many pixels have been
;;; copied to them.
(defun buffers-and-copies (entry)
  (let ((output (clim3-sdl::native-window-output (clim3-sdl::native entry))))
    (list (if (typep output 'clim3-sdl::buffered-output)
	      (length (clim3-sdl::buffers output))
	      0)
	  (clim3-sdl::copy-count output))))

(defun explain-worst (entry change prepare)
  (let ((rows '()))
    (dotimes (i 3)
      (unless (null prepare)
	(funcall prepare i))
      (funcall change i)
      (clim3-framebuffer:update-entry entry))
    (sb-ext:gc :full t)
    (call-measuring-parts
     (lambda ()
       (repeat-for
	*seconds-per-case*
	(lambda (i)
	  (unless (null prepare)
	    (funcall prepare i))
	  (clrhash *costs*)
	  (let ((copies (buffers-and-copies entry))
		(switches (switches))
		(collection (collection-time))
		(running (thread-microseconds))
		(start (microseconds)))
	    (funcall change i)
	    (clim3-framebuffer:update-entry entry)
	    (let ((time (- (microseconds) start))
		  (running (- (thread-microseconds) running)))
	      (push (list time i running (- (collection-time) collection)
			  (mapcar #'- (switches) switches)
			  (mapcar #'- (buffers-and-copies entry) copies)
			  (loop for (part) in *parts*
				collect part
				collect (milliseconds (gethash part *costs* 0))))
		    rows)))))))
    (loop repeat *explained-count*
	  with count = (length rows)
	  for (time i running collection switches (new-buffers copied) parts)
	    in (sort rows #'> :key #'first)
	  do (format t "    update ~d of ~d: ~,2f ms, running ~,2f, collection ~,2f, ~
			waited ~d and displaced ~d times,~%      ~
			~d new buffers, ~d pixels copied~%      ~{~(~a~) ~,2f~^, ~}~%"
		     (- i 2) count (milliseconds time) (milliseconds running)
		     (milliseconds collection) (first switches) (second switches)
		     new-buffers copied
		     parts))
    (finish-output)))

(defun print-titles ()
  (format t "~&~32a ~7@a ~7@a ~7@a ~8@a ~8@a  ~a~%"
	  "ms" "p50" "p99" "worst" "p99-gc" "KB" "collections: number, mean, worst"))

;;; The column P99-GC has the updates without a garbage collection.
(defun print-case (name samples work parts)
  (let* ((times (mapcar #'sample-microseconds samples))
	 (collections (remove 0 (mapcar #'sample-collection samples)))
	 (others (loop for sample in samples
		       when (zerop (sample-collection sample))
			 collect (sample-microseconds sample))))
    (format t "~&~32a ~7,2f ~7,2f ~7,2f ~8,2f ~8d  ~d in ~d~@[, ~{~,1f, ~,1f~}~]~%"
	    name
	    (milliseconds (median times))
	    (milliseconds (quantile 99/100 times))
	    (milliseconds (reduce #'max times))
	    (if (null others) 0 (milliseconds (quantile 99/100 others)))
	    (round (median (mapcar #'sample-bytes samples)) 1024)
	    (length collections) (length samples)
	    (if (null collections)
		nil
		(list (milliseconds (/ (reduce #'+ collections)
				       (length collections)))
		      (milliseconds (reduce #'max collections)))))
    (format t "    ~{~(~a~) ~,2f~^, ~}~%"
	    (loop for (part cost) on parts by #'cddr
		  collect part
		  collect (milliseconds cost)))
    (format t "    ~{~(~a~) ~d~^, ~}~%" work)
    (finish-output)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The windows.

(defun set-display (scale)
  (let ((output (string-trim '(#\Newline)
			     (uiop:run-program
			      "swaymsg -t get_outputs -r | jq -r '.[0].name'"
			      :output :string))))
    (uiop:run-program
     (list "swaymsg" "-q" "--" "output" output "mode" "--custom"
	   (format nil "~a@~dHz" (if (= scale 2) "5120x2880" "5120x1440") *rate*)
	   "scale" (princ-to-string scale)))))

(defun settle (port entry width height scale)
  (loop repeat 200
	until (and (= scale (clim3-framebuffer:window-scale entry))
		   (= (* scale width) (clim3-framebuffer:width entry))
		   (= (* scale height) (clim3-framebuffer:height entry)))
	do (clim3-framebuffer:request-window-size port entry width height)
	   (clim3:process-events port :timeout 1/20)))

(defun load-average ()
  (first (uiop:split-string (uiop:read-file-line "/proc/loadavg"))))

(defun call-with-window (function width height scale)
  (set-display scale)
  (let* ((port (clim3:make-port :sdl))
	 (root (clim3:wrap (clim3:brick width height)))
	 (clim3:*port* port))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (settle port entry width height scale)
      (funcall function port root entry))
    (unless (clim3-ext:destroyed-p port)
      (clim3:disconnect root port)
      (clim3:destroy-port port))))

(defun measure-cases (cases width height scale)
  (call-with-window
   (lambda (port root entry)
     (format t "~&~%The window is ~d by ~d at the scale ~a, and the load is ~a.~%"
	     (clim3-framebuffer:width entry) (clim3-framebuffer:height entry)
	     (clim3-framebuffer:window-scale entry) (load-average))
     (print-titles)
     (loop for (name function) in cases
	   do (multiple-value-bind (change prepare)
		  (funcall (find-case function)
			   (lambda (zone)
			     (setf (clim3:children root) zone)
			     (clim3-framebuffer:update-entry entry))
			   entry width height)
		;; What is slow can happen only once, so this comes first.
		(when (plusp *explained-count*)
		  (format t "~&~a~%" name)
		  (explain-worst entry change prepare))
		(multiple-value-call #'print-case
		  name (measure entry change prepare)))
	      (clim3-framebuffer:handle-button-release entry 1 0)
	      (settle port entry width height scale)))
   width height scale))

(load (merge-pathnames "measure-loop.lisp" *load-truename*))
(load (merge-pathnames "measure-first-updates.lisp" *load-truename*))

(defun small-cases ()
  (remove-if-not (lambda (case) (member (second case) *small-cases*)) *cases*))

(handler-bind ((error (lambda (condition)
			(format t "~&~a~%" condition)
			(sb-debug:print-backtrace :count 30 :stream *standard-output*)
			(uiop:quit 1))))
  (cond ((equal (setting "SIZES" "no") "yes")
	 (loop for (width height scale) in '((900 640 1) (2560 1440 1)
					     (5120 1440 1)
					     (900 640 2) (2560 1440 2))
	       do (measure-cases (small-cases) width height scale)))
	(t
	 (let ((cases (remove-if-not #'wanted-p *cases* :key #'first)))
	   (unless (null cases)
	     (measure-cases cases 5120 1440 1)))
	 (loop for (name function) in *loop-cases*
	       do (when (wanted-p name)
		    (measure-loop name function 5120 1440)))
	 (when (wanted-p "first-updates")
	   (measure-first-updates 5120 1440)))))
(uiop:quit 0)
