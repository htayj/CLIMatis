;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The first updates of a window.  Buffers are allocated then, and the
;;; other cases have too many updates for that to matter.  The time from one
;;; update to the next one is between nothing and two frames, so that the
;;; window system has a different number of buffers each time.

(defparameter *window-count* 8)
(defparameter *update-count* 100)

;;; Return the time of each update, and how long it took to hand over the
;;; pixels.
(defun time-updates (entry change)
  (call-measuring-parts
   (lambda ()
     (loop with state = (sb-ext:seed-random-state 1)
	   for i below *update-count*
	   collect (let ((start (microseconds)))
		     (clrhash *costs*)
		     (funcall change i)
		     (clim3-framebuffer:update-entry entry)
		     (prog1 (cons (- (microseconds) start)
				  (gethash :handing-over *costs* 0))
		       (sleep (random (/ 2.0 *rate*) state))))))))

(defun longest-preparation ()
  (if (fboundp 'clim3-sdl::driver-longest-preparation)
      (funcall 'clim3-sdl::driver-longest-preparation clim3-sdl::*driver*)
      0))

;;; A complete collection stops the driver, so what it prepares meanwhile does
;;; not count.
(defun collect-between-preparations ()
  (let ((longest (longest-preparation)))
    (sb-ext:gc :full t)
    (sleep 1/50)
    (when (fboundp 'clim3-sdl::driver-longest-preparation)
      (funcall (fdefinition '(setf clim3-sdl::driver-longest-preparation))
	       longest clim3-sdl::*driver*))))

(defun print-first-updates (title windows)
  (let ((times (mapcar #'car (apply #'append windows)))
	(handing-over (mapcar #'cdr (apply #'append windows))))
    (format t "~&~32a~8,2f~8,2f~8,2f   ~{~,1f~^ ~}~%    handing over:~32t~8,2f~8,2f~8,2f~%"
	    title (milliseconds (median times))
	    (milliseconds (quantile 99/100 times))
	    (milliseconds (reduce #'max times))
	    (loop for window in windows
		  collect (milliseconds (reduce #'max window :key #'car)))
	    (milliseconds (median handing-over))
	    (milliseconds (quantile 99/100 handing-over))
	    (milliseconds (reduce #'max handing-over)))))

(defun measure-first-updates (width height)
  (let ((fresh '())
	(changed '()))
    (loop repeat *window-count*
	  do (call-with-window
	      (lambda (port root entry)
		(declare (ignore port))
		(let* ((background (clim3:opaque (clim3:make-color 1 1 1)))
		       (change (caret-in-a-page
				(lambda (zone)
				  (setf (clim3:depth background) 2000)
				  (setf (clim3:children root)
					(clim3:pile* zone background))
				  (clim3-framebuffer:update-entry entry))
				entry width height)))
		  (collect-between-preparations)
		  (push (time-updates entry change) fresh)
		  (setf (clim3:children root)
			(clim3:opaque (clim3:make-color 1/2 1/2 1)))
		  (clim3-framebuffer:update-entry entry)
		  (sleep 1/10)
		  (setf change
			(caret-in-a-page
			 (lambda (zone)
			   (setf (clim3:children root) zone)
			   (clim3-framebuffer:update-entry entry))
			 entry width height))
		  (collect-between-preparations)
		  (push (time-updates entry change) changed)))
	      width height 1))
    (format t "~&~%The first ~d updates of ~d windows, ~d frames a second, load ~a~%~
	       ms~32t     p50     p99   worst   worst of each window~%"
	    *update-count* *window-count* *rate* (load-average))
    (print-first-updates "after opening the window" (reverse fresh))
    (print-first-updates "after everything has changed" (reverse changed))
    (format t "The driver prepared for at most ~,2f ms at a time.~%"
	    (* 1000 (longest-preparation)))))
