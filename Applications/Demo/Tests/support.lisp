(cl:in-package #:clim3-demo-test)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding zones.  These functions are for the functions in :CALL
;;; events.

;;; Return the position of ZONE in the window as two values.
(defun zone-origin (zone)
  (loop with hpos = 0
	with vpos = 0
	for parent = (clim3-ext:parent zone)
	while (clim3:zone-p parent)
	do (incf hpos (clim3:hpos zone))
	   (incf vpos (clim3:vpos zone))
	   (setf zone parent)
	finally (when (null parent)
		  (error "The zone is not in the window."))
		(return (values hpos vpos))))

;;; Return an event that clicks on the center of ZONE.
(defun click-on (zone)
  (multiple-value-bind (hpos vpos) (zone-origin zone)
    `(:click ,(+ hpos (floor (clim3:width zone) 2))
	     ,(+ vpos (floor (clim3:height zone) 2)))))

;;; Return a list of the zones in the window that satisfy PREDICATE.
(defun find-zones-if (predicate)
  (let ((result '()))
    (labels ((traverse (zone)
	       (when (funcall predicate zone)
		 (push zone result))
	       (clim3-ext:map-over-children #'traverse zone)))
      (traverse (clim3-framebuffer:zone (script-entry *script-port*))))
    (nreverse result)))

;;; Return the first zone in the window that triggers ACTION.
(defun find-action-zone (action)
  (or (first (find-zones-if
	      (lambda (zone)
		(and (typep zone 'clim3:action)
		     (equal (clim3:action zone) action)))))
      (error "No zone triggers the action ~s." action)))

(defun click-action (action)
  (click-on (find-action-zone action)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Pixels.

(defun pixel (pixels hpos vpos)
  (aref pixels vpos hpos))

;;; Return the pixel that painting with COLOR gives.
(defun color-pixel (color)
  (logior (ash (round (* 255 (clim3:red color))) 16)
	  (ash (round (* 255 (clim3:green color))) 8)
	  (round (* 255 (clim3:blue color)))))

;;; Return the number of pixels that are equal to RGB, either in all
;;; of PIXELS or only in the part that ZONE occupies.
(defun count-pixels (pixels rgb &optional zone)
  (multiple-value-bind (hstart vstart)
      (if (null zone) (values 0 0) (zone-origin zone))
    (loop with height = (array-dimension pixels 0)
	  with width = (array-dimension pixels 1)
	  for v from (max 0 vstart)
	    below (if (null zone)
		      height
		      (min height (+ vstart (clim3:height zone))))
	  sum (loop for h from (max 0 hstart)
		      below (if (null zone)
				width
				(min width (+ hstart (clim3:width zone))))
		    count (= rgb (aref pixels v h))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Suites.  There is one for the application itself and one for each
;;; demo.

(def-suite :clim3-demo)

(defparameter *suites*
  '((:core)
    (:boxes clim3-demo-boxes:boxes)
    (:table clim3-demo-table:table)
    (:scrolling clim3-demo-scrolling:scrolling)
    (:colors clim3-demo-colors:colors)
    (:shapes clim3-demo-shapes:shapes)
    (:images clim3-demo-images:images)
    (:text clim3-demo-text:text)
    (:transcript clim3-demo-transcript:transcript)
    (:events clim3-demo-events:events)
    (:calculator clim3-demo-calculator:calculator)
    (:fifteen clim3-demo-fifteen:fifteen)
    (:pegs clim3-demo-pegs:pegs)))

(loop for (suite) in *suites*
      do (make-suite suite :in :clim3-demo))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tests that every demo must pass.

;;; Start the demo by clicking on its button in the launcher and leave
;;; it again, twice.
(defun check-launch (name)
  (let ((frames '()))
    (flet ((visit ()
	     (list `(:call ,(lambda (demo)
			      (is (null demo))
			      (list (click-action `(clim3-demo:start ,name)))))
		   `(:call ,(lambda (demo)
			      (is (typep demo name))
			      (push (current-frame) frames)
			      nil))
		   '(:move 0 0)
		   '(:key #\Esc)
		   `(:call ,(lambda (demo)
			      (is (null demo))
			      (is (eq clim3:*button-handler*
				      clim3:*null-button-handler*))
			      nil)))))
      (run-script nil (append (visit) (visit)))
      (is (= 2 (length frames)))
      (is (equalp (first frames) (second frames))))))

;;; Show the demo in windows of different sizes, and then change the
;;; size of a window that already exists.
(defun check-sizes (name)
  (let ((frames
	  (loop for (width height) in '((900 640) (320 240) (1600 1000))
		collect (run-script
			 name
			 `((:snapshot ,(format nil "~dx~d" width height)))
			 :width width :height height))))
    (loop for (frame . rest) on frames
	  do (is (notany (lambda (other) (equalp frame other)) rest)))
    (is (equalp (second frames)
		(run-script name '((:resize 320 240)))))))

;;; Define the tests that every demo must pass, in the current suite.
(defmacro define-standard-tests (demo-name)
  (flet ((test-name (suffix)
	   (intern (format nil "~a.~a" demo-name suffix)
		   '#:clim3-demo-test)))
    `(progn
       (test ,(test-name '#:launch) (check-launch ',demo-name))
       (test ,(test-name '#:sizes) (check-sizes ',demo-name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Running the tests.

;;; Run the tests of SUITE, which is a list of the name of a suite and
;;; the name of a demo.  Return true if they pass, and if they run
;;; every command of the demo.
(defun run-suite (suite)
  (destructuring-bind (suite-name &optional demo-name) suite
    (let* ((*commands-run* '())
	   (results (run suite-name))
	   (passed (results-status results)))
      (explain! results)
      (cond ((or (null demo-name)
		 (not (member demo-name clim3-demo:*demos*)))
	     passed)
	    (t
	     (let ((missing (set-difference
			     (clim3-demo:commands
			      (allocate-instance (find-class demo-name)))
			     *commands-run*)))
	       (unless (null missing)
		 (format t "~&No test runs the commands ~{~s~^, ~}.~%"
			 missing))
	       (and passed (null missing))))))))

;;; Run the tests of the suite with the name NAME, which is a string.
;;; Return true if they pass.
(defun main (name)
  (let ((suite (find name *suites* :key #'first :test #'string-equal)))
    (cond ((null suite)
	   (format t "~&There is no suite with the name ~a.~%" name)
	   nil)
	  (t
	   (run-suite suite)))))

(defun suite-names ()
  (mapcar #'first *suites*))
