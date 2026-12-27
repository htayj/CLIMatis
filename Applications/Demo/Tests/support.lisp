(cl:in-package #:clim3-demo-test)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding zones.  These functions are for the functions in :CALL
;;; events.

;;; Return the pixel in the window that shows the position HPOS, VPOS of
;;; ZONE as two values.
(defun zone-origin (zone &optional (hpos 0) (vpos 0))
  (loop for parent = (clim3-ext:parent zone)
	while (clim3:zone-p parent)
	do (let ((scale (clim3-ext:child-scale parent)))
	     (setf hpos (* scale (+ hpos (clim3:hpos zone)))
		   vpos (* scale (+ vpos (clim3:vpos zone)))
		   zone parent))
	finally (when (null parent)
		  (error "The zone is not in the window."))
		(return (values (floor hpos) (floor vpos)))))

;;; Return an event that clicks on the center of ZONE.
(defun click-on (zone)
  (multiple-value-bind (hpos vpos)
      (zone-origin zone (floor (clim3:width zone) 2)
		   (floor (clim3:height zone) 2))
    `(:click ,hpos ,vpos)))

;;; Return a list of the zones in the window that satisfy PREDICATE.
(defun find-zones-if (predicate)
  (let ((result '()))
    (labels ((traverse (zone)
	       (when (funcall predicate zone)
		 (push zone result))
	       (clim3-ext:map-over-children #'traverse zone)))
      (traverse (clim3-framebuffer:zone (script-entry *script-port*))))
    (nreverse result)))

;;; Return a list of the zones inside ZONE that are instances of CLASS.
(defun zones-inside (zone class)
  (let ((result '()))
    (labels ((traverse (child)
	       (when (typep child class)
		 (push child result))
	       (clim3-ext:map-over-children #'traverse child)))
      (clim3-ext:map-over-children #'traverse zone))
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
;;; Support for demos that have a producer and a FOLLOW-SCROLL.

;;; Return an event that calls posted functions until PREDICATE returns
;;; true for the demo.  After a producer has been replaced, some calls
;;; that no longer do anything can remain, so the number of calls would
;;; not say much.
(defun run-until (predicate)
  (labels ((next (demo)
	     (if (funcall predicate demo)
		 nil
		 `((:run-posted 1) (:call ,#'next)))))
    `(:call ,#'next)))

;;; Return the number of threads that demos have started and that have
;;; not ended.
(defun producer-count ()
  (count "CLIM3 demo producer" (bt:all-threads)
	 :key #'bt:thread-name :test #'equal))

;;; Return an event that calls FUNCTION with the demo and ignores what
;;; it returns.
(defun check (function)
  `(:call ,(lambda (demo) (funcall function demo) nil)))

(defun check-producers (count)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (= count (producer-count))))))

;;; Check that the threads of the demo end, no matter how it is left.
(defun check-threads-end (name restart)
  (let ((steps `((:run-posted 5) ,(check-producers 1))))
    (dolist (ending '(((:close))
		      ((:key :left :meta) (:key #\q :control))
		      ;; The script ends while the demo is running.
		      ()))
      (run-script name (append steps ending))
      (is (= 0 (producer-count))))
    (run-script name `(,@steps
		       ,(click-event restart)
		       ,@steps
		       (:key :left :meta)
		       ,(check-producers 0)
		       ,(click-event `(clim3-demo:start ,name))
		       ,@steps))
    (is (= 0 (producer-count)))))

;;; Return an event that clicks on the zone that triggers ACTION.
(defun click-event (action)
  `(:call ,(lambda (demo)
	     (declare (ignore demo))
	     (list (click-action action)))))

;;; Return an event that drags the bar of a control by DISTANCE pixels.
;;; FIND is called with the demo and returns the control.
(defun drag-bar-event (find distance &key (release-p t))
  `(:call ,(lambda (demo)
	     (let* ((control (funcall find demo))
		    (there (rest (click-on
				  (clim3:children
				   (clim3-gadgets:track control))))))
	       (destructuring-bind (hpos vpos) there
		 `((:move ,hpos ,vpos)
		   (:press 1)
		   ,(if (eq (clim3-gadgets:orientation control) :vertical)
			`(:move ,hpos ,(+ vpos distance))
			`(:move ,(+ hpos distance) ,vpos))
		   ,@(if release-p '((:release 1)) '())))))))

;;; Return the first scrollbar in the window for ORIENTATION.
(defun find-scrollbar (orientation)
  (or (first (find-zones-if
	      (lambda (zone)
		(and (typep zone 'clim3-gadgets:draggable-scrollbar)
		     (eq (clim3-gadgets:orientation zone) orientation)))))
      (error "There is no ~(~a~) scrollbar." orientation)))

;;; Check that the window shows a bar that is shorter than its track, and
;;; that is at the start of it.
(defun check-bar-is-visible (orientation)
  (let* ((track (clim3-gadgets:track (find-scrollbar orientation)))
	 (bar (clim3:children track))
	 (frame (current-frame)))
    (flet ((pixel-in (zone hpos vpos)
	     (multiple-value-call #'pixel frame
	       (zone-origin zone hpos vpos))))
      (let ((hmiddle (floor (clim3:width track) 2))
	    (vmiddle (floor (clim3:height track) 2)))
	(is (/= (pixel-in bar (floor (clim3:width bar) 2)
			  (floor (clim3:height bar) 2))
		(if (eq orientation :vertical)
		    (pixel-in track hmiddle (- (clim3:height track) 2))
		    (pixel-in track (- (clim3:width track) 2) vmiddle))))))))

;;; Return a list of events that check that there is something to scroll,
;;; and that the bar can be seen and dragged from one end to the other.
(defun scrollbar-events (orientation)
  (flet ((drag (distance)
	   (drag-bar-event (lambda (demo)
			     (declare (ignore demo))
			     (find-scrollbar orientation))
			   distance))
	 (check-position (function)
	   (check (lambda (demo)
		    (declare (ignore demo))
		    (let ((control (find-scrollbar orientation)))
		      (is (= (funcall function
				      (clim3-gadgets::scroll-limit control))
			     (clim3-gadgets::scroll-position control))))))))
    (list (drag -2000)
	  (check-position (constantly 0))
	  (check (lambda (demo)
		   (declare (ignore demo))
		   (is (plusp (clim3-gadgets::scroll-limit
			       (find-scrollbar orientation))))
		   (check-bar-is-visible orientation)))
	  (drag 2000)
	  (check-position #'identity))))

;;; Return a list of events that check that the keys that are usual for that
;;; move the view, in which not everything fits.
(defun view-key-events ()
  (labels ((check-position (function)
	     (check (lambda (demo)
		      (let ((scroller (clim3-demo:follower demo)))
			(is (funcall function
				     (clim3-ext:scroll-position scroller :vertical)
				     (clim3-ext:scroll-limit scroller :vertical)))))))
	   (at-start-p (position limit)
	     (and (plusp limit) (= position 0)))
	   (at-end-p (position limit)
	     (and (plusp limit) (= position limit)))
	   (away-p (position limit)
	     (declare (ignore limit))
	     (plusp position)))
    (list '(:key :home) (check-position #'at-start-p)
	  '(:key :down) (check-position #'away-p)
	  '(:key :up) (check-position #'at-start-p)
	  '(:key :page-down) (check-position #'away-p)
	  '(:key :page-up) (check-position #'at-start-p)
	  '(:key :end) (check-position #'at-end-p))))

;;; Return the vertical position in the window of the last row, relative
;;; to the position for which it touches the bottom of the view.
(defun last-row-distance (demo)
  (let* ((scroller (clim3-demo:follower demo))
	 (rows (clim3-demo:rows-of scroller))
	 (row (clim3:find-zone rows (1- (clim3:zone-count rows)))))
    (- (+ (clim3:vpos (clim3-demo:contents-of scroller))
	  (clim3:offset row) (clim3:height row))
       (clim3:height scroller))))

;;; Return events that drag from the start of the last text but one to the end
;;; of the last one, and check what is marked then.
(defun mark-last-texts-events ()
  (let ((expected nil))
    (list
     `(:call
       ,(lambda (demo)
	  (let* ((rows (clim3-demo:rows-of (clim3-demo:follower demo)))
		 (texts (loop for i below (clim3:zone-count rows)
			      collect (clim3-ext:output-content
				       (clim3:find-zone rows i))))
		 (end (position nil texts :test-not #'eq :from-end t))
		 (start (position nil texts :test-not #'eq :from-end t :end end))
		 (first (elt texts start))
		 (last (elt texts end)))
	    (setf expected
		  (format nil "~{~a~^~%~}"
			  (loop for text in (subseq texts start (1+ end))
				collect (if (null text)
					    ""
					    (clim3-text:line-string text)))))
	    (multiple-value-bind (left top) (zone-origin first)
	      (multiple-value-bind (hpos vpos) (zone-origin last)
		`((:move ,left ,(+ top 2))
		  (:press 1)
		  (:move ,(+ hpos (clim3:width last) -1)
			 ,(+ vpos (clim3:height last) -2))
		  (:release 1)))))))
     '(:snapshot "marked")
     (check (lambda (demo)
	      (is (equal expected
			 (clim3:output-selection-string
			  (clim3-demo:contents-of
			   (clim3-demo:follower demo))))))))))

;;; Return the pixels of the part of the view that the notice never
;;; covers.
(defun upper-view-pixels (demo)
  (let ((scroller (clim3-demo:follower demo))
	(frame (current-frame)))
    (multiple-value-bind (hpos vpos) (zone-origin scroller)
      (loop for v from vpos below (+ vpos (- (clim3:height scroller) 80))
	    collect (loop for h from hpos
			    below (+ hpos (clim3:width scroller))
			  collect (pixel frame h v))))))

(defun find-notice ()
  (find-zones-if (lambda (zone)
		   (and (typep zone 'clim3:action)
			(eq (clim3:action zone) 'clim3-demo:jump-to-bottom)))))

(defun follow-scrollbar (demo)
  (declare (ignore demo))
  (first (find-zones-if
	  (lambda (zone) (typep zone 'clim3-gadgets:draggable-scrollbar)))))

;;; Check that the bar can be dragged while rows arrive: up locks the
;;; view, and down to the end follows again.  The events START fill the
;;; view, and the events ARRIVALS add rows.
(defun check-bar-of-follower (name start arrivals)
  (let ((position nil))
    (flet ((check-following (expected)
	     (check (lambda (demo)
		      (is (eq expected (clim3-demo:following-p
					(clim3-demo:follower demo)))))))
	   (check-position (function)
	     (check (lambda (demo)
		      (funcall function
			       (clim3-ext:scroll-position
				(clim3-demo:follower demo) :vertical))))))
      (run-script
       name
       `(,@start
	 ,(check-following t)
	 ,(drag-bar-event #'follow-scrollbar -60 :release-p nil)
	 ,(check-following nil)
	 ,(check-position (lambda (new) (setf position new)))
	 ,@arrivals
	 (:snapshot "bar-held")
	 ,(check-following nil)
	 ,(check-position (lambda (new) (is (= position new))))
	 (:move 880 2000)
	 ,(check-following t)
	 ,@arrivals
	 (:release 1)
	 ,@arrivals
	 (:snapshot "bar-at-the-end")
	 ,(check-following t)
	 ,(check (lambda (demo) (is (= 0 (last-row-distance demo))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Suites.  There is one for the application itself and one for each
;;; demo.

(def-suite :clim3-demo)

(defparameter *suites*
  '((:core)
    (:boxes clim3-demo-boxes:boxes)
    (:table clim3-demo-table:table)
    (:panes clim3-demo-panes:panes)
    (:scrolling clim3-demo-scrolling:scrolling)
    (:colors clim3-demo-colors:colors)
    (:shapes clim3-demo-shapes:shapes)
    (:chart clim3-demo-chart:chart)
    (:images clim3-demo-images:images)
    (:text clim3-demo-text:text)
    (:scaling clim3-demo-scaling:scaling)
    (:transcript clim3-demo-transcript:transcript)
    (:events clim3-demo-events:events)
    (:gadgets clim3-demo-gadgets:gadgets)
    (:menus clim3-demo-menus:menus)
    (:fields clim3-demo-fields:fields)
    (:presentations clim3-demo-presentations:presentations)
    (:typed-input clim3-demo-typed-input:typed-input)
    (:typeout clim3-demo-typeout:typeout)
    (:dialogs clim3-demo-dialogs:dialogs)
    (:booking clim3-demo-booking:booking)
    (:calculator clim3-demo-calculator:calculator)
    (:fifteen clim3-demo-fifteen:fifteen)
    (:pegs clim3-demo-pegs:pegs)
    (:stream clim3-demo-stream:stream)
    (:chat clim3-demo-chat:chat)))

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
			      (is (typep demo name))
			      nil))
		   '(:key :left :meta)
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

;;; In a window that is much wider than the demo, what the demo shows is in
;;; the middle, and not wider than it says.
(defun check-width (name)
  (run-script
   name
   `(,(check
       (lambda (demo)
	 (let* ((width (clim3-demo:page-width demo))
		(zone (find-if (lambda (zone) (= width (clim3:width zone)))
			       (zones-inside (clim3-demo::content
					      clim3:*application*)
					     t))))
	   (is (not (null zone)) "Nothing is ~d pixels wide." width)
	   (unless (null zone)
	     (is (= (floor (- 5120 width) 2) (zone-origin zone))))))))
   :width 5120 :height 1440))

;;; The first zone that has the focus, either from the start or after the tab
;;; key, is not the button for leaving the demo, unless there is no other one.
(defun check-first-tab (name)
  (run-script
   name
   `((:call ,(lambda (demo)
	       (declare (ignore demo))
	       (if (null (clim3:focused-zone
			  (clim3-framebuffer:zone (script-entry *script-port*))))
		   '((:key #\Tab))
		   '())))
     ,(check
       (lambda (demo)
	 (declare (ignore demo))
	 (let ((root (clim3-framebuffer:zone (script-entry *script-port*)))
	       (zones (remove-if-not #'clim3:accepts-focus-p
				     (find-zones-if
				      (lambda (zone)
					(typep zone 'clim3:focusable)))))
	       (back (find-action-zone 'clim3-demo:back)))
	   (is (not (null (clim3:focused-zone root))))
	   (is (or (null (rest zones))
		   (not (eq back (clim3:focused-zone root)))))))))))

(defun check-dimmed (action expected)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (is (eq expected
		   (not (clim3-gadgets:active-p (find-action-zone action))))
	       "The button for ~s should~:[ not~;~] be dimmed."
	       action expected))))

;;; Check that the button for ACTION is dimmed after it was clicked on
;;; COUNT times, and that the one for the opposite is not.
(defun check-limit (name action opposite count)
  (run-script name
	      `(,(check-dimmed action nil)
		,@(loop repeat count collect (click-event action))
		,(check-dimmed action t)
		,(check-dimmed opposite nil)
		(:snapshot "limit"))))

;;; Return the part of the width of ZONE that no zone around it cuts off.
(defun visible-width (zone)
  (let* ((left (zone-origin zone))
	 (right (+ left (clim3:width zone))))
    (loop for parent = (clim3-ext:parent zone)
	    then (clim3-ext:parent parent)
	  while (clim3:zone-p parent)
	  do (let ((parent-left (zone-origin parent)))
	       (setf left (max left parent-left))
	       (setf right (min right (+ parent-left (clim3:width parent))))))
    (max 0 (- right left))))

(defun check-not-cut (&rest strings)
  (check (lambda (demo)
	   (declare (ignore demo))
	   (dolist (string strings)
	     (let ((zones (find-zones-if
			   (lambda (zone)
			     (and (typep zone 'clim3-text:text)
				  (equal string (clim3-text:chars zone)))))))
	       (is (not (null zones)) "The text ~s is not shown." string)
	       (dolist (zone zones)
		 (is (<= (clim3:natural-size zone) (visible-width zone))
		     "The text ~s is cut off." string)))))))

;;; Return true if ZONE shows text itself.  Its natural height is what the
;;; text needs.
(defun shows-text-p (zone)
  (typecase zone
    (clim3-text:text (plusp (length (clim3-text:chars zone))))
    ((or clim3-text::row clim3-gadgets::edit-line) t)
    (t nil)))

;;; Return how much of the height that ZONE needs is in view.  The second
;;; value is how much of it would be if only the window and zones that scroll
;;; could cut something off.
(defun heights-in-view (zone)
  (let* ((needed (clim3-layout::height-for-width zone (clim3:width zone)))
	 (top 0)
	 (bottom (min needed (clim3:height zone)))
	 (free-top 0)
	 (free-bottom needed)
	 (factor 1))
    (loop for child = zone then parent
	  for parent = (clim3-ext:parent child)
	  while (clim3:zone-p parent)
	  do (let ((scale (clim3-ext:child-scale parent)))
	       (flet ((in-parent (position)
			(* scale (+ position (clim3:vpos child)))))
		 (setf factor (* factor scale)
		       top (max 0 (in-parent top))
		       bottom (min (clim3:height parent) (in-parent bottom))
		       free-top (in-parent free-top)
		       free-bottom (in-parent free-bottom))
		 (when (or (not (clim3:zone-p (clim3-ext:parent parent)))
			   (and (typep parent 'clim3-ext:scroll-mixin)
				(clim3-ext:scrollable-p parent :vertical)))
		   (setf free-top (max 0 free-top)
			 free-bottom (min (clim3:height parent)
					  free-bottom))))))
    (values (/ (max 0 (- bottom top)) factor)
	    (/ (max 0 (- free-bottom free-top)) factor))))

(defun pressed-p (zone)
  (and (shows-text-p zone)
       (not (null (clim3:height zone)))
       (plusp (clim3:width zone))
       (plusp (visible-width zone))
       (multiple-value-bind (height free-height) (heights-in-view zone)
	 (< height free-height))))

;;; What is in a zone without a height has no layout.  Return true if ZONE has
;;; text that is not visible for that reason, although ZONE needs some height.
(defun vanished-p (zone)
  (and (eql (clim3:height zone) 0)
       (plusp (clim3:width zone))
       (not (typep zone 'clim3-ext:scroll-mixin))
       (plusp (clim3-layout::height-for-width zone (clim3:width zone)))
       (or (shows-text-p zone)
	   (some #'shows-text-p (zones-inside zone t)))))

;;; Return the zones in the window whose text is lower than it has to be.  A
;;; zone inside another one of them is not among them.
(defun pressed-zones ()
  (let ((result '()))
    (labels ((traverse (zone)
	       (if (or (vanished-p zone) (pressed-p zone))
		   (push zone result)
		   (clim3-ext:map-over-children #'traverse zone))))
      (traverse (clim3-framebuffer:zone (script-entry *script-port*))))
    (nreverse result)))

(defun describe-pressed-zone (zone)
  (multiple-value-bind (height free-height) (heights-in-view zone)
    (format nil "~s has ~,1f of ~,1f"
	    (clim3-ext:zone-copy-text zone) height free-height)))

;;; These demos need a higher window than the one in this picture.
(defparameter *pictures-with-pressed-texts*
  '((:launcher "320x240")
    (:boxes "320x240")
    (:colors "320x240")
    (:shapes "320x240")
    (:chart "320x240")
    (:images "320x240")
    (:text "320x240")
    (:gadgets "320x240")
    (:fields "320x240")
    (:presentations "320x240")
    (:calculator "320x240")
    (:fifteen "320x240")))

(defun check-no-text-is-pressed (demo-name snapshot-name)
  (let ((zones (pressed-zones))
	(picture (list (or demo-name :launcher) snapshot-name)))
    (if (member picture *pictures-with-pressed-texts*
		:test (lambda (picture1 picture2)
			(every #'string= picture1 picture2)))
	(is (not (null zones))
	    "No text is too low in the picture ~{~(~a~) ~a~} any more."
	    picture)
	(is (null zones)
	    "Texts are too low in the picture ~{~(~a~) ~a~}, ~d in all: ~{~a~^, ~}"
	    picture (length zones)
	    (mapcar #'describe-pressed-zone
		    (subseq zones 0 (min 5 (length zones))))))))

;;; Define the tests that every demo must pass, in the current suite.
(defmacro define-standard-tests (demo-name)
  (flet ((test-name (suffix)
	   (intern (format nil "~a.~a" demo-name suffix)
		   '#:clim3-demo-test)))
    `(progn
       (test ,(test-name '#:launch) (check-launch ',demo-name))
       (test ,(test-name '#:sizes) (check-sizes ',demo-name))
       (test ,(test-name '#:width) (check-width ',demo-name))
       (test ,(test-name '#:first-tab) (check-first-tab ',demo-name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Running the tests.

;;; Run the tests of SUITE, which is a list of the name of a suite and
;;; the name of a demo.  Return true if they pass, and if they run
;;; every command of the demo.
(defun run-suite (suite)
  (destructuring-bind (suite-name &optional demo-name) suite
    (let* ((*commands-run* '())
	   (passed (multiple-value-bind (results complete-p)
		       (clim3-test-guard:run-tests suite-name)
		     (and (explain! results) complete-p))))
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

;;; Say how often the checking mode could compare a window.  Return true
;;; unless it is on and could do that for fewer than nine of ten updates.
(defun print-check-counts (suite-name)
  (let* ((counts clim3-framebuffer::*check-counts*)
	 (compared (getf counts :compared 0))
	 (updates (loop for (nil count) on counts by #'cddr sum count)))
    (when clim3-ext:*check-noted-changes-p*
      (format t "~&DEMO-CHECKS ~(~a~)~@{ ~(~a~)=~d~}~%" suite-name
	      :compared compared
	      :marks-left (getf counts :marks-left 0)
	      :other-answers (getf counts :other-answers 0)
	      :marks-not-believed (getf counts :marks-not-believed 0)))
    (or (not clim3-ext:*check-noted-changes-p*)
	(and (plusp compared) (>= (* 10 compared) (* 9 updates))))))

;;; Run the tests of the suite with the name NAME, which is a string.
;;; Return true if they pass and, with the checking mode, if that could
;;; compare enough.
(defun main (name)
  (let ((suite (find name *suites* :key #'first :test #'string-equal)))
    (cond ((null suite)
	   (format t "~&There is no suite with the name ~a.~%" name)
	   nil)
	  (t
	   (let ((passed (run-suite suite)))
	     (cond ((print-check-counts (first suite)) passed)
		   (t
		    (format t "~&Too few updates could be compared.~%")
		    nil)))))))

(defun suite-names ()
  (mapcar #'first *suites*))
