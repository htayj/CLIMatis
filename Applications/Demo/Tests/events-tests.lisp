(in-package #:clim3-demo-test)

(in-suite :events)

(define-standard-tests clim3-demo-events:events)

(defun find-listeners ()
  (find-zones-if (lambda (zone) (typep zone 'clim3-demo-events::listener))))

(defun move-to (zone)
  (list :move (second (click-on zone)) (third (click-on zone))))

(defun find-texts (string)
  (find-zones-if (lambda (zone)
		   (and (typep zone 'clim3-text::text)
			(search string (clim3-text::chars zone))))))

;;; Keystrokes and button presses are logged, with their modifiers,
;;; and the log can be cleared.
(test events.log
  (run-script
   'clim3-demo-events:events
   `((:key #\a :control)
     (:key :left)
     (:call ,(lambda (demo)
	       (is (equal '(("Key" (:left)) ("Key" (#\a :control)))
			  (clim3-demo-events::entries demo)))
	       (is (= 1 (length (find-texts "Control-a"))))
	       (append (list (move-to (first (find-listeners))))
		       '((:press 1 :shift) (:release 1) (:press 4) (:press 5)
			 (:press 6) (:press 7)))))
     (:snapshot "log")
     (:call ,(lambda (demo)
	       (is (equal '(("Wheel" (1 0))
			    ("Wheel" (-1 0))
			    ("Wheel" (0 1))
			    ("Wheel" (0 -1))
			    ("Button release" (:button-1))
			    ("Button press" (:button-1 :shift)))
			  (subseq (clim3-demo-events::entries demo) 0 6)))
	       (list (click-action 'clim3-demo-events::clear-log))))
     (:call ,(lambda (demo)
	       (is (null (clim3-demo-events::entries demo)))
	       (is (null (find-texts "Key")))
	       nil)))))

(test events.log-is-bounded
  (run-script
   'clim3-demo-events:events
   `(,@(loop repeat 70 collect '(:key #\x))
     (:key #\y)
     (:call ,(lambda (demo)
	       (let ((entries (clim3-demo-events::entries demo)))
		 (is (= clim3-demo-events::*log-size* (length entries)))
		 (is (equal '("Key" (#\y)) (first entries))))
	       nil)))))

(test events.old-entries-can-be-reached
  (run-script
   'clim3-demo-events:events
   `(,@(loop repeat 60 collect '(:key #\x))
     (:snapshot "long-log")
     ,@(scrollbar-events :vertical))))

;;; Each tile is lit exactly while the pointer is inside it, and so is
;;; the ground that is visible between the tiles.
(test events.lights
  (let ((lit (color-pixel clim3-demo-events::*lit-color*))
	(dark (color-pixel clim3-demo-events::*tile-color*)))
    (flet ((check (zone expected)
	     `(:call ,(lambda (demo)
			(declare (ignore demo))
			(destructuring-bind (hpos vpos) (rest (move-to zone))
			  (is (= expected (pixel (current-frame) hpos vpos))))
			nil))))
      (run-script
       'clim3-demo-events:events
       `((:call
	  ,(lambda (demo)
	     (declare (ignore demo))
	     (let ((tiles (remove clim3-demo-events::*lit-color*
				  (find-listeners)
				  :test-not #'eq
				  :key #'clim3-demo-events::lit-color)))
	       (is (= 16 (length tiles)))
	       (append (loop for tile in tiles
			     collect (check tile dark)
			     collect (move-to tile)
			     collect (check tile lit)
			     collect '(:move 0 0)
			     collect (check tile dark)))))))))))

;;; The position shown is relative to the pad.
(test events.position
  (run-script
   'clim3-demo-events:events
   `((:call
      ,(lambda (demo)
	 (declare (ignore demo))
	 (let ((pad (first (find-zones-if
			    (lambda (zone) (typep zone 'clim3:motion))))))
	   (multiple-value-bind (hpos vpos) (zone-origin pad)
	     `((:move ,(+ hpos 7) ,(+ vpos 11))
	       (:call ,(lambda (demo)
			 (declare (ignore demo))
			 (is (= 1 (length (find-texts "Pointer: 7, 11"))))
			 (is (null (find-texts "outside")))
			 nil))
	       (:move ,(1- hpos) ,vpos)
	       (:call ,(lambda (demo)
			 (declare (ignore demo))
			 (is (= 1 (length (find-texts
					   "Pointer: -1, 0 (outside"))))
			 nil))))))))))

(test events.names
  (loop for (event text) in '(((#\a :control) "Control-a")
			      ((#\Space :shift) "Shift-Space")
			      ((:page-up) "Page-Up")
			      ((:button-1 :shift) "Shift-Button-1")
			      ((0 -1 :control) "Control-0, -1"))
	do (is (string= text (clim3-demo-events::event-text event))))
  (is (= 1 (length (clim3-demo-events::event-text '(#\LATIN_SMALL_LETTER_E_WITH_ACUTE))))))
