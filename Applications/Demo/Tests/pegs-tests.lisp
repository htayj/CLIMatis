(in-package #:clim3-demo-test)

(in-suite :pegs)

(define-standard-tests clim3-demo-pegs:pegs)

(defun peg-spot (demo row column)
  (clim3-demo-pegs::spot-at (clim3-demo-pegs::board demo) row column))

(defun find-spot-zone (spot)
  (first (find-zones-if
	  (lambda (zone)
	    (and (typep zone 'clim3-demo-pegs::spot-zone)
		 (eq spot (clim3:gem zone)))))))

;;; Return a list that says for each spot whether it is occupied.
(defun peg-positions (demo)
  (mapcar #'clim3-demo-pegs::occupied-p
	  (clim3-demo-pegs::spots (clim3-demo-pegs::board demo))))

(defun click-spot (row column)
  `(:call ,(lambda (demo)
	     (list (click-on (find-spot-zone (peg-spot demo row column)))))))

(defun point-at-spot (row column)
  `(:call ,(lambda (demo)
	     (list (list* :move
			  (rest (click-on
				 (find-spot-zone (peg-spot demo row column)))))))))

(defun check-pegs (function)
  `(:call ,(lambda (demo) (funcall function demo) nil)))

(defun highlighted-p ()
  (plusp (count-pixels (current-frame)
		       (color-pixel clim3-demo-pegs::*highlight-color*))))

(defun set-pegs (demo positions)
  (dolist (spot (clim3-demo-pegs::spots (clim3-demo-pegs::board demo)))
    (setf (clim3-demo-pegs::occupied-p spot)
	  (not (null (member (list (clim3-demo-pegs::row spot)
				   (clim3-demo-pegs::column spot))
			     positions :test #'equal)))))
  (clim3-demo-pegs::show-board demo))

(test pegs.initial-board
  (let ((board (clim3-demo-pegs::make-board)))
    (is (= 33 (length (clim3-demo-pegs::spots board))))
    (is (= 32 (clim3-demo-pegs::peg-count board)))
    (is (= 4 (count-if (lambda (spot) (clim3-demo-pegs::targets board spot))
		       (clim3-demo-pegs::spots board))))))

;;; A jump moves one peg and removes the one in the middle, and it can
;;; be undone.
(test pegs.jump-and-undo
  (let ((before nil))
    (run-script
     'clim3-demo-pegs:pegs
     `(,(check-pegs (lambda (demo) (setf before (peg-positions demo))))
       ,(click-spot 3 1)
       (:snapshot "selected")
       ,(click-spot 3 3)
       (:snapshot "jumped")
       ,(check-pegs
	 (lambda (demo)
	   (is (not (clim3-demo-pegs::occupied-p (peg-spot demo 3 1))))
	   (is (not (clim3-demo-pegs::occupied-p (peg-spot demo 3 2))))
	   (is (clim3-demo-pegs::occupied-p (peg-spot demo 3 3)))
	   (is (= 31 (count t (peg-positions demo))))
	   (is (= 1 (length (find-texts "31 pegs left"))))))
       (:key #\u)
       ,(check-pegs (lambda (demo) (is (equal before (peg-positions demo)))))
       (:key #\u)
       ,(check-pegs (lambda (demo) (is (equal before (peg-positions demo)))))
       ,(click-spot 1 3)
       ,(click-spot 3 3)
       (:call ,(lambda (demo)
		 (is (= 31 (count t (peg-positions demo))))
		 (list (click-action 'clim3-demo-pegs::new-game))))
       ,(check-pegs
	 (lambda (demo)
	   (is (equal before (peg-positions demo)))
	   (is (null (clim3-demo-pegs::history demo)))))))))

;;; Before a peg is selected, exactly the pegs that can jump are
;;; highlighted.  Afterwards, exactly the holes that the peg can jump
;;; to are.
(test pegs.only-legal-spots-are-highlighted
  (flet ((check-all (expected-positions)
	   (loop for row from 0 below 7
		 append
		 (loop for column from 0 below 7
		       when (or (<= 2 row 4) (<= 2 column 4))
			 append
			 (let ((expected
				 (member (list row column) expected-positions
					 :test #'equal)))
			   (list (point-at-spot row column)
				 (check-pegs
				  (lambda (demo)
				    (declare (ignore demo))
				    (is (eq (not (null expected))
					    (highlighted-p)))))))))))
    (run-script
     'clim3-demo-pegs:pegs
     `(,(check-pegs
	 (lambda (demo)
	   ;; Only the peg at 3, 1 can jump, and only to 3, 3.
	   (set-pegs demo '((3 0) (3 1) (3 2) (2 3) (6 4)))))
       ,@(check-all '((3 1)))
       ,(click-spot 3 1)
       ,@(check-all '((3 3)))))))

;;; Escape gives up a jump, and does nothing when no peg is selected.
(test pegs.escape
  (let ((before nil))
    (run-script
     'clim3-demo-pegs:pegs
     `(,(check-pegs (lambda (demo) (setf before (peg-positions demo))))
       ,(click-spot 3 1)
       ,(check-pegs
	 (lambda (demo)
	   (is (eq (peg-spot demo 3 1) (clim3-demo-pegs::selected-peg demo)))))
       ,(point-at-spot 3 3)
       ,(check-pegs (lambda (demo)
		      (declare (ignore demo))
		      (is (highlighted-p))))
       (:key #\Esc)
       ,(check-pegs
	 (lambda (demo)
	   (is (typep demo 'clim3-demo-pegs:pegs))
	   (is (null (clim3-demo-pegs::selected-peg demo)))
	   (is (not (highlighted-p)))
	   (is (equal before (peg-positions demo)))))
       ;; The hole is not acceptable any more.
       (:press 1)
       (:release 1)
       ,(check-pegs
	 (lambda (demo) (is (equal before (peg-positions demo)))))
       (:key #\Esc)
       ,(check-pegs (lambda (demo) (is (typep demo 'clim3-demo-pegs:pegs))))))))

;;; While a hole is being acquired, moving the pointer across the pegs
;;; and clicking on pegs that can not jump, on the selected peg, on holes
;;; that are not legal, or outside the board, does nothing.
(test pegs.inactive-pegs
  (let ((before nil))
    (run-script
     'clim3-demo-pegs:pegs
     `(,(check-pegs (lambda (demo) (setf before (peg-positions demo))))
       ,(click-spot 3 1)
       ,(point-at-spot 1 3)
       ,(point-at-spot 5 3)
       (:move 1 639)
       ,(check-pegs
	 (lambda (demo)
	   (declare (ignore demo))
	   (is (eq clim3:*button-handler* clim3:*null-button-handler*))))
       (:press 1)
       (:release 1)
       ,(click-spot 0 3)
       ,(click-spot 3 1)
       ,(check-pegs
	 (lambda (demo)
	   (is (equal before (peg-positions demo)))
	   (is (eq (peg-spot demo 3 1) (clim3-demo-pegs::selected-peg demo)))))
       ,(click-spot 3 3)
       ,(check-pegs
	 (lambda (demo) (is (= 31 (count t (peg-positions demo))))))))))

;;; A click on another peg that can jump selects that one, and then the
;;; hole is for the new peg.
(test pegs.another-peg
  (run-script
   'clim3-demo-pegs:pegs
   `(,(click-spot 3 1)
     ,(point-at-spot 1 3)
     ,(check-pegs (lambda (demo)
		    (declare (ignore demo))
		    (is (highlighted-p))))
     (:press 1)
     (:release 1)
     ,(check-pegs
       (lambda (demo)
	 (is (eq (peg-spot demo 1 3) (clim3-demo-pegs::selected-peg demo)))
	 (is (= 32 (count t (peg-positions demo))))))
     (:snapshot "another-peg")
     ,(click-spot 3 3)
     ,(check-pegs
       (lambda (demo)
	 (is (clim3-demo-pegs::occupied-p (peg-spot demo 3 1)))
	 (is (not (clim3-demo-pegs::occupied-p (peg-spot demo 1 3))))
	 (is (not (clim3-demo-pegs::occupied-p (peg-spot demo 2 3)))))))))

;;; A command of a button also takes the place of a jump that has not been
;;; completed.
(test pegs.button-while-jumping
  (run-script
   'clim3-demo-pegs:pegs
   `(,(click-spot 3 1)
     ,(click-spot 3 3)
     ,(click-spot 3 4)
     (:call ,(lambda (demo)
	       (declare (ignore demo))
	       (list (click-action 'clim3-demo-pegs::undo))))
     ,(check-pegs
       (lambda (demo)
	 (is (= 32 (count t (peg-positions demo))))
	 (is (null (clim3-demo-pegs::selected-peg demo))))))))

;;; The line at the bottom says what is asked for, so that nothing else has to
;;; appear, and the board stays where it is.
(test pegs.board-stays-in-place
  (let ((before nil))
    (flet ((board-place (demo)
	     (let ((zone (clim3-demo-pegs::board-wrap demo)))
	       (list (multiple-value-list (zone-origin zone))
		     (clim3:width zone) (clim3:height zone))))
	   (check-prompt (count)
	     (is (= count (length (find-texts "choose a hole"))))
	     (is (null (find-zones-if
			(lambda (zone)
			  (typep zone 'clim3-application::typein)))))))
      (run-script
       'clim3-demo-pegs:pegs
       `(,(check-pegs (lambda (demo)
			(setf before (board-place demo))
			(check-prompt 0)))
	 ,(click-spot 3 1)
	 (:move 1 639)
	 ,(check-pegs (lambda (demo)
			(check-prompt 1)
			(is (equal before (board-place demo)))))
	 ,(click-spot 3 3)
	 (:move 1 639)
	 ,(check-pegs (lambda (demo)
			(check-prompt 0)
			(is (equal before (board-place demo))))))))))

(test pegs.end-of-game
  (flet ((end-with (positions text)
	   (run-script
	    'clim3-demo-pegs:pegs
	    `(,(check-pegs (lambda (demo) (set-pegs demo positions)))
	      ,(click-spot 3 1)
	      ,(click-spot 3 3)
	      ,(check-pegs
		(lambda (demo)
		  (declare (ignore demo))
		  (is (= 1 (length (find-texts text))))))
	      (:snapshot ,(format nil "end-~d" (length positions)))))))
    (end-with '((3 1) (3 2)) "Solved!")
    (end-with '((3 1) (3 2) (6 4)) "No peg can jump.  2 pegs left.")))

(test pegs.control-z
  (run-script
   'clim3-demo-pegs:pegs
   `(,(check-dimmed 'clim3-demo-pegs::undo t)
     ,(click-spot 3 1)
     ,(click-spot 3 3)
     ,(check-dimmed 'clim3-demo-pegs::undo nil)
     (:key #\z :control)
     ,(check-pegs (lambda (demo) (is (= 32 (count t (peg-positions demo)))))))))

;;; The pixels of the part of the window that ZONE occupies.
(defun zone-pixels (zone)
  (let ((pixels (current-frame)))
    (multiple-value-bind (hpos vpos) (zone-origin zone)
      (loop for row from vpos below (+ vpos (clim3:height zone))
	    collect (loop for column from hpos below (+ hpos (clim3:width zone))
			  collect (pixel pixels column row))))))

;;; Whether the button is dimmed depends on the history of the game, of
;;; which the button is not told.
(test pegs.undo-is-dimmed-in-time
  (let ((at-start nil))
    (flet ((check-button (function)
	     (check (lambda (demo)
		      (declare (ignore demo))
		      (funcall function
			       (zone-pixels
				(find-action-zone 'clim3-demo-pegs::undo)))))))
      (run-script
       'clim3-demo-pegs:pegs
       `(,(check-button (lambda (pixels) (setf at-start pixels)))
	 ,(click-spot 3 1)
	 ,(click-spot 3 3)
	 ,(check-button (lambda (pixels) (is (not (equal at-start pixels)))))
	 (:key #\z :control)
	 ,(check-button (lambda (pixels) (is (equal at-start pixels)))))))))

;;; In a wide window, too, the question and the buttons are near the board,
;;; and the board uses the entire height.
(test pegs.question-near-the-board
  (run-script
   'clim3-demo-pegs:pegs
   `(,(click-spot 3 1)
     (:move 1 700)
     ,(check-pegs
       (lambda (demo)
	 (let ((board (clim3-demo-pegs::board-wrap demo))
	       (text (first (find-texts "choose a hole"))))
	   (is (> (clim3:height board) 1200))
	   (is (not (null text)))
	   (dolist (zone (list text (find-action-zone 'clim3-demo-pegs::undo)))
	     (is (< (abs (- (zone-origin board) (zone-origin zone))) 400)))))))
   :width 5120 :height 1440))
