(in-package #:clim3-demo-test)

(in-suite :fifteen)

(define-standard-tests clim3-demo-fifteen:fifteen)

(defun fifteen-tiles (demo)
  (clim3-demo-fifteen::tiles demo))

(defun find-tile (number)
  (first (find-zones-if
	  (lambda (zone)
	    (and (typep zone 'clim3-demo-fifteen::tile)
		 (= number (clim3-demo-fifteen::tile-number zone)))))))

(defun permutation-of-tiles-p (tiles)
  (equalp (sort (copy-seq tiles) #'<) #(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))

;;; The tiles can be brought into order if and only if the number of
;;; inversions plus the row of the gap, counted from the bottom, is
;;; even.
(defun solvable-p (tiles)
  (let ((numbers (remove 0 tiles)))
    (evenp (+ (loop for i from 0 below (length numbers)
		    sum (count-if (lambda (number) (< number (aref numbers i)))
				  numbers :start i))
	      (- 3 (floor (position 0 tiles) 4))))))

(test fifteen.initial-position
  (is (permutation-of-tiles-p clim3-demo-fifteen::*initial-tiles*))
  (is (solvable-p clim3-demo-fifteen::*initial-tiles*))
  (is (not (clim3-demo-fifteen::solved-p clim3-demo-fifteen::*initial-tiles*))))

;;; A click on a tile next to the gap swaps the two, and a click on any
;;; other tile does nothing.
(test fifteen.click
  (run-script
   'clim3-demo-fifteen:fifteen
   `((:call
      ,(lambda (demo)
	 (let* ((tiles (fifteen-tiles demo))
		(before (copy-seq tiles))
		(neighbor (aref tiles 14))
		(far (aref tiles 0)))
	   (is (zerop (aref tiles 15)))
	   (list (click-on (find-tile far))
		 `(:call ,(lambda (demo)
			    (is (equalp before (fifteen-tiles demo)))
			    (list (click-on (find-tile neighbor)))))
		 `(:call ,(lambda (demo)
			    (rotatef (aref before 14) (aref before 15))
			    (is (equalp before (fifteen-tiles demo)))
			    (is (= 1 (clim3-demo-fifteen::move-count demo)))
			    nil)))))))))

;;; Only a tile next to the gap changes its color when the pointer is
;;; inside it.
(test fifteen.highlight
  (let ((highlighted (color-pixel clim3-demo-fifteen::*highlight-color*)))
    (run-script
     'clim3-demo-fifteen:fifteen
     `((:call
	,(lambda (demo)
	   (loop for number across (copy-seq (fifteen-tiles demo))
		 for index from 0
		 unless (zerop number)
		   append (let ((number number)
				(expected (member index '(11 14))))
			    (destructuring-bind (hpos vpos)
				(rest (click-on (find-tile number)))
			      `((:move ,hpos ,vpos)
				(:call
				 ,(lambda (demo)
				    (declare (ignore demo))
				    (let ((count (count-pixels (current-frame)
							       highlighted)))
				      (is (if expected
					      (plusp count)
					      (zerop count))))
				    nil))))))))
       (:move 0 0)
       (:call ,(lambda (demo)
		 (declare (ignore demo))
		 (is (zerop (count-pixels (current-frame) highlighted)))
		 nil))))))

(test fifteen.arrow-keys
  (flet ((check-gap (index)
	   `(:call ,(lambda (demo)
		      (is (= index (position 0 (fifteen-tiles demo))))
		      (is (permutation-of-tiles-p (fifteen-tiles demo)))
		      nil))))
    (run-script
     'clim3-demo-fifteen:fifteen
     `(,(check-gap 15)
       (:key :left) ,(check-gap 15)
       (:key :up) ,(check-gap 15)
       (:key :right) ,(check-gap 14)
       (:key :down) ,(check-gap 10)
       (:key :left) ,(check-gap 11)
       (:key :up) ,(check-gap 15)
       (:call ,(lambda (demo)
		 (is (= 4 (clim3-demo-fifteen::move-count demo)))
		 nil))))))

(test fifteen.shuffle
  (run-script
   'clim3-demo-fifteen:fifteen
   (loop repeat 10
	 collect `(:call ,(lambda (demo)
			    (declare (ignore demo))
			    (list (click-action 'clim3-demo-fifteen::shuffle))))
	 collect `(:call ,(lambda (demo)
			    (let ((tiles (fifteen-tiles demo)))
			      (is (permutation-of-tiles-p tiles))
			      (is (solvable-p tiles))
			      (is (not (clim3-demo-fifteen::solved-p tiles))))
			    (is (zerop (clim3-demo-fifteen::move-count demo)))
			    nil)))))

(test fifteen.solved
  (run-script
   'clim3-demo-fifteen:fifteen
   `((:call ,(lambda (demo)
	       (replace (fifteen-tiles demo)
			#(1 2 3 4 5 6 7 8 9 10 11 12 13 0 14 15))
	       (clim3-demo-fifteen::show-board demo)
	       nil))
     (:key :left)
     (:call ,(lambda (demo)
	       (declare (ignore demo))
	       (is (null (find-texts "Solved")))
	       (list (click-on (find-tile 15)))))
     (:snapshot "solved")
     (:call ,(lambda (demo)
	       (is (clim3-demo-fifteen::solved-p (fifteen-tiles demo)))
	       (is (= 1 (length (find-texts "Solved!  2 moves"))))
	       nil)))))
