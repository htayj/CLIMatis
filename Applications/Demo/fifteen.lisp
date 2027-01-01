(cl:in-package #:clim3-demo-fifteen)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The model.
;;;
;;; The board is a vector of the numbers of the tiles, row by row.
;;; The gap is represented by 0.

(defparameter *size* 4)

(defparameter *solved-tiles* #(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 0))

;;; Every game starts from the same position until the tiles are
;;; shuffled.
(defparameter *initial-tiles* #(9 2 8 11 5 15 13 7 14 10 1 4 12 3 6 0))

(defun solved-p (tiles)
  (equalp tiles *solved-tiles*))

;;; Return the index of the tile that moves into the gap in the given
;;; direction, or NIL if there is none.
(defun index-of-tile-moving (tiles direction)
  (multiple-value-bind (row column) (floor (position 0 tiles) *size*)
    (ecase direction
      (:left (incf column))
      (:right (decf column))
      (:up (incf row))
      (:down (decf row)))
    (if (and (< -1 row *size*) (< -1 column *size*))
	(+ (* row *size*) column)
	nil)))

;;; Return the indices of the tiles that can move.
(defun movable-indices (tiles)
  (loop for direction in '(:left :right :up :down)
	for index = (index-of-tile-moving tiles direction)
	unless (null index)
	  collect index))

(defun move-into-gap (tiles index)
  (rotatef (aref tiles index) (aref tiles (position 0 tiles))))

;;; Only make legal moves, so that the puzzle can be solved.
(defun shuffle-tiles (tiles)
  (loop with previous-gap = nil
	repeat 400
	do (let ((gap (position 0 tiles))
		 (candidates (remove previous-gap (movable-indices tiles))))
	     (move-into-gap tiles (elt candidates (random (length candidates))))
	     (setf previous-gap gap)))
  (when (solved-p tiles)
    (shuffle-tiles tiles)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo fifteen
    ((%tiles :initform (copy-seq *initial-tiles*) :reader tiles)
     (%move-count :initform 0 :accessor move-count)
     (%board-wrap :initform (clim3:wrap) :reader board-wrap))
  :title "Fifteen"
  :page-height 280
  :group :games
  :documentation "Click on a tile next to the gap, or use the arrow keys."
  :commands (move-tile slide shuffle)
  :keystrokes (((:left) (slide :left))
	       ((:right) (slide :right))
	       ((:up) (slide :up))
	       ((:down) (slide :down))
	       ((#\s) shuffle)))

(defun move-and-report (demo index)
  (move-into-gap (tiles demo) index)
  (incf (move-count demo))
  (show-board demo)
  (show-state (format nil "~:[~;Solved!  ~]~d move~:p"
			(solved-p (tiles demo)) (move-count demo))))

(clim3:define-command move-tile ((number integer))
  (let* ((demo (current-demo))
	 (index (position number (tiles demo))))
    (when (member index (movable-indices (tiles demo)))
      (move-and-report demo index))))

(clim3:define-command slide ((direction symbol))
  (let* ((demo (current-demo))
	 (index (index-of-tile-moving (tiles demo) direction)))
    (unless (null index)
      (move-and-report demo index))))

(clim3:define-command shuffle ()
  (let ((demo (current-demo)))
    (shuffle-tiles (tiles demo))
    (setf (move-count demo) 0)
    (show-board demo)
    (show-state "The tiles have been shuffled.")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that makes its child as large as possible, but square.

(defclass square (clim3:sponge) ())

(defmethod clim3-ext:impose-child-layouts :after ((zone square))
  (let* ((width (clim3:width zone))
	 (height (clim3:height zone))
	 (size (min width height))
	 (child (clim3:children zone)))
    (setf (clim3-ext:hpos child) (floor (- width size) 2))
    (setf (clim3-ext:vpos child) (floor (- height size) 2))
    (clim3-ext:impose-size child size size)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The tiles.  Only a tile that can move is an action, so the other
;;; ones do not react to the pointer.  The zones are replaced after
;;; each move.

(defparameter *numeral-style* (clim3:text-style :free :serif :bold 26))

(defparameter *tile-color* (clim3:make-color 0.8 0.8 0.9))

(defparameter *home-tile-color* (clim3:make-color 0.7 0.75 0.95))

(defparameter *highlight-color* (clim3:make-color 1.0 0.9 0.6))

(defparameter *board-color* (clim3:make-color 0.35 0.35 0.45))

(defclass tile (clim3:pile)
  ((%number :initarg :number :reader tile-number)
   (%color :initarg :color :reader tile-color)
   (%background :initarg :background :reader background)))

(defclass movable-tile (tile clim3:action)
  ()
  (:default-initargs :command-name 'move-tile))

(defmethod clim3:action ((zone movable-tile))
  `(move-tile ,(tile-number zone)))

(defmethod clim3:highlight ((zone movable-tile))
  (setf (clim3:color (background zone)) *highlight-color*))

(defmethod clim3:unhighlight ((zone movable-tile))
  (setf (clim3:color (background zone)) (tile-color zone)))

;;; A tile that is where it belongs has a color of its own.
(defun make-tile (number home-p movable-p)
  (let* ((color (if home-p *home-tile-color* *tile-color*))
	 (background (clim3:opaque color)))
    (setf (clim3:depth background) 100)
    (make-instance (if movable-p 'movable-tile 'tile)
      :number number
      :color color
      :background background
      :children (list (clim3:center
		       (label (format nil "~d" number) *numeral-style* *ink*))
		      background))))

(defun show-board (demo)
  (let* ((tiles (tiles demo))
	 (movable-indices (movable-indices tiles))
	 (cells (make-array (list *size* *size*))))
    (loop for number across tiles
	  for index from 0
	  do (setf (row-major-aref cells index)
		   (clim3:sponge
		    (if (zerop number)
			nil
			(clim3:border
			 2 (make-tile number
				      (= number (aref *solved-tiles* index))
				      (member index movable-indices)))))))
    (setf (clim3:children (board-wrap demo)) (clim3:grid cells))))

(defmethod make-zone ((demo fifteen))
  (show-board demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Shuffle" 'shuffle))
    (clim3:vbrick 12)
    (make-instance 'square
      :children (panel (clim3:border 4 (board-wrap demo)) *board-color*)))))
