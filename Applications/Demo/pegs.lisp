(cl:in-package #:clim3-demo-pegs)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The model.
;;;
;;; The board is a matrix.  An element is a spot, or NIL outside the
;;; cross.  A spot either holds a peg or it is an empty hole.

(defparameter *size* 7)

(defclass spot ()
  ((%row :initarg :row :reader row)
   (%column :initarg :column :reader column)
   (%occupied-p :initarg :occupied-p :accessor occupied-p)))

(defun make-board ()
  (let ((board (make-array (list *size* *size*) :initial-element nil)))
    (dotimes (row *size* board)
      (dotimes (column *size*)
	(when (or (<= 2 row 4) (<= 2 column 4))
	  (setf (aref board row column)
		(make-instance 'spot
		  :row row :column column
		  :occupied-p (not (= 3 row column)))))))))

(defun spots (board)
  (loop for index from 0 below (array-total-size board)
	for spot = (row-major-aref board index)
	unless (null spot)
	  collect spot))

(defun peg-count (board)
  (count-if #'occupied-p (spots board)))

(defun spot-at (board row column)
  (if (array-in-bounds-p board row column)
      (aref board row column)
      nil))

;;; Return the spot that a peg jumps over when it goes from FROM to
;;; TO, or NIL if that jump is not legal.
(defun spot-between (board from to)
  (let ((rows (abs (- (row from) (row to))))
	(columns (abs (- (column from) (column to)))))
    (if (and (occupied-p from)
	     (not (occupied-p to))
	     (or (and (= rows 2) (= columns 0))
		 (and (= rows 0) (= columns 2))))
	(let ((between (spot-at board
				(/ (+ (row from) (row to)) 2)
				(/ (+ (column from) (column to)) 2))))
	  (if (occupied-p between) between nil))
	nil)))

(defun targets (board from)
  (remove-if-not (lambda (to) (spot-between board from to)) (spots board)))

(defun game-over-p (board)
  (notany (lambda (spot) (targets board spot)) (spots board)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo pegs
    ((%board :initform (make-board) :accessor board)
     ;; The peg that is about to jump, or NIL.
     (%selected-peg :initform nil :accessor selected-peg)
     ;; A list with an element (FROM BETWEEN TO) for each jump, the
     ;; most recent one first.
     (%history :initform '() :accessor history)
     (%board-wrap :initform (clim3:wrap) :reader board-wrap))
  :title "Pegs"
  :group :games
  :documentation "Click on a peg, then on the hole that it should jump to."
  :commands (jump undo new-game)
  :keystrokes (((#\u) undo)
	       ((#\n) new-game)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The types of the arguments of the command JUMP.  Which holes are
;;; acceptable depends on the peg that has been selected.

(defun peg-p (object)
  (and (typep object 'spot) (occupied-p object)))

(defun target-p (object)
  (let ((demo (current-demo)))
    (and (typep demo 'pegs)
	 (typep object 'spot)
	 (not (null (selected-peg demo)))
	 (not (null (spot-between (board demo) (selected-peg demo) object))))))

(clim3:define-presentation-type peg (clim3:satisfying-type) ()
  (:default-initargs :type 'spot :predicate 'peg-p))

(clim3:define-presentation-type hole (clim3:satisfying-type) ()
  (:default-initargs :type 'spot :predicate 'target-p))

;;; A click on a peg that can jump starts the command.  This is also
;;; possible while a hole for some other peg is being acquired.
(defun movable-p (spot)
  (let ((demo (current-demo)))
    (and (typep demo 'pegs)
	 (not (eq spot (selected-peg demo)))
	 (not (null (targets (board demo) spot))))))

(clim3:define-translator choose-peg (spot clim3:command)
    (:tester #'movable-p :documentation "Choose this peg")
  (spot)
  `(jump ,spot clim3:?))

;;; A peg is selected from when an action with an argument that remains
;;; to be acquired has been chosen, until the next action is about to
;;; be acquired.  By then, the command has either been executed or
;;; aborted.
(defun select-peg (demo peg)
  (unless (eq peg (selected-peg demo))
    (setf (selected-peg demo) peg)
    (show-board demo)))

(defmethod clim3:acquire-action :around ((demo pegs))
  (select-peg demo nil)
  (let ((action (call-next-method)))
    (when (and (consp action) (eq (first action) 'jump))
      (select-peg demo (second action)))
    action))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(defun report (demo)
  (let ((count (peg-count (board demo))))
    (show-board demo)
    (show-message
     (cond ((= count 1) "Solved!  There is a single peg left.")
	   ((game-over-p (board demo))
	    (format nil "No peg can jump.  ~d pegs left." count))
	   (t (format nil "~d pegs left." count))))))

(clim3:define-command jump ((from peg) (to hole))
  (let* ((demo (current-demo))
	 (between (spot-between (board demo) from to)))
    (unless (null between)
      (setf (occupied-p from) nil
	    (occupied-p between) nil
	    (occupied-p to) t)
      (push (list from between to) (history demo))
      (report demo))))

(clim3:define-command undo ()
  (let ((demo (current-demo)))
    (unless (null (history demo))
      (destructuring-bind (from between to) (pop (history demo))
	(setf (occupied-p from) t
	      (occupied-p between) t
	      (occupied-p to) nil))
      (report demo))))

(clim3:define-command new-game ()
  (let ((demo (current-demo)))
    (setf (board demo) (make-board))
    (setf (history demo) '())
    (report demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that shows a disc in its center.  The diameter is a
;;; fraction of the smaller one of the dimensions of the zone.

(defclass disc (clim3:monochrome)
  ((%fraction :initarg :fraction :reader fraction))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defun disc (fraction color)
  (make-instance 'disc :fraction fraction :color color))

(defun make-disc-mask (diameter)
  (let ((mask (make-array (list diameter diameter)
			  :element-type 'double-float))
	(center (/ (1- diameter) 2d0))
	(radius (/ diameter 2d0)))
    (dotimes (row diameter mask)
      (dotimes (column diameter)
	(let ((distance (sqrt (+ (expt (- row center) 2)
				 (expt (- column center) 2)))))
	  (setf (aref mask row column)
		(max 0d0 (min 1d0 (- radius distance)))))))))

(defvar *disc-masks* (make-hash-table))

(defun disc-mask (diameter)
  (or (gethash diameter *disc-masks*)
      (setf (gethash diameter *disc-masks*) (make-disc-mask diameter))))

(defmethod clim3-ext:paint ((zone disc))
  (let* ((width (clim3:width zone))
	 (height (clim3:height zone))
	 (diameter (floor (* (fraction zone) (min width height)))))
    (when (plusp diameter)
      (clim3:with-position ((floor (- width diameter) 2)
			    (floor (- height diameter) 2))
	(clim3:paint-mask (disc-mask diameter) (clim3:color zone))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The spots.  Each one is a presentation.  The zones are replaced each
;;; time the board changes or a peg is selected.

(defparameter *board-color* (clim3:make-color 0.35 0.35 0.45))

(defparameter *peg-color* (clim3:make-color 0.75 0.75 0.9))

(defparameter *selected-color* (clim3:make-color 1.0 0.6 0.2))

(defparameter *hole-color* (clim3:make-color 0.22 0.22 0.3))

(defparameter *target-color* (clim3:make-color 0.3 0.5 0.35))

(defparameter *highlight-color* (clim3:make-color 1.0 0.9 0.6))

(defclass spot-zone (clim3:wrap clim3:presentation)
  ((%color :initarg :color :reader spot-color)))

(defmethod clim3:highlight ((zone spot-zone))
  (setf (clim3:color (clim3:children zone)) *highlight-color*))

(defmethod clim3:unhighlight ((zone spot-zone))
  (setf (clim3:color (clim3:children zone)) (spot-color zone)))

(defun make-spot-zone (demo spot)
  (flet ((make (fraction color)
	   (make-instance 'spot-zone
	     :gem spot :color color :children (disc fraction color))))
    (cond ((eq spot (selected-peg demo))
	   (make 8/10 *selected-color*))
	  ((occupied-p spot)
	   (make 8/10 *peg-color*))
	  (t
	   (make 5/10 (if (target-p spot) *target-color* *hole-color*))))))

(defun show-board (demo)
  (let* ((board (board demo))
	 (cells (make-array (array-dimensions board))))
    (dotimes (index (array-total-size board))
      (let ((spot (row-major-aref board index)))
	(setf (row-major-aref cells index)
	      (clim3:sponge
	       (if (null spot) nil (make-spot-zone demo spot))))))
    (setf (clim3:children (board-wrap demo)) (clim3:grid cells))))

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

(defmethod make-zone ((demo pegs))
  (show-board demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Undo" 'undo)
	     (command-button "New game" 'new-game)
	     (label "Another peg can be chosen instead, and Escape deselects it."))
    (clim3:vbrick 12)
    (make-instance 'square
      :children (panel (clim3:border 10 (board-wrap demo)) *board-color*)))))
