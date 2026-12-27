(cl:in-package #:clim3-demo-table)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A table zone inside a wrap zone.  Each column is as wide as its
;;; widest cell, and each row is as high as its highest cell.

(define-demo table
    ((%grid-wrap :initform (clim3:wrap) :reader grid-wrap)
     ;; A list of rows, each of which is a list of strings.
     (%rows :accessor rows)
     (%scroller :accessor follower))
  :title "Table"
  :group :layout
  :page-width 900
  :documentation "A table with a header row and a header column."
  :commands (add-row remove-row lengthen-cell
	     view-lines view-pages view-oldest jump-to-bottom view-sideways)
  :keystrokes (((:up) (view-lines -1))
	       ((:down) (view-lines 1))
	       ((:page-up) (view-pages -1))
	       ((:page-down) (view-pages 1))
	       ((:home) view-oldest)
	       ((:end) jump-to-bottom)
	       ((:left) (view-sideways -40))
	       ((:right) (view-sideways 40))
	       ((#\a) add-row)
	       ((#\r) remove-row)
	       ((#\l) lengthen-cell)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The data.

(defparameter *column-titles*
  '("Planet" "Diameter (km)" "Year (days)" "Gravity (m/s²)"))

(defparameter *planets*
  '(("Mercury" "4 879" "88.0" "3.7")
    ("Venus" "12 104" "224.7" "8.9")
    ("Earth" "12 756" "365.2" "9.8")
    ("Mars" "6 792" "687.0" "3.7")
    ("Jupiter" "142 984" "4 331" "23.1")
    ("Saturn" "120 536" "10 747" "9.0")
    ("Uranus" "51 118" "30 589" "8.7")
    ("Neptune" "49 528" "59 800" "11.0")))

(defparameter *initial-row-count* 4)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Cells.

(defparameter *header-style* (clim3:text-style :free :sans :bold 14))

(defparameter *cell-style* (clim3:text-style :free :fixed :roman 14))

(defparameter *header-color* (clim3:make-color 0.80 0.82 0.92))

(defparameter *even-color* (clim3:make-color 1.0 1.0 1.0))

(defparameter *odd-color* (clim3:make-color 0.93 0.94 0.98))

(defparameter *line-color* (clim3:make-color 0.60 0.62 0.75))

(defun cell (alignment string style color)
  (panel (clim3:border 7 (funcall alignment (label string style)))
	 color))

(defun header-cell (string)
  (cell #'clim3:left string *header-style* *header-color*))

(defun data-cell (string row)
  (cell #'clim3:right string *cell-style*
	(if (evenp row) *even-color* *odd-color*)))

;;; The cells fill their columns, and the lines are the space between
;;; them.  A zone can only have one parent, so every change to the table
;;; makes new cells.
(defun make-grid (rows)
  (clim3:table
   (loop for (name . strings) in rows
	 for row from 1
	 collect (cons (header-cell name)
		       (loop for string in strings
			     collect (data-cell string row))))
   :header (mapcar #'header-cell *column-titles*)
   :columns (make-list (length *column-titles*)
		       :initial-element '(:align :fill))
   :hspacing 2
   :vspacing 2))

(defun change-rows (demo rows)
  (setf (rows demo) rows)
  (setf (clim3:children (grid-wrap demo)) (make-grid rows)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(defmethod make-zone ((demo table))
  (change-rows demo (subseq *planets* 0 *initial-row-count*))
  (let ((scroller (clim3-gadgets:scroller
		   (panel (clim3:border 2 (grid-wrap demo)) *line-color*))))
    (setf (follower demo) (clim3-gadgets:viewport scroller))
    (clim3:border
     20
     (clim3:vbox*
      (toolbar (command-button "Add a row" 'add-row)
	       (command-button "Remove a row" 'remove-row)
	       (command-button "Lengthen a cell" 'lengthen-cell))
      (clim3:vbrick 16)
      scroller))))

(clim3:define-command add-row ()
  (let* ((demo (current-demo))
	 (count (length (rows demo))))
    (if (< count (length *planets*))
	(change-rows demo (append (rows demo) (list (nth count *planets*))))
	(show-message "There are no more planets."))))

(clim3:define-command remove-row ()
  (let ((demo (current-demo)))
    (if (null (rows demo))
	(show-message "There is no row left.")
	(change-rows demo (butlast (rows demo))))))

;;; The cell is the one in the first row and the first column that are
;;; not headers.
(clim3:define-command lengthen-cell ()
  (let ((demo (current-demo)))
    (if (null (rows demo))
	(show-message "There is no cell to lengthen.")
	(destructuring-bind ((name diameter . others) . rows) (rows demo)
	  (change-rows
	   demo
	   (cons (list* name (concatenate 'string "approximately " diameter) others)
		 rows))))))

(defmethod action-useful-p ((demo table) action)
  (case action
    (add-row (< (length (rows demo)) (length *planets*)))
    ((remove-row lengthen-cell) (not (null (rows demo))))
    (t t)))
