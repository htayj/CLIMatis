(cl:in-package #:clim3-demo-boxes)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A gallery of the zones that do nothing but lay out other zones.

(define-demo boxes
    ((%row :accessor row)
     (%pages :accessor pages)
     (%page-wrap :initform (clim3:wrap) :reader page-wrap)
     ;; A list of a WRAP for each page, for a line below its button.
     (%page-marks :initform (list (clim3:wrap) (clim3:wrap) (clim3:wrap))
		  :reader page-marks))
  :title "Boxes"
  :group :layout
  :page-width 1100
  :page-height 470
  :documentation "Zones that lay out other zones."
  :commands (show-page add-box remove-box)
  :keystrokes (((#\1) (show-page 0))
	       ((#\2) (show-page 1))
	       ((#\3) (show-page 2))
	       ((#\+) add-box)
	       ((#\=) add-box)
	       ((#\-) remove-box)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Colored tiles.

(defparameter *tile-colors*
  (vector (clim3:make-color 0.95 0.75 0.55)
	  (clim3:make-color 0.65 0.85 0.70)
	  (clim3:make-color 0.60 0.75 0.95)
	  (clim3:make-color 0.90 0.70 0.85)
	  (clim3:make-color 0.95 0.90 0.60)))

(defparameter *tray-color* (clim3:make-color 0.85 0.85 0.90))

(defun tile-color (index)
  (aref *tile-colors* (mod index (length *tile-colors*))))

;;; Return a zone that has the color with the given index, and that
;;; takes on whatever size it is given.
(defun tile (index &optional (string ""))
  (panel (clim3:sponge (clim3:center (label string 'clim3:ordinary-text *ink*)))
         (tile-color index)))

(defun fixed-tile (width height index &optional (string ""))
  (clim3:brick width height (tile index string)))

;;; Return a zone that shows EXAMPLE with a caption above it.
(defun example (caption height example)
  (clim3:border
   6
   (clim3:vbox*
    (clim3:vsnug (clim3:left (label caption)))
    (clim3:vbrick 4)
    (clim3:vbrick height (panel example *tray-color*)))))

;;; Return a row of examples that all have the same width.
(defun example-row (&rest examples)
  (clim3:hbox (loop for example in examples
		    collect (clim3:hframe 0 100 nil example))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The first page: boxes.

(defparameter *max-box-count* 12)

(defun make-box (index)
  (clim3:hframe 0 40 nil (tile index (format nil "~d" (1+ index)))))

(defun make-boxes (count)
  (loop for index from 0 below count collect (make-box index)))

(defun box-count (demo)
  (length (clim3:children (row demo))))

(defun set-box-count (demo count)
  (setf (clim3:children (row demo)) (make-boxes count)))

(defun shifted-tile (offset index string)
  (clim3:hbox* (clim3:hbrick offset)
	       (clim3:vbox* (clim3:vbrick (floor offset 2))
			    (fixed-tile 110 60 index string)
			    (clim3:sponge))
	       (clim3:sponge)))

(defun pile-example ()
  (let ((zones (list (shifted-tile 10 0 "depth 0")
		     (shifted-tile 60 1 "depth 1")
		     (shifted-tile 110 2 "depth 2"))))
    (loop for zone in zones
	  for depth from 0
	  do (setf (clim3:depth zone) depth))
    (clim3:pile zones)))

(defun boxes-page (demo)
  (clim3:vbox*
   (example "hbox: the children share the width.  Add or remove some of them."
	    50 (row demo))
   (clim3:border 6 (toolbar (command-button "Add" 'add-box)
			    (command-button "Remove" 'remove-box)))
   (example-row
    (example "hbox: tile, sponge, tile" 220
	     (clim3:hbox* (clim3:hbrick 50 (tile 0))
			  (clim3:sponge)
			  (clim3:hbrick 50 (tile 1))))
    (example "vbox: tile, sponge, tile" 220
	     (clim3:vbox* (clim3:vbrick 30 (tile 2))
			  (clim3:sponge)
			  (clim3:vbrick 30 (tile 3))))
    (example "pile: the least depth is on top" 220
	     (pile-example)))
   (clim3:sponge)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The second page: sizes.

(defun nested-borders ()
  (loop with zone = (tile 4)
	for index from 3 downto 0
	do (setf zone (panel (clim3:border 12 zone) (tile-color index)))
	finally (return zone)))

(defun sizes-page ()
  (clim3:vbox*
   (example "brick: always 120 by 50" 60
	    (clim3:hbox* (clim3:left (fixed-tile 120 50 0 "brick"))
			 (clim3:sponge)))
   (example "sponge: takes what the brick leaves" 60
	    (clim3:hbox* (clim3:hbrick 120 (tile 0 "hbrick"))
			 (clim3:sponge (tile 1 "sponge"))))
   (example "frame: at least 50, preferably 100, at most 200 wide" 60
	    (clim3:hbox* (clim3:hframe 50 100 200 (tile 2 "frame"))
			 (clim3:hframe 50 100 200 (tile 3 "frame"))
			 (clim3:sponge)))
   (example "border: 12 pixels around the child, four times" 160
	    (nested-borders))
   (clim3:sponge)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The third page: alignment.

(defparameter *alignments*
  '((clim3:top-left clim3:top clim3:top-right)
    (clim3:left clim3:center clim3:right)
    (clim3:bottom-left clim3:bottom clim3:bottom-right)))

(defun alignment-cell (constructor index)
  (clim3:border
   6
   (clim3:frame
    0 100 nil 0 100 nil
    (panel (funcall constructor
		    (fixed-tile 100 40 index
				(string-downcase (symbol-name constructor))))
	   *tray-color*))))

(defun alignment-page ()
  (let ((cells (make-array '(3 3))))
    (loop for constructors in *alignments*
	  for row from 0
	  do (loop for constructor in constructors
		   for column from 0
		   do (setf (aref cells row column)
			    (alignment-cell constructor
					    (+ column (* 3 row))))))
    (clim3:grid cells)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(defun show-page-number (demo number)
  (setf (clim3:children (page-wrap demo)) (aref (pages demo) number))
  (loop for mark in (page-marks demo)
	for index from 0
	do (setf (clim3:children mark)
		 (if (= index number) (clim3:opaque *accent*) nil))))

(defun page-button (demo string number)
  (clim3:vbox* (command-button string `(show-page ,number))
	       (clim3:vbrick 2)
	       (clim3:vbrick 3 (elt (page-marks demo) number))))

(defmethod make-zone ((demo boxes))
  (setf (row demo) (clim3:hbox (make-boxes 4)))
  (setf (pages demo)
	(vector (boxes-page demo) (sizes-page) (alignment-page)))
  (show-page-number demo 0)
  (clim3:border
   14
   (clim3:vbox*
    (clim3:border 6 (toolbar (page-button demo "Boxes" 0)
			     (page-button demo "Sizes" 1)
			     (page-button demo "Alignment" 2)))
    (clim3:sponge (page-wrap demo)))))

(clim3:define-command show-page (number)
  (show-page-number (current-demo) number))

(clim3:define-command add-box ()
  (let* ((demo (current-demo))
	 (count (box-count demo)))
    (if (< count *max-box-count*)
	(set-box-count demo (1+ count))
	(show-message "There is no room for more boxes."))))

(clim3:define-command remove-box ()
  (let* ((demo (current-demo))
	 (count (box-count demo)))
    (if (plusp count)
	(set-box-count demo (1- count))
	(show-message "There is no box left."))))

(defmethod action-useful-p ((demo boxes) action)
  (case action
    (add-box (< (box-count demo) *max-box-count*))
    (remove-box (plusp (box-count demo)))
    (t t)))
