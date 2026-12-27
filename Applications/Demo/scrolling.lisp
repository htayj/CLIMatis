(cl:in-package #:clim3-demo-scrolling)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A column of rows that all have the same height.  A line is one row.

(defclass row-column (clim3:vtree) ())

(defun column-row-height (rows)
  (clim3-ext:ensure-vsprawl-valid rows)
  (floor (clim3-sprawl:size (clim3:vsprawl rows))
	 (max 1 (clim3:zone-count rows))))

(defmethod clim3:scroll-step
    ((rows row-column) (orientation (eql :vertical)) (unit (eql :line)))
  (column-row-height rows))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo scrolling
    ((%rows :initform (make-instance 'row-column) :reader rows)
     ;; The scroll zone.
     (%scroller :accessor scroller)
     ;; The number of rows that have been inserted by the user.
     (%inserted-count :initform 0 :accessor inserted-count)
     ;; The index of the row with the number 1, which is negative when that
     ;; row has been deleted.
     (%first-index :initform 0 :accessor first-index))
  :title "Scrolling"
  :group :layout
  :documentation "2000 rows.  Use the bars, the wheel, the arrow keys, or the buttons."
  :commands (scroll-lines scroll-pages scroll-sideways scroll-to-top
	     scroll-to-bottom go-to-row insert-row delete-row)
  :keystrokes (((:up) (scroll-lines -1))
	       ((:down) (scroll-lines 1))
	       ((:page-up) (scroll-pages -1))
	       ((:page-down) (scroll-pages 1))
	       ((:left) (scroll-sideways -40))
	       ((:right) (scroll-sideways 40))
	       ((:home) scroll-to-top)
	       ((:end) scroll-to-bottom)
	       ((#\g) (go-to-row 1000))
	       ((#\i) insert-row)
	       ((#\d) delete-row)))

(defparameter *row-count* 2000)

(defun row-text (number)
  (format nil "Row ~d~v@{   ~a~:*~}"
	  number (1+ (mod (* number 7) 23)) "and some more text"))

(defun row-height (demo)
  (column-row-height (rows demo)))

(clim3:define-command scroll-lines ((count integer))
  (clim3:scroll-by-units (scroller (current-demo)) :vertical :line count))

(clim3:define-command scroll-pages ((count integer))
  (clim3:scroll-by-units (scroller (current-demo)) :vertical :page count))

(clim3:define-command scroll-sideways ((distance integer))
  (clim3:scroll-by (scroller (current-demo)) distance 0))

(clim3:define-command scroll-to-top ()
  (clim3:scroll-to (scroller (current-demo)) 0 0))

(clim3:define-command scroll-to-bottom ()
  (let ((scroller (scroller (current-demo))))
    (clim3:scroll-to scroller nil
		     (clim3-ext:scroll-limit scroller :vertical))))

(clim3:define-command go-to-row ((number integer))
  (let* ((demo (current-demo))
	 (rows (rows demo))
	 (count (clim3:zone-count rows)))
    (unless (zerop count)
      (let* ((index (+ (1- number) (first-index demo)))
	     (row (clim3:find-zone rows (max 0 (min index (1- count))))))
	(clim3:scroll-to (scroller demo) 0 (clim3:offset row))))))

(defun show-count (demo)
  (show-state (format nil "~d row~:p" (clim3:zone-count (rows demo)))))

(clim3:define-command insert-row ()
  (let ((demo (current-demo)))
    (clim3:insert-zone (rows demo)
		       (label (format nil "Inserted row ~d"
				      (incf (inserted-count demo)))
			      *label-style* *accent*)
		       0)
    (incf (first-index demo))
    (show-count demo)))

(clim3:define-command delete-row ()
  (let* ((demo (current-demo))
	 (rows (rows demo)))
    (unless (zerop (clim3:zone-count rows))
      (clim3:delete-zone rows 0)
      (decf (first-index demo)))
    (show-count demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones.

(defun make-tools ()
  (clim3:vbox*
   (toolbar (command-button "Top" 'scroll-to-top)
	    (command-button "Page up" '(scroll-pages -1))
	    (command-button "Line up" '(scroll-lines -1))
	    (command-button "Line down" '(scroll-lines 1))
	    (command-button "Page down" '(scroll-pages 1))
	    (command-button "Bottom" 'scroll-to-bottom)
	    (command-button "Left" '(scroll-sideways -40))
	    (command-button "Right" '(scroll-sideways 40)))
   (clim3:vbrick 8)
   (toolbar (command-button "Go to row 500" '(go-to-row 500))
	    (command-button "Go to row 1500" '(go-to-row 1500))
	    (command-button "Insert a row at the top" 'insert-row)
	    (command-button "Delete the top row" 'delete-row))))

(defmethod make-zone ((demo scrolling))
  (let ((rows (rows demo)))
    (loop for number from 1 to *row-count*
	  do (clim3:insert-zone rows (label (row-text number)) (1- number)))
    (let ((zone (clim3-gadgets:scroller rows)))
      (setf (scroller demo) (clim3-gadgets:viewport zone))
      (clim3:border
       16
       (clim3:vbox*
	(make-tools)
	(clim3:vbrick 12)
	(panel zone (clim3:make-color 1 1 1)))))))

(defmethod action-useful-p ((demo scrolling) action)
  (if (eq action 'delete-row)
      (plusp (clim3:zone-count (rows demo)))
      t))
