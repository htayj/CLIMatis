(cl:in-package #:clim3-demo-panes)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Three panes with dividers between them that can be dragged: a list,
;;; and beside it a text above a drawing.

(define-demo panes
    ((%outer :accessor outer)
     (%inner :accessor inner)
     ;; The proportions of both splits, for the button that restores them.
     (%remembered :initform nil :accessor remembered))
  :title "Panes"
  :group :layout
  :documentation "Panes with dividers that can be dragged. Double-click to set back."
  :commands (wide-list remember-panes restore-panes)
  :keystrokes (((#\w) wide-list)
	       ((#\m) remember-panes)
	       ((#\r) restore-panes)))

(defparameter *default-outer* '(1 3))

(defparameter *default-inner* '(2 1))

(defparameter *advice*
  '("Drag a divider, or give it the focus with the Tab key and use the arrow"
    "keys, Page Up, Page Down, Home, and End.  A double click or the Return"
    "key sets the panes back."
    ""
    "The proportions stay when the window gets another size.  No pane gets"
    "smaller than it can be, as long as there is room for all of them."))

(defun make-list-pane ()
  (clim3:hframe
   80 200 nil
   (clim3-gadgets:scroller
    (panel (clim3:border
	    6 (clim3:vbox (loop for number from 1 to 60
				collect (clim3:left
					 (label (format nil "Entry ~d" number))))))))))

(defun make-text-pane ()
  (clim3:vframe
   40 200 nil
   (clim3-gadgets:scroller
    (panel (clim3:border
	    10 (clim3:vbox (loop for line in *advice*
				 collect (clim3:left (label line)))))))))

(defun make-drawing-pane ()
  (clim3:vframe
   40 100 nil
   (panel (clim3:grid
	   (make-array '(2 4)
		       :initial-contents
		       (loop for row below 2
			     collect (loop for column below 4
					   collect (tile row column))))))))

(defun tile (row column)
  (clim3:border
   3 (clim3:opaque (clim3:make-color (/ (+ 1 row) 3) (/ (+ 1 column) 6) 0.7))))

(defmethod make-zone ((demo panes))
  (setf (inner demo)
	(clim3-gadgets:vsplit (list (make-text-pane) (make-drawing-pane))
			      :default *default-inner*))
  (setf (outer demo)
	(clim3-gadgets:hsplit (list (make-list-pane) (inner demo))
			      :default *default-outer*))
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Wide list" 'wide-list)
	     (command-button "Remember" 'remember-panes)
	     (command-button "Restore" 'restore-panes))
    (clim3:vbrick 12)
    (outer demo))))

(clim3:define-command wide-list ()
  (setf (clim3-gadgets:value (outer (current-demo))) '(2 1)))

(clim3:define-command remember-panes ()
  (let ((demo (current-demo)))
    (setf (remembered demo)
	  (list (clim3-gadgets:value (outer demo))
		(clim3-gadgets:value (inner demo))))
    (show-message "Remembered.")))

(clim3:define-command restore-panes ()
  (let ((demo (current-demo)))
    (if (null (remembered demo))
	(show-message "Nothing has been remembered yet.")
	(destructuring-bind (outer inner) (remembered demo)
	  (setf (clim3-gadgets:value (outer demo)) outer)
	  (setf (clim3-gadgets:value (inner demo)) inner)))))
