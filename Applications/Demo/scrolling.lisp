(cl:in-package #:clim3-demo-scrolling)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A scroll zone that never shows anything outside its child, unless
;;; the child is smaller than the zone itself.  The position is
;;; adjusted as part of the layout, because that is when both sizes
;;; are known.  It works for commands that modify the position or the
;;; child, and also when the size of the window changes.

(defclass clamped-scroll (clim3:scroll) ())

(defun clamp-position (position size available-size)
  (max (min 0 (- available-size size)) (min 0 position)))

(defmethod clim3-ext:impose-child-layouts :after ((zone clamped-scroll))
  (let ((child (clim3:children zone)))
    (setf (clim3-ext:hpos child)
	  (clamp-position (clim3:hpos child)
			  (clim3:width child) (clim3:width zone)))
    (setf (clim3-ext:vpos child)
	  (clamp-position (clim3:vpos child)
			  (clim3:height child) (clim3:height zone)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo scrolling
    ((%rows :initform (clim3:vtree) :reader rows)
     (%scroller :accessor scroller)
     ;; The number of rows that have been inserted by the user.
     (%inserted-count :initform 0 :accessor inserted-count))
  :title "Scrolling"
  :group :layout
  :documentation "2000 rows.  Use the buttons, the arrow keys, or the wheel."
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

;;; All rows have the same height.
(defun row-height (demo)
  (let ((rows (rows demo)))
    (floor (clim3:height rows) (max 1 (clim3:zone-count rows)))))

;;; Move the rows down by DISTANCE pixels, or up if it is negative.
(defun move-rows (demo distance)
  (incf (clim3:vpos (rows demo)) distance))

(clim3:define-command scroll-lines ((count integer))
  (let ((demo (current-demo)))
    (move-rows demo (- (* count (row-height demo))))))

;;; One line of the old page remains visible.
(clim3:define-command scroll-pages ((count integer))
  (let* ((demo (current-demo))
	 (row-height (row-height demo)))
    (move-rows demo (- (* count (max row-height
				     (- (clim3:height (scroller demo))
					row-height)))))))

(clim3:define-command scroll-sideways ((distance integer))
  (decf (clim3:hpos (rows (current-demo))) distance))

(clim3:define-command scroll-to-top ()
  (setf (clim3:vpos (rows (current-demo))) 0))

(clim3:define-command scroll-to-bottom ()
  (let ((rows (rows (current-demo))))
    (setf (clim3:vpos rows) (- (clim3:height rows)))))

(clim3:define-command go-to-row ((number integer))
  (let* ((rows (rows (current-demo)))
	 (count (clim3:zone-count rows)))
    (unless (zerop count)
      (let ((row (clim3:find-zone rows (1- (max 1 (min number count))))))
	(setf (clim3:vpos rows) (- (clim3:offset row)))))))

(defun show-count (demo)
  (show-message (format nil "~d row~:p" (clim3:zone-count (rows demo)))))

(clim3:define-command insert-row ()
  (let ((demo (current-demo)))
    (clim3:insert-zone (rows demo)
		       (label (format nil "Inserted row ~d"
				      (incf (inserted-count demo)))
			      *label-style* *accent*)
		       0)
    (show-count demo)))

(clim3:define-command delete-row ()
  (let* ((demo (current-demo))
	 (rows (rows demo)))
    (unless (zerop (clim3:zone-count rows))
      (clim3:delete-zone rows 0))
    (show-count demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that scrolls its contents when the wheel is turned while
;;; the pointer is inside.

(defclass wheel-area (clim3:pile)
  ;; How far the wheel has been turned beyond the last whole line, and
  ;; the last whole pixel, that the contents have moved by.
  ((%extra-lines :initform 0 :accessor extra-lines)
   (%extra-pixels :initform 0 :accessor extra-pixels)))

(defmethod clim3:handle-event ((zone wheel-area) (event clim3:scroll-event))
  (multiple-value-bind (lines extra-lines)
      (truncate (+ (extra-lines zone) (* 3 (clim3:event-dy event))))
    (multiple-value-bind (pixels extra-pixels)
	(truncate (+ (extra-pixels zone) (* 40 (clim3:event-dx event))))
      (setf (extra-lines zone) extra-lines
	    (extra-pixels zone) extra-pixels)
      (cond ((not (zerop lines))
	     (clim3:supply `(scroll-lines ,lines) 'clim3:command))
	    ((not (zerop pixels))
	     (clim3:supply `(scroll-sideways ,pixels) 'clim3:command)))
      t)))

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

;;; The scrollbars come after the scroll zone, so that they are laid
;;; out when the position of the rows is already final.
(defmethod make-zone ((demo scrolling))
  (let ((rows (rows demo)))
    (loop for number from 1 to *row-count*
	  do (clim3:insert-zone rows (label (row-text number)) (1- number)))
    (setf (scroller demo) (make-instance 'clamped-scroll :children rows))
    (clim3:border
     16
     (clim3:vbox*
      (make-tools)
      (clim3:vbrick 12)
      (clim3:hbox*
       (make-instance 'wheel-area
	 :children (list (panel (scroller demo) (clim3:make-color 1 1 1))))
       (clim3-gadgets:vscrollbar (scroller demo)))
      (clim3:hbox*
       (clim3-gadgets:hscrollbar (scroller demo))
       (clim3:hbrick 13))))))
