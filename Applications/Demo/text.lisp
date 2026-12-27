(cl:in-package #:clim3-demo-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(defparameter *minimum-width* 40)

(defparameter *maximum-width* 360)

(define-demo text
    (;; The width of the line that is cut.
     (%line-width :initform 240 :accessor line-width)
     ;; A WRAP that contains the line that is cut.
     (%line-wrap :initform (clim3:wrap) :reader line-wrap)
     ;; The line has the first one of these text styles.
     (%line-styles :initform (sample-styles 14) :accessor line-styles))
  :title "Text"
  :group :graphics
  :page-width 900
  :page-height 510
  :documentation "Text styles, and the measurements of text."
  :commands (change-width next-style choose-style)
  :keystrokes (((:left) (change-width -20))
	       ((:right) (change-width 20))
	       ((#\s) next-style)
	       ((#\c) choose-style)))

(defparameter *sample-faces*
  '((:free :serif :roman) (:free :sans (:bold :oblique))
    (:free :fixed :roman) (:camfer :sans :roman)))

(defun sample-styles (size)
  (loop for (foundry family face) in *sample-faces*
	collect (clim3:text-style foundry family face size)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A table of text styles.

(defparameter *faces*
  '((:free :serif :roman) (:free :serif :bold)
    (:free :serif :italic) (:free :serif (:bold :italic))
    (:free :sans :roman) (:free :sans :bold)
    (:free :sans :oblique) (:free :sans (:bold :oblique))
    (:free :fixed :roman) (:free :fixed :bold)
    (:free :fixed :oblique) (:free :fixed (:bold :oblique))
    (:camfer :sans :roman)))

(defparameter *sizes* '(9 12 16))

(defun face-name (foundry family face)
  (format nil "~:[~(~a~)~;~:*~*camfer ~(~a~)~] ~(~{~a~^ ~}~)"
	  (eq foundry :camfer) family (if (listp face) face (list face))))

;;; The column that contains the names, and then one for each size.  A
;;; column of a grid that has zones of different widths would be too
;;; narrow for the widest one.
(defparameter *column-widths* '(158 80 102 134))

(defun cell (column zone)
  (clim3:hbrick (elt *column-widths* column)
		(clim3:border 2 (clim3:left zone))))

(defun table-zone ()
  (let ((cells (make-array (list (1+ (length *faces*))
				 (1+ (length *sizes*))))))
    (setf (aref cells 0 0) (cell 0 (label "")))
    (loop for size in *sizes*
	  for column from 1
	  do (setf (aref cells 0 column)
		   (cell column (label (format nil "~d points" size)))))
    (loop for (foundry family face) in *faces*
	  for row from 1
	  do (setf (aref cells row 0)
		   (cell 0 (label (face-name foundry family face))))
	     (loop for size in *sizes*
		   for column from 1
		   do (setf (aref cells row column)
			    (cell column
				  (label "Quick fox"
					 (clim3:text-style
					  foundry family face size))))))
    (clim3:grid cells)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Measurements of text.

;;; A zone that shows a text, and behind it the box that the
;;; measurements of the text give.  The box contains the ink, and the
;;; baseline is as long as the text is wide.  The zone is larger than
;;; the box, so that anything painted outside the box can be seen.
(defclass measured-text (clim3:monochrome)
  ((%style :initarg :style :reader style)
   (%chars :initarg :chars :reader chars))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 330 330 330)
		     :vsprawl (clim3-sprawl:sprawl 64 64 64)))

(defparameter *margin* 12)

(defparameter *box-color* (clim3:make-color 1.0 0.9 0.6))

(defparameter *baseline-color* (clim3:make-color 0.8 0.3 0.2))

;;; Return the left and the right edge of the box as two values.  They
;;; are relative to the left edge of the text.
(defun box-edges (zone port)
  (multiple-value-bind (left right)
      (clim3:text-ink-extents port (style zone) (chars zone))
    (values left right)))

(defmethod clim3-ext:appearance ((zone measured-text))
  (list* (chars zone) (style zone) (call-next-method)))

(defmethod clim3-ext:paint ((zone measured-text))
  (let* ((port clim3:*port*)
	 (style (style zone))
	 (width (clim3:text-width port style (chars zone)))
	 (ascent (clim3:text-style-ascent port style))
	 (descent (clim3:text-style-descent port style)))
    (multiple-value-bind (left right) (box-edges zone port)
      ;; The baseline is a row of pixels between the ascent and the
      ;; descent.
      (clim3:with-area ((+ *margin* left) *margin*
			(- right left) (+ ascent 1 descent))
	(clim3:paint-opaque *box-color*)))
    (clim3:with-area (*margin* (+ *margin* ascent) width 1)
      (clim3:paint-opaque *baseline-color*))
    (clim3:with-position (*margin* *margin*)
      (clim3:paint-text (chars zone) style (clim3:color zone)))))

(defparameter *measured-chars* "Type, jug; Quay!")

(defun measurements-zone ()
  (clim3:vbox
   (loop for style in (sample-styles 20)
	 collect (clim3:vsnug
		  (clim3:left
		   (panel (make-instance 'measured-text
			    :style style
			    :chars *measured-chars*
			    :color *ink*)
			  (clim3:make-color 1 1 1))))
	 collect (clim3:vbrick 6))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A line that is cut so that it fits in its zone.

(defclass cut-line (clim3:monochrome)
  ((%style :initarg :style :reader style)
   (%chars :initarg :chars :reader chars))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

;;; Return the part of the characters of ZONE that there is room for.
(defun visible-chars (zone port)
  (let ((chars (chars zone)))
    (subseq chars 0 (clim3:text-prefix-length
		     port (style zone) chars (clim3:width zone)))))

(defmethod clim3-ext:appearance ((zone cut-line))
  (list* (chars zone) (style zone) (call-next-method)))

(defmethod clim3-ext:paint ((zone cut-line))
  (clim3:paint-text (visible-chars zone clim3:*port*)
		    (style zone) (clim3:color zone)))

(defparameter *line* "A quick brown fox jumps over the lazy dog")

(defun update-line (demo)
  (setf (clim3:children (line-wrap demo))
	(clim3:brick
	 (line-width demo) 32
	 (panel (make-instance 'cut-line
		  :style (first (line-styles demo))
		  :chars *line*
		  :color *ink*)
		(clim3:make-color 1 1 1)))))

(clim3:define-command change-width (amount)
  (let ((demo (current-demo)))
    (setf (line-width demo)
	  (max *minimum-width*
	       (min *maximum-width* (+ (line-width demo) amount))))
    (update-line demo)))

(clim3:define-command next-style ()
  (let ((demo (current-demo)))
    (setf (line-styles demo)
	  (append (rest (line-styles demo))
		  (list (first (line-styles demo)))))
    (update-line demo)))

(clim3:define-command choose-style ()
  (let* ((demo (current-demo))
	 (styles (line-styles demo))
	 (style (clim3:menu-choose
		 (loop for face in *sample-faces*
		       for style in (sample-styles 14)
		       collect (cons (apply #'face-name face)
				     (find style styles
					   :test #'clim3:text-style-equal)))
		 :anchor (line-wrap demo)
		 :default (first styles))))
    (unless (null style)
      (setf (line-styles demo)
	    (append (member style styles) (ldiff styles (member style styles))))
      (update-line demo))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo text))
  (update-line demo)
  (clim3:border
   16
   (clim3:hbox*
    (clim3:hsnug
     (clim3:vbox*
      (heading "Styles")
      (clim3:vbrick 4)
      (clim3:vsnug (clim3:hsnug (table-zone)))
      (clim3:sponge)))
    (clim3:hbrick 24)
    (clim3:vbox*
     (heading "Width, ascent, and descent")
     (clim3:vbrick 6)
     (measurements-zone)
     (clim3:vbrick 10)
     (heading "Cut to fit")
     (clim3:vbrick 6)
     (clim3:vsnug (clim3:left (line-wrap demo)))
     (clim3:vbrick 10)
     (toolbar (command-button "Narrower" '(change-width -20))
	      (command-button "Wider" '(change-width 20))
	      (command-button "Next style" 'next-style))
     (clim3:vbrick 8)
     (toolbar (command-button "Choose a style" 'choose-style))
     (clim3:sponge)))))

(defmethod action-useful-p ((demo text) action)
  (if (and (consp action) (eq (first action) 'change-width))
      (<= *minimum-width* (+ (line-width demo) (second action))
	  *maximum-width*)
      t))
