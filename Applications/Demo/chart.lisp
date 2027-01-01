(cl:in-package #:clim3-demo-chart)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo chart
    ((%chart :initform nil :accessor chart)
     ;; A WRAP that contains an image of the chart.
     (%picture-wrap :initform (clim3:wrap) :reader picture-wrap)
     (%pathname :initform (merge-pathnames "clim3-chart.pdf"
					   (user-homedir-pathname))
		:accessor document-pathname))
  :title "Chart"
  :group :graphics
  :page-width 780
  :page-height 420
  :documentation "Hatches, contrasting colors and dashes, and printing."
  :commands (take-picture print-chart)
  :keystrokes (((#\t) take-picture)
	       ((#\p) print-chart)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The chart.

(defparameter *chart-width* 460)

(defparameter *chart-height* 300)

;;; The vertical position of the axis.
(defparameter *base* 260)

(defparameter *quarters* '("Spring" "Summer" "Autumn" "Winter"))

(defparameter *amounts* '(90 170 130 60))

(defparameter *series*
  '((40 80 60 120) (150 110 190 170) (200 215 185 95)))

(defparameter *series-names* '("North" "South" "West"))

(defun quarter-hpos (index)
  (+ 80 (* 100 index)))

(defun bars ()
  (loop for amount in *amounts*
	for kind in '(:horizontal :rising :vertical :falling)
	for color in (clim3:contrasting-colors 4)
	for i from 0
	for hpos = (quarter-hpos i)
	for top = (- *base* amount)
	collect (clim3:rectangle (- hpos 30) top (+ hpos 30) *base*
				 :ink (clim3:hatch kind color :spacing 6
						   :background *paper*))
	collect (clim3:rectangle (- hpos 30) top (+ hpos 30) *base*
				 :ink color :filled nil)
	collect (clim3:at hpos (- top 4) (label (princ-to-string amount) 'clim3:ordinary-text *ink*)
			  :halign :center :valign :bottom)))

(defun lines ()
  (loop for series in *series*
	for name in *series-names*
	for color in (clim3:contrasting-colors (length *series*))
	for dashes in (clim3:contrasting-dashes (length *series*) :thickness 2)
	collect (clim3:polyline
		 (loop for value in series
		       for i from 0
		       collect (cons (quarter-hpos i) (- *base* value)))
		 :ink color
		 :line-style (clim3:line-style :thickness 2 :dashes dashes))
	collect (clim3:at (+ (quarter-hpos (1- (length series))) 34)
			  (- *base* (first (last series)))
			  (label name *label-style* color)
			  :halign :left :valign :center)))

(defun make-chart ()
  (clim3:brick
   *chart-width* *chart-height*
   (clim3:pile*
    ;; What is drawn later is on top.
    (clim3:bboard
     (reverse
      (append (bars)
	      (lines)
	      (list (clim3:line 30 *base* (- *chart-width* 20) *base*))
	      (loop for quarter in *quarters*
		    for i from 0
		    collect (clim3:at (quarter-hpos i) (+ *base* 20)
				      (label quarter 'clim3:ordinary-text *ink*)
				      :halign :center :valign :baseline)))))
    (clim3:opaque *paper*))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command take-picture ()
  (let ((demo (current-demo)))
    (setf (clim3:children (picture-wrap demo))
	  (clim3:image (clim3:zone-pixels (chart demo))
		       :width (floor *chart-width* 2)))))

(clim3:define-command print-chart ()
  (let* ((demo (current-demo))
	 (pathname (document-pathname demo)))
    (handler-case
	(progn
	  (clim3-pdf:with-document (port pathname :title "Chart")
	    (clim3-pdf:print-page (chart demo) port))
	  (show-message (format nil "Printed to ~a" pathname)))
      (file-error (condition)
	(show-message (substitute #\Space #\Newline
				  (format nil "Can not write ~a: ~a"
					  pathname condition))
		      'clim3:error-message)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defmethod make-zone ((demo chart))
  (setf (chart demo) (make-chart))
  (clim3:border
   20
   (clim3:vbox*
    (clim3:hbox*
     (clim3:vbox* (heading "Chart")
		  (clim3:vbrick 6)
		  (chart demo))
     (clim3:hbrick 24)
     (clim3:vbox* (heading "Picture of the chart")
		  (clim3:vbrick 6)
		  (clim3:brick (floor *chart-width* 2)
			       (floor *chart-height* 2)
			       (picture-wrap demo))
		  (clim3:sponge))
     (clim3:sponge))
    (clim3:vbrick 12)
    (toolbar (command-button "Take picture" 'take-picture)
	     (command-button "Print" 'print-chart)
	     (label (format nil "Print writes ~a" (document-pathname demo))))
    (clim3:sponge))))
