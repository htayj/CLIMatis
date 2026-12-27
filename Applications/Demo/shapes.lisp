(cl:in-package #:clim3-demo-shapes)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(defparameter *minimum-sides* 3)

(defparameter *maximum-sides* 12)

(define-demo shapes
    (;; The zone that shows a polygon.
     (%polygon :initform nil :accessor polygon)
     ;; A WRAP that contains the number of sides as a text.
     (%sides-wrap :initform (clim3:wrap) :reader sides-wrap))
  :title "Shapes"
  :group :graphics
  :page-width 860
  :page-height 360
  :documentation "Zones that paint polygons, trapezoids, and paths."
  :commands (change-sides toggle-hole)
  :keystrokes (((#\+) (change-sides 1))
	       ((#\=) (change-sides 1))
	       ((#\-) (change-sides -1))
	       ((#\h) toggle-hole)))

(defparameter *canvas-size* 240)

;;; A zone that paints itself, and that has a fixed size.
(defclass canvas (clim3:monochrome)
  ()
  (:default-initargs
   :hsprawl (clim3-sprawl:sprawl *canvas-size* *canvas-size* *canvas-size*)
   :vsprawl (clim3-sprawl:sprawl *canvas-size* *canvas-size* *canvas-size*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Polygons.

(defclass polygon (canvas)
  ((%sides :initarg :sides :accessor sides)
   ;; An angle in radians, clockwise.
   (%turn :initform 0 :accessor turn)
   (%hole-p :initarg :hole-p :accessor hole-p)))

;;; Without this method, a port would not notice that the polygon must
;;; be painted again when it has a different number of sides or has been
;;; turned.
(defmethod clim3-ext:appearance ((zone polygon))
  (list (call-next-method) (sides zone) (hole-p zone) (turn zone)))

;;; Return the corners of a regular polygon in the center of a canvas.
;;; The first corner is at the top if TURN is 0.
(defun regular-polygon (sides radius turn)
  (loop with center = (/ *canvas-size* 2)
	for i from 0 below sides
	for angle = (+ turn (* 2 pi (/ i sides)))
	collect (flet ((coordinate (offset)
			 (+ center (/ (round (* 16 radius offset)) 16d0))))
		  (cons (coordinate (sin angle))
			(coordinate (- (cos angle)))))))

(defmethod clim3-ext:paint ((zone polygon))
  (clim3:paint-polygons
   (cons (regular-polygon (sides zone) 110 (turn zone))
	 (if (hole-p zone)
	     (list (regular-polygon (sides zone) 50 (turn zone)))
	     '()))
   (clim3:color zone)))

;;; The polygon is turned by dragging it.

(defun direction (hpos vpos)
  (let ((center (/ *canvas-size* 2d0)))
    (atan (- vpos center) (- hpos center))))

(defmethod clim3-ext:accepts-press-p ((zone polygon) event)
  (clim3:event-matches-p event :select))

(defmethod clim3:handle-event
    ((zone polygon) (event clim3:button-press-event))
  (when (clim3:event-matches-p event :select)
    (let* ((before (turn zone))
	   (grip (- (multiple-value-call #'direction
		      (clim3:event-position event zone))
		    before)))
      (clim3:track-pointer zone
	:motion (lambda (hpos vpos)
		  (setf (turn zone) (- (direction hpos vpos) grip)))
	:end (lambda (hpos vpos)
	       (declare (ignore vpos))
	       (when (null hpos)
		 (setf (turn zone) before)))))
    t))

(defun update-sides (demo)
  (setf (clim3:children (sides-wrap demo))
	(clim3:center
	 (label (format nil "~d sides" (sides (polygon demo)))))))

(clim3:define-command change-sides (amount)
  (let* ((demo (current-demo))
	 (polygon (polygon demo)))
    (setf (sides polygon)
	  (max *minimum-sides*
	       (min *maximum-sides* (+ (sides polygon) amount))))
    (update-sides demo)))

(clim3:define-command toggle-hole ()
  (let ((polygon (polygon (current-demo))))
    (setf (hole-p polygon) (not (hole-p polygon)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Trapezoids.

(defclass lamp (canvas) ())

;;; The elements of a trapezoid are the vertical positions of the top
;;; and the bottom, and then the horizontal positions of the left side
;;; at the top and at the bottom, and of the right side at the top and
;;; at the bottom.
(defparameter *lamp-shade* '((20d0 100d0 90d0 40d0 150d0 200d0)))

(defparameter *lamp-foot*
  '((100d0 180d0 115d0 115d0 125d0 125d0)
    (180d0 200d0 115d0 70d0 125d0 170d0)
    (200d0 210d0 70d0 70d0 170d0 170d0)))

(defparameter *foot-color* (clim3:make-color 0.35 0.25 0.2))

(defmethod clim3-ext:appearance ((zone lamp))
  (call-next-method))

(defmethod clim3-ext:paint ((zone lamp))
  (clim3:paint-trapezoids *lamp-shade* (clim3:color zone))
  (clim3:paint-trapezoids *lamp-foot* *foot-color*))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paths.

;;; A zone that shows one wave for each stroke width from 1 to 8.
(defclass waves (canvas) ())

(defun wave (vpos)
  (loop for hpos from 15 to (- *canvas-size* 15) by 3
	collect (cons (coerce hpos 'double-float)
		      (+ vpos (* 7 (sin (/ hpos 12d0)))))))

(defmethod clim3-ext:appearance ((zone waves))
  (call-next-method))

(defmethod clim3-ext:paint ((zone waves))
  (loop for stroke-width from 1 to 8
	for vpos from 20 by 28
	do (clim3:paint-paths (list (wave vpos))
			      (clim3:color zone) stroke-width)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defparameter *canvas-color* (clim3:make-color 1 1 1))

(defun section (title canvas)
  (clim3:vbox*
   (heading title)
   (clim3:vbrick 6)
   (clim3:vsnug (clim3:left (panel canvas *canvas-color*)))))

(defmethod make-zone ((demo shapes))
  (setf (polygon demo)
	(make-instance 'polygon
	  :color (clim3:make-color 0.2 0.45 0.7) :sides 5 :hole-p t))
  (update-sides demo)
  (clim3:border
   20
   (clim3:vbox*
    (clim3:hbox*
     (section "Polygons" (polygon demo))
     (clim3:hbrick 24)
     (section "Trapezoids"
	      (make-instance 'lamp :color (clim3:make-color 0.9 0.7 0.2)))
     (clim3:hbrick 24)
     (section "Paths, 1 to 8 pixels wide"
	      (make-instance 'waves :color (clim3:make-color 0.6 0.2 0.4))))
    (clim3:vbrick 12)
    (toolbar (clim3:hbrick 32 (command-button "-" '(change-sides -1)))
	     (clim3:hbrick 70 (sides-wrap demo))
	     (clim3:hbrick 32 (command-button "+" '(change-sides 1)))
	     (command-button "Hole" 'toggle-hole)
	     (label "Drag the polygon to turn it."))
    (clim3:sponge))))

(defmethod action-useful-p ((demo shapes) action)
  (if (and (consp action) (eq (first action) 'change-sides))
      (<= *minimum-sides* (+ (sides (polygon demo)) (second action))
	  *maximum-sides*)
      t))
