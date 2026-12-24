(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Outline.
;;;
;;; An outline is an atomic zone that paints a band along its edges, and
;;; nothing inside the band.  A thickness or a color that is not given
;;; is the one of the theme at the time the zone is painted.

(defclass outline (clim3:standard-zone
		   clim3-ext:atomic-mixin)
  ((%thickness :initform nil :initarg :thickness)
   (%color :initform nil :initarg :color))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defun current-thickness (outline)
  (or (slot-value outline '%thickness) (outline-thickness *theme*)))

(defun current-color (outline)
  (or (slot-value outline '%color) (outline-color *theme*)))

(defmethod clim3-ext:appearance ((zone outline))
  (list (current-thickness zone) (current-color zone)))

(defmethod clim3-ext:paint ((zone outline))
  (let ((thickness (current-thickness zone))
	(color (current-color zone))
	(width (clim3:width zone))
	(height (clim3:height zone)))
    (flet ((paint-area (hpos vpos width height)
	     (clim3:with-area (hpos vpos width height)
	       (clim3:paint-opaque color))))
      (cond ((zerop thickness)
	     nil)
	    ((>= (* 2 thickness) (min width height))
	     (clim3:paint-opaque color))
	    (t
	     (let ((inner-height (- height (* 2 thickness))))
	       (paint-area 0 0 width thickness)
	       (paint-area 0 (- height thickness) width thickness)
	       (paint-area 0 thickness thickness inner-height)
	       (paint-area (- width thickness) thickness
			   thickness inner-height)))))))

(defun outline (&key thickness color)
  (check-type thickness (or null (integer 0)))
  (make-instance 'outline :thickness thickness :color color))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DECORATED.
;;;
;;; A decorated zone has one child, the CONTENT, that determines its
;;; sprawls together with the space around the content.  BEFORE is the
;;; size of the space to the left of the content and above it, and AFTER
;;; is the size of the space to the right of it and below it.  The other
;;; children are decorations, and they fill the entire zone.

(defclass decorated (clim3:pile)
  ((%content :initarg :content :reader content)
   (%before :initarg :before :reader before)
   (%after :initarg :after :reader after)))

(defun make-decorated (class content before after decorations)
  (make-instance class
    :content content
    :before before
    :after after
    :children (cons content decorations)))

(defun add-space (sprawl space)
  (let ((max-size (clim3-sprawl:max-size sprawl)))
    (clim3-sprawl:sprawl (+ (clim3-sprawl:min-size sprawl) space)
			 (+ (clim3-sprawl:size sprawl) space)
			 (if (null max-size) nil (+ max-size space)))))

(defmethod clim3-ext:compute-hsprawl ((zone decorated))
  (clim3-ext:ensure-hsprawl-valid (content zone))
  (setf (clim3-ext:hsprawl zone)
	(add-space (clim3:hsprawl (content zone))
		   (+ (before zone) (after zone)))))

(defmethod clim3-ext:compute-vsprawl ((zone decorated))
  (clim3-ext:ensure-vsprawl-valid (content zone))
  (setf (clim3-ext:vsprawl zone)
	(add-space (clim3:vsprawl (content zone))
		   (+ (before zone) (after zone)))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone decorated))
  (clim3-ext:height-depends-on-width-p (content zone)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone decorated) width)
  (let ((space (+ (before zone) (after zone))))
    (add-space (clim3-ext:vsprawl-for-width
		(content zone) (max 0 (- width space)))
	       space)))

(defun impose-area (zone hpos vpos width height)
  (setf (clim3-ext:hpos zone) hpos)
  (setf (clim3-ext:vpos zone) vpos)
  (clim3-ext:impose-size zone (max 0 width) (max 0 height)))

(defmethod clim3-ext:impose-child-layouts ((zone decorated))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(content (content zone))
	(before (before zone))
	(space (+ (before zone) (after zone))))
    (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
    (clim3-ext:vsprawl-for-width content (max 0 (- width space)))
    (impose-area content before before (- width space) (- height space))
    (clim3-ext:map-over-children
     (lambda (child)
       (unless (eq child content)
	 (clim3-ext:vsprawl-for-width child width)
	 (impose-area child 0 0 width height)))
     zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function FRAMED.
;;;
;;; Return a zone that shows ZONE inside an outline.  PADDING is the size
;;; of the space between the two.  If BACKGROUND is not NIL, then it is a
;;; color that is painted behind ZONE and behind the padding.

(defun framed (zone &key (padding 0)
		      (thickness (outline-thickness *theme*))
		      color background)
  (check-type padding (integer 0))
  (check-type thickness (integer 0))
  (let ((space (+ padding thickness))
	(decorations '()))
    (unless (null background)
      (let ((opaque (clim3:opaque background)))
	(setf (clim3:depth opaque) (1+ (clim3:depth zone)))
	(push opaque decorations)))
    (unless (zerop thickness)
      (let ((outline (outline :thickness thickness :color color)))
	(setf (clim3:depth outline) (clim3:depth zone))
	(push outline decorations)))
    (make-decorated 'decorated zone space space decorations)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function SHADOWED.
;;;
;;; Return a zone that shows ZONE with a shadow to the right and below.
;;; The shadow has the shape of ZONE and is moved by OFFSET.  Only the
;;; part of it that ZONE does not cover is painted, so a translucent zone
;;; does not become darker.

(defclass shadowed (decorated)
  ((%right-part :initarg :right-part :reader right-part)
   (%bottom-part :initarg :bottom-part :reader bottom-part)))

(defmethod clim3-ext:impose-child-layouts :after ((zone shadowed))
  (let* ((offset (after zone))
	 (content-width (clim3:width (content zone)))
	 (content-height (clim3:height (content zone))))
    ;; If ZONE is smaller than OFFSET, then its shadow does not touch it.
    (impose-area (right-part zone)
		 (max content-width offset) offset
		 (min content-width offset) (- content-height offset))
    (impose-area (bottom-part zone)
		 offset (max content-height offset)
		 content-width (min content-height offset))))

(defun shadowed (zone &key (offset 4) (opacity 0.3))
  (check-type offset (integer 0))
  (let ((right-part (clim3:darken opacity))
	(bottom-part (clim3:darken opacity)))
    (make-instance 'shadowed
      :content zone
      :before 0
      :after offset
      :right-part right-part
      :bottom-part bottom-part
      :children (list zone right-part bottom-part))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function LABELLED.
;;;
;;; Return a zone that shows ZONE with LABEL next to it.  LABEL is a zone
;;; or a string.  It has its natural size, and all additional space goes
;;; to ZONE if ZONE can use it.

;;; In these two classes, the size of the label does not limit the size
;;; of the zone that it belongs to, as it would in an ordinary box.

(defclass labelled-vbox (clim3:vbox) ())

(defmethod clim3-ext:compute-hsprawl ((zone labelled-vbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(clim3-sprawl:combine-by-maximum
	 (mapcar #'clim3:hsprawl (clim3:children zone)))))

(defclass labelled-hbox (clim3:hbox) ())

(defmethod clim3-ext:compute-vsprawl ((zone labelled-hbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(clim3-sprawl:combine-by-maximum
	 (mapcar #'clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone labelled-hbox) width)
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let ((children (clim3:children zone)))
    (clim3-sprawl:combine-by-maximum
     (mapcar #'clim3-ext:vsprawl-for-width
	     children
	     (clim3-sprawl:sizes-in-series
	      (mapcar #'clim3:hsprawl children) width)))))

;;; ALIGN is one of :LEFT, :CENTER, and :RIGHT if SIDE is :TOP or
;;; :BOTTOM, and one of :TOP, :CENTER, and :BOTTOM otherwise.
(defun labelled (zone label
		 &key (side :top)
		   (align (if (member side '(:top :bottom)) :left :center)))
  (clim3-ext:check-unconnected
   (if (stringp label) (list zone) (list zone label)))
  (let* ((label (if (stringp label) (text label) label))
	 (aligned (ecase side
		    ((:top :bottom)
		     (ecase align
		       (:left (clim3:left label))
		       (:center (clim3:center label))
		       (:right (clim3:right label))))
		    ((:left :right)
		     (ecase align
		       (:top (clim3:top label))
		       (:center (clim3:center label))
		       (:bottom (clim3:bottom label))))))
	 (snug (clim3:hsnug (clim3:vsnug aligned))))
    (make-instance (if (member side '(:top :bottom))
		       'labelled-vbox
		       'labelled-hbox)
      :children (if (member side '(:top :left))
		    (list snug zone)
		    (list zone snug)))))
