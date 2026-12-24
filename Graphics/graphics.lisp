(in-package #:clim3-graphics)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Image zone.
;;;
;;; An image zone has individual color and alpha values for each
;;; pixel.

(defclass clim3:image (clim3:standard-zone
		       clim3-ext:atomic-mixin)
  ((%pixels :initarg :pixels :reader clim3:pixels)))

(defun clim3:image (pixels)
  (make-instance 'clim3:image :pixels pixels))

(defmethod initialize-instance :after ((zone clim3:image) &key pixels)
  (check-type pixels (array * (* *)))
  (let ((height (array-dimension pixels 0))
	(width (array-dimension pixels 1)))
    (setf (clim3:hsprawl zone) (clim3-sprawl:sprawl width width width)
	  (clim3:vsprawl zone) (clim3-sprawl:sprawl height height height))))

(defmethod clim3-ext:paint ((zone clim3:image))
  (clim3:paint-image (clim3:pixels zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Monochrome zone.
;;;
;;; A monochrome zone is one that uses only one ink, but different
;;; parts of the zone may use different alpha values. 

(defclass clim3:monochrome (clim3:standard-zone
			    clim3-ext:atomic-mixin)
  ((%ink :initarg :ink :initarg :color :accessor clim3:ink)))

(defmethod clim3:color ((zone clim3:monochrome))
  (clim3:color (clim3:ink zone)))

(defmethod clim3:opacity ((zone clim3:monochrome))
  (clim3:opacity (clim3:ink zone)))

;;; Give ZONE another color but let it keep its opacity.
(defgeneric (setf clim3:color) (color zone)
  (:method (color (zone clim3:monochrome))
    (setf (clim3:ink zone)
	  (if (typep (clim3:ink zone) 'clim3:pixel)
	      (clim3:make-pixel color (clim3:opacity zone))
	      color))
    color))

(defmethod clim3-ext:appearance ((zone clim3:monochrome))
  (clim3-color:ink-components (clim3:ink zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Opaque zone.

(defclass clim3:opaque (clim3:monochrome)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defun clim3:opaque (color)
  (make-instance 'clim3:opaque :color color))

(defmethod clim3-ext:paint ((zone clim3:opaque))
  (clim3:paint-rectangle (clim3:ink zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Masked zone.
;;; 
;;; A masked zone is a monochrome zone where the alpha values are
;;; taken from a mask.  A mask is a 2-dimensional array of alpha
;;; values, represented as floating-point numbers between 0 and 1.

(defclass clim3:masked (clim3:monochrome)
  ((%opacities :initarg :opacities :reader clim3:opacities)))

(defmethod initialize-instance :after ((zone clim3:masked) &key)
  (let ((dim (array-dimensions (clim3:opacities zone))))
    (setf (clim3:hsprawl zone)
	  (clim3-sprawl:sprawl (cadr dim) (cadr dim) (cadr dim)))
    (setf (clim3:vsprawl zone)
	  (clim3-sprawl:sprawl (car dim) (car dim) (car dim)))))

(defun clim3:masked (color opacities)
  (make-instance 'clim3:masked
		 :color color
		 :opacities opacities))

(defmethod clim3-ext:paint ((zone clim3:masked))
  (clim3:paint-mask (clim3:opacities zone) (clim3:ink zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Translucent zone.
;;; 
;;; A translucent zone is a monochrome zone with an opacity value that
;;; is uniform across the zone.

(defclass clim3:translucent (clim3:monochrome)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod initialize-instance :after
    ((zone clim3:translucent) &key (opacity nil opacity-p))
  (when opacity-p
    (setf (clim3:ink zone) (clim3:make-pixel (clim3:color zone) opacity))))

(defun clim3:translucent (color opacity)
  (make-instance 'clim3:translucent
		 :color color
		 :opacity opacity))

(defmethod clim3-ext:paint ((zone clim3:translucent))
  (clim3:paint-rectangle (clim3:ink zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Lighten zone.
;;;
;;; A lighten zone is a translucent zone that is completely white.

(defclass clim3:lighten (clim3:translucent)
  ()
  (:default-initargs :color (clim3:make-color 1 1 1)))

(defun clim3:lighten (opacity)
  (make-instance 'clim3:lighten :opacity opacity))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Darken zone.
;;;
;;; A darken zone is a translucent zone that is completely black.

(defclass clim3:darken (clim3:translucent)
  ()
  (:default-initargs :color (clim3:make-color 0 0 0)))

(defun clim3:darken (opacity)
  (make-instance 'clim3:darken :opacity opacity))
