(in-package #:clim3-graphics)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Image zone.
;;;
;;; An image zone has individual color and alpha values for each
;;; pixel.  The array that it is created from is copied.  There is one
;;; pixel for each unit of the zone.  When the zone is scaled, it is painted
;;; from the original image, which can have more.

(defclass clim3:image (clim3:standard-zone
		       clim3-ext:atomic-mixin)
  ((%pixels :initarg :pixels :reader clim3:pixels)
   (%source :initform nil :initarg :source :reader source)
   ;; This has an initarg so that an update takes it from the new zone,
   ;; together with the pixels.
   (%solid-p :initform nil :initarg :solid-p :reader solid-p)))

;;; If only one of WIDTH and HEIGHT is given, then the image keeps its
;;; proportions.
(defun clim3:image (pixels &key width height)
  (let ((source (clim3-color:ensure-image-array pixels)))
    (destructuring-bind (source-height source-width) (array-dimensions source)
      (flet ((proportional (size other-size other-source-size)
	       (max 1 (round (* size other-size) other-source-size))))
	(make-instance 'clim3:image
	  :source source
	  :pixels
	  (cond ((and (null width) (null height))
		 source)
		((null height)
		 (clim3-color:scale-image-array
		  source width (proportional source-height width source-width)))
		((null width)
		 (clim3-color:scale-image-array
		  source (proportional source-width height source-height) height))
		(t
		 (clim3-color:scale-image-array source width height))))))))

(defmethod initialize-instance :after ((zone clim3:image) &key pixels source)
  (let ((copy (clim3-color:copy-image-array pixels)))
    (setf (slot-value zone '%pixels) copy)
    (setf (slot-value zone '%source)
	  (if (or (null source) (eq source pixels))
	      copy
	      (clim3-color:copy-image-array source)))
    (setf (slot-value zone '%solid-p)
	  (clim3-color:solid-image-p (source zone)))
    (destructuring-bind (height width) (array-dimensions copy)
      (setf (clim3:hsprawl zone) (clim3-sprawl:sprawl width width width)
	    (clim3:vsprawl zone) (clim3-sprawl:sprawl height height height)))))

;;; The arrays are copies, so nobody is supposed to modify them.
(defmethod clim3-ext:appearance ((zone clim3:image))
  (cons (clim3:pixels zone) (source zone)))

;;; The zone can be larger than the image.
(defmethod clim3-ext:covers-p ((zone clim3:image))
  (and (solid-p zone)
       (destructuring-bind (height width) (array-dimensions (clim3:pixels zone))
	 (and (<= (clim3:width zone) width)
	      (<= (clim3:height zone) height)))))

(defmethod clim3-ext:paint ((zone clim3:image))
  (let ((pixels (clim3:pixels zone)))
    (if (= clim3-ext:*scale* 1)
	(clim3:paint-image pixels)
	(clim3:paint-image (source zone)
			   :width (array-dimension pixels 1)
			   :height (array-dimension pixels 0)))))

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
  (clim3-color:ink-appearance (clim3:ink zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Opaque zone.

(defclass clim3:opaque (clim3:monochrome)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defun clim3:opaque (color)
  (make-instance 'clim3:opaque :color color))

(defmethod clim3-ext:appearance ((zone clim3:opaque))
  (call-next-method))

(defmethod clim3-ext:covers-p ((zone clim3:opaque))
  (clim3-color:solid-ink-p (clim3:ink zone)))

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

;;; There is no method on APPEARANCE, because the array of opacities belongs
;;; to the client, who can modify its elements.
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

(defmethod clim3-ext:appearance ((zone clim3:translucent))
  (call-next-method))

(defmethod clim3-ext:covers-p ((zone clim3:translucent))
  (clim3-color:solid-ink-p (clim3:ink zone)))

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
