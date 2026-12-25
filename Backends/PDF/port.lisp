(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The port.
;;;
;;; A PDF port writes the operations that paint a zone to the page that is
;;; being printed.  The coordinate system of a page is set up in such a
;;; way that the operations use the coordinates of the zones.

(defclass pdf-port (clim3-port:clipping-port)
  ((%objects :initform (make-objects) :reader objects)
   ;; The object numbers of the pages, last page first.
   (%pages :initform '() :accessor pages)
   ;; The numbers of the objects that all pages refer to.
   (%page-tree :accessor page-tree)
   (%resources :accessor resources)
   ;; Lengths in points.
   (%paper-width :initarg :paper-width :reader paper-width)
   (%paper-height :initarg :paper-height :reader paper-height)
   (%margin :initarg :margin :reader margin)
   ;; The size in points of a pixel.
   (%scale :initarg :scale :reader scale)
   ;; For each category of resources, a table that maps what a resource
   ;; looks like to a number.  The name of a resource is a letter that
   ;; stands for the category followed by the number of its object.
   (%fonts :initform (make-hash-table :test #'equal) :reader fonts)
   ;; The fonts with the glyphs that the fonts of the text styles do not have.
   ;; See GLYPH-CODE.
   (%drawn-fonts :initform '() :accessor drawn-fonts)
   (%drawn-glyphs :initform (make-hash-table :test #'equal)
		  :reader drawn-glyphs)
   ;; What is printed can not be corrected later.
   (%patient-fonts :initform (clim3-fonts:make-patient-fonts)
		   :reader patient-fonts)
   (%images :initform (make-hash-table :test #'equal) :reader images)
   (%patterns :initform (make-hash-table :test #'equal) :reader patterns)
   (%shadings :initform (make-hash-table :test #'equal) :reader shadings)
   (%opacities :initform (make-hash-table :test #'equal) :reader opacities)
   ;; The stream for the operations of the current page, and the matrix
   ;; that maps pixels to points on that page.
   (%operations :initform nil :accessor operations)
   (%matrix :initform nil :accessor matrix)
   ;; The part of the graphics state that is known: the clipping region
   ;; and the ink, or NIL.
   (%current-clip :initform nil :accessor current-clip)
   (%current-ink :initform nil :accessor current-ink)))

(defmethod initialize-instance :after ((port pdf-port) &key)
  (setf (page-tree port) (allocate-object (objects port))
	(resources port) (allocate-object (objects port))))

(defmethod clim3-ext:text-style-font ((port pdf-port) text-style)
  (clim3-fonts:with-patient-fonts ((patient-fonts port))
    (call-next-method)))

(defmethod clim3-ext:paints-pixels-p ((port pdf-port))
  nil)

(defun emit (port control &rest arguments)
  (format (operations port) "~?~%" control arguments))

;;; Return the value for KEY in TABLE, or make it by calling FUNCTION.
(defun ensure-resource (table key function)
  (or (gethash key table)
      (setf (gethash key table) (funcall function))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Clipping.

;;; There are no pixels on a page, so everything is where it is exactly.
(defmethod edge-position ((port pdf-port) position)
  position)

(defun remove-clip (port)
  (unless (null (current-clip port))
    (emit port "Q")
    (setf (current-clip port) nil
	  (current-ink port) nil)))

;;; Make sure that operations have no effect outside the clipping region.
(defun use-clip (port)
  (let ((clip (list *hstart* *vstart* *hend* *vend*)))
    (unless (equal clip (current-clip port))
      (remove-clip port)
      (emit port "q ~a re W n"
	    (decimals (list *hstart* *vstart*
			    (- *hend* *hstart*) (- *vend* *vstart*))))
      (setf (current-clip port) clip
	    (current-ink port) nil))))

;;; Make sure that operations that stay inside the clipping region are
;;; possible.
(defun use-surrounding-clip (port)
  (unless (null (current-clip port))
    (destructuring-bind (hstart vstart hend vend) (current-clip port)
      (unless (and (<= hstart *hstart*) (<= vstart *vstart*)
		   (>= hend *hend*) (>= vend *vend*))
	(remove-clip port)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Inks.

(defun opacity-name (port opacity)
  (let ((opacity (decimal opacity)))
    (format nil "G~d"
	    (ensure-resource
	     (opacities port) opacity
	     (lambda ()
	       (add-object (objects port) "<< /ca ~a /CA ~:*~a >>" opacity))))))

;;; Use INK for the operations that follow.  Clipping must be set up
;;; before.
(defun use-ink (port ink)
  (let ((appearance (list (clim3-color:ink-appearance ink)
			  (if (typep ink 'clim3:tile)
			      (list *zone-hpos* *zone-vpos* clim3-ext:*scale*)
			      '()))))
    (unless (equal appearance (current-ink port))
      (if (typep ink 'clim3:tile)
	  (let ((name (pattern-name port ink)))
	    (emit port "/~a gs /Pattern cs /~a scn /Pattern CS /~:*~a SCN"
		  (opacity-name port 1) name))
	  (destructuring-bind (red green blue opacity)
	      (clim3-color:ink-components ink)
	    (emit port "/~a gs ~a rg ~:*~a RG"
		  (opacity-name port opacity)
		  (decimals (list red green blue)))))
      (setf (current-ink port) appearance))))
