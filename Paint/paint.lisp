(cl:in-package #:clim3-paint)

(defgeneric clim3-ext:paint (zone))

;;; Return an object that represents everything, other than its size
;;; and its children, that determines what ZONE looks like.  A port
;;; that does not paint a zone again unless it has changed compares
;;; the return values of two calls to this function using EQUAL.
;;;
;;; A zone class with its own method on PAINT should have a method on this
;;; function as well, even if nothing that it paints can change.  Without
;;; one, a port can not know whether an instance looks the same, and it
;;; paints all of it again each time that something else in the window has
;;; changed.  A method that is only inherited does not count.
(defgeneric clim3-ext:appearance (zone)
  (:method (zone)
    (declare (ignore zone))
    nil))

(setf clim3-zone::*display-functions*
      (list* #'clim3-ext:paint #'clim3-ext:appearance
	     clim3-zone::*display-functions*))

(defmethod clim3-ext:paint ((zone clim3:input))
  nil)

;;; Return true if ZONE gets a pixel that its size does not give it.
(defun thin-p (zone)
  (< (* clim3-ext:*scale* (min (clim3:width zone) (clim3:height zone))) 1))

;;; The children that are thinner than a pixel share it with a neighbor.
;;; They come last, unless the depths say otherwise, so that they are not
;;; painted over.
(defmethod clim3-ext:paint ((zone clim3-ext:compound-mixin))
  (let ((later-p (and (< clim3-ext:*scale* 1)
		      (typep zone 'clim3-ext:child-depth-insignificant-mixin)))
	(thin-children '()))
    (flet ((paint-child (child)
	     (clim3:with-zone child
	       (clim3-ext:paint child))))
      (clim3-ext:map-over-children-bottom-to-top
       (lambda (child)
	 (if (and later-p (thin-p child))
	     (push child thin-children)
	     (paint-child child)))
       zone)
      (mapc #'paint-child (nreverse thin-children)))))

