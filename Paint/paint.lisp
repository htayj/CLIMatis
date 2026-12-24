(cl:in-package #:clim3-paint)

(defgeneric clim3-ext:paint (zone))

;;; Return an object that represents everything, other than its size
;;; and its children, that determines what ZONE looks like.  A port
;;; that does not paint a zone again unless it has changed compares
;;; the return values of two calls to this function using EQUAL.  A
;;; zone class with its own method on PAINT and with some state that
;;; can be modified should have a method on this function as well.
(defgeneric clim3-ext:appearance (zone)
  (:method (zone)
    (declare (ignore zone))
    nil))

(defmethod clim3-ext:paint ((zone clim3:input))
  nil)

(defmethod clim3-ext:paint ((zone clim3-ext:compound-mixin))
  (clim3-ext:map-over-children-bottom-to-top
   (lambda (child)
     (clim3:with-zone child
       (clim3-ext:paint child)))
   zone))

