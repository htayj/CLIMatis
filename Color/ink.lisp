;;; An ink is what a zone is painted with.  This is a closed set of
;;; classes, because every port must be able to paint with all of them:
;;; COLOR, PIXEL, and TILE.

(cl:in-package #:clim3-color)

(defclass clim3:ink () ())

;;; Return the color of an ink, without its opacity.
(defgeneric clim3:color (ink))

;;; Return a real number between 0 and 1.
(defgeneric clim3:opacity (ink))

;;; Return a list of four numbers that determine what INK looks like.
;;; Two inks that look the same have lists that are EQUAL.
(defun ink-components (ink)
  (let ((color (clim3:color ink)))
    (list (coerce (clim3:red color) 'double-float)
	  (coerce (clim3:green color) 'double-float)
	  (coerce (clim3:blue color) 'double-float)
	  (coerce (clim3:opacity ink) 'double-float))))

;;; Return a list that determines what INK looks like, also if it does not
;;; have a single color.  Two lists that are EQUAL come from inks that
;;; look the same.
(defgeneric ink-appearance (ink)
  (:method (ink)
    (ink-components ink)))

;;; Return true if nothing can be seen through INK.  A tile is not examined.
(defgeneric solid-ink-p (ink)
  (:method (ink)
    (= (coerce (clim3:opacity ink) 'double-float) 1)))

;;; Return true if INK is known to do the same to every pixel.  An application
;;; can define a class of inks that does not.
(defun even-ink-p (ink)
  (not (null (member (type-of ink) '(clim3:color clim3:pixel)))))

;;; Return the color of INK as an integer with 8 bits for each
;;; component, in the order red, green, blue.
(defun ink-rgb (ink)
  (let ((color (clim3:color ink)))
    (logior (ash (round (* 255 (clim3:red color))) 16)
	    (ash (round (* 255 (clim3:green color))) 8)
	    (round (* 255 (clim3:blue color))))))
