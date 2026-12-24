(cl:in-package #:clim3-color)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Colors that are easy to tell apart, also when they are used for
;;; thin lines on a white background.

(defparameter *contrasting-colors*
  '(#x1f63c8 #xf08a00 #x2f9e44 #xd42a2a #x7b3fa8 #x25c0d8
    #x7a4a21 #xf58ac8 #x7f7f7f #xe6cf00 #x14204e #x9be564))

;;; Return a list of COUNT colors.  The first ones are the same for
;;; every COUNT.
(defun clim3:contrasting-colors (count)
  (check-type count unsigned-byte)
  (when (> count (length *contrasting-colors*))
    (error "There are only ~d contrasting colors, not ~d."
	   (length *contrasting-colors*) count))
  (loop for rgb in *contrasting-colors*
	repeat count
	collect (clim3:argb-ink (logior #xff000000 rgb))))
