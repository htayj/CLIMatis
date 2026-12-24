(cl:in-package #:clim3-input)

(defparameter clim3-ext:*command-table* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic functions HIGHLIGHT and UNHIGHLIGHT.
;;;
;;; HIGHLIGHT is called when ZONE becomes the zone that a click is for,
;;; and UNHIGHLIGHT when it stops being that zone.  They are also called
;;; by the methods of the class HIGHLIGHT.  Client code supplies the
;;; methods.

(defgeneric clim3:highlight (zone))

(defgeneric clim3:unhighlight (zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function SENSITIVE-P.
;;;
;;; Return true if clicking on ZONE does something right now.  This
;;; depends on the input context and on the command table, so it is asked
;;; for each time that it matters, and never remembered.
;;;
;;; Of the zones that contain the pointer, the innermost one that is
;;; sensitive is highlighted.

(defgeneric clim3:sensitive-p (zone))

(defmethod clim3:sensitive-p (zone)
  (declare (ignore zone))
  nil)

;;; This function is called with the result each time a zone to highlight
;;; has been looked for.
(defgeneric clim3-ext:note-sensitive-zone (zone))

(defmethod clim3-ext:note-sensitive-zone (zone)
  (declare (ignore zone))
  nil)

;;; Return the zone to highlight if the pointer is in ZONES, which are in
;;; order from the innermost one to the outermost one.  Return NIL if
;;; there is none.  The port calls this function each time the pointer
;;; or the zones might have changed.
(defun clim3-ext:find-sensitive-zone (zones)
  (let ((zone (find-if #'clim3:sensitive-p zones)))
    (clim3-ext:note-sensitive-zone zone)
    zone))
