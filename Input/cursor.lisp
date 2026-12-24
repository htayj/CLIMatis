(cl:in-package #:clim3-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function CURSOR.
;;;
;;; Return the shape that the pointer should have when it is in ZONE, or
;;; NIL if ZONE does not care.  The port asks the zones under the pointer,
;;; innermost zone first, until one of them does care.  If none does, the
;;; shape is :DEFAULT.  A zone that has captured the pointer is the only
;;; one that is asked.
;;;
;;; The port asks each time it updates the display, so the value can
;;; change at any time.  It is one of the following names:
;;;
;;;   :DEFAULT      an arrow
;;;   :TEXT         text can be selected or typed here
;;;   :POINTER      something can be clicked on
;;;   :WAIT         the application is busy
;;;   :PROGRESS     the application is busy, but it can be used
;;;   :CROSSHAIR    a position can be given
;;;   :MOVE         something can be moved
;;;   :NOT-ALLOWED  nothing can be done here
;;;   :EW-RESIZE, :NS-RESIZE, :NWSE-RESIZE, :NESW-RESIZE
;;;                 an edge or a corner can be moved in these directions
;;;
;;; A port that does not have some shape shows the default one.

(defgeneric clim3:cursor (zone))

(defmethod clim3:cursor (zone)
  (declare (ignore zone))
  nil)
