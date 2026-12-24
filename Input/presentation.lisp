(cl:in-package #:clim3-input)

(defparameter clim3-ext:*input-context* nil)

(defparameter clim3-ext:*command-table* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function PTYPEP. 
;;;
;;; At the moment, this function is equivalent to the Common Lisp
;;; function TYPEP.  Later, it will also check additional parameters
;;; of the presentation type. 

(defun clim3:ptypep (object ptype)
  (typep object ptype))  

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

;;; Return the zone to highlight if the pointer is in ZONES, which are in
;;; order from the innermost one to the outermost one.  Return NIL if
;;; there is none.  The port calls this function each time the pointer
;;; or the zones might have changed.
(defun clim3-ext:find-sensitive-zone (zones)
  (find-if #'clim3:sensitive-p zones))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PRESENTATION.
;;;
;;; This class is a subclass of VISIT.  In addition, it contains an
;;; underlying object, called the GEM.  

(defclass clim3:presentation (clim3:visit clim3:clickable)
  ((%gem :initarg :gem :reader clim3:gem)))

(defun acceptable-p (presentation)
  (clim3:ptypep (clim3:gem presentation) clim3-ext:*input-context*))

(defmethod clim3:sensitive-p ((zone clim3:presentation))
  (or (acceptable-p zone) (call-next-method)))

(defmethod clim3-ext:attentive-p ((zone clim3:presentation))
  (clim3:sensitive-p zone))

(defmethod clim3:handle-event
    ((zone clim3:presentation) (event clim3:button-press-event))
  (when (and (acceptable-p zone) (clim3:event-matches-p event :select))
    (throw :accept (clim3:gem zone)))
  (call-next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class ACTION

;;; Return the name of the command that an ACTION zone triggers.
(defgeneric clim3:command-name (zone))

(defgeneric clim3:action (zone))

(defclass clim3:action (clim3:visit clim3:clickable)
  ((%command-name :initarg :command-name :reader clim3:command-name)))
    
(defun active-p (action)
  (and (null clim3-ext:*input-context*)
       (clim3:active-command-p (clim3:command-name action))))

(defmethod clim3:sensitive-p ((zone clim3:action))
  (or (active-p zone) (call-next-method)))

(defmethod clim3-ext:attentive-p ((zone clim3:action))
  (clim3:sensitive-p zone))

(defmethod clim3:handle-event
    ((zone clim3:action) (event clim3:button-press-event))
  (when (and (active-p zone) (clim3:event-matches-p event :select))
    (throw :accept (clim3:action zone)))
  (call-next-method))
