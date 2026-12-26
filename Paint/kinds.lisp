(cl:in-package #:clim3-paint)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the look of a zone can be concluded from.
;;;
;;; The KIND of a zone is one of the following:
;;;
;;;   :TRANSPARENT   It paints nothing, except for its children.
;;;   :KNOWN         It looks the same as long as it has the same place,
;;;                  size, appearance, and children.
;;;   :UNKNOWN       It paints something, and no method on APPEARANCE
;;;                  answers for it.  It can look different at any time.
;;;
;;; A method on APPEARANCE answers for the methods on PAINT that are
;;; specialized to the same class or to a superclass, but not for one that
;;; a subclass has, because that one can paint what the method does not
;;; know about.

;;; The classes with a method on PAINT that paints nothing itself.
(defparameter *transparent-classes*
  '(clim3:input clim3-ext:compound-mixin))

;;; Return the position in PRECEDENCE-LIST of the most specific class that
;;; one of the methods of GENERIC-FUNCTION is for, other than those with a
;;; name in IGNORED-CLASSES, or NIL if there is none.  The second value is
;;; false if some method is not for a class.
(defun most-specific-method-position
    (generic-function class precedence-list ignored-classes)
  (multiple-value-bind (methods certain-p)
      (sb-mop:compute-applicable-methods-using-classes
       generic-function (list class))
    (values (loop for method in methods
		  for specializer = (first (sb-mop:method-specializers method))
		  unless (or (not (typep specializer 'class))
			     (member (class-name specializer) ignored-classes))
		    minimize (position specializer precedence-list)
		      into result
		    and count t into count
		  finally (return (if (zerop count) nil result)))
	    certain-p)))

(defun compute-kind (class precedence-list)
  (multiple-value-bind (paint-position paint-certain-p)
      (most-specific-method-position #'clim3-ext:paint class precedence-list
				     *transparent-classes*)
    (multiple-value-bind (appearance-position appearance-certain-p)
	(most-specific-method-position #'clim3-ext:appearance
				       class precedence-list
				       '(t clim3-ext:update-mixin))
      (cond ((not (and paint-certain-p appearance-certain-p))
	     :unknown)
	    ((null paint-position)
	     (if (null appearance-position) :transparent :known))
	    ((and (not (null appearance-position))
		  (<= appearance-position paint-position))
	     :known)
	    (t
	     :unknown)))))

;;; Maps a class to a CONS of its class precedence list and of the kind of
;;; its instances.  The list is another one when some superclass has been
;;; redefined.
(defvar *kinds* (make-hash-table :test #'eq :synchronized t))

(defun zone-kind (zone)
  (let* ((class (class-of zone))
	 (precedence-list (sb-mop:class-precedence-list class))
	 (entry (gethash class *kinds*)))
    (if (and (not (null entry)) (eq (car entry) precedence-list))
	(cdr entry)
	(let ((kind (compute-kind class precedence-list)))
	  (setf (gethash class *kinds*) (cons precedence-list kind))
	  kind))))

(defun forget-kinds ()
  (clrhash *kinds*))

(pushnew 'forget-kinds clim3-zone::*forgetting-functions*)

(defclass method-watcher () ())

(defmethod sb-mop:update-dependent
    (generic-function (dependent method-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (forget-kinds))

(defvar *method-watcher*
  (let ((watcher (make-instance 'method-watcher)))
    (sb-mop:add-dependent #'clim3-ext:paint watcher)
    (sb-mop:add-dependent #'clim3-ext:appearance watcher)
    watcher))

;;; Whoever develops an application defines methods again while its windows are
;;; open, and the appearance of the zones can say the same as before.  This is
;;; incremented for each definition that the look of some zone can depend on.
;;; A window that was updated with another value is painted completely.
(defvar *look-count* 0)

(defun look-count ()
  *look-count*)

(defclass look-watcher () ())

(defmethod sb-mop:update-dependent
    (generic-function (dependent look-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (incf *look-count*))

;;; The functions of a text style are not here, because the fonts that were
;;; found for a style are kept.
(defvar *look-watcher*
  (let ((watcher (make-instance 'look-watcher)))
    (dolist (function (list #'clim3-ext:paint #'clim3-ext:appearance
			    #'clim3-ext:covers-p
			    #'clim3-ext:paint-rectangle #'clim3-ext:paint-mask
			    #'clim3-color:ink-appearance
			    #'clim3:color #'clim3:opacity #'clim3:pixels
			    #'clim3:red #'clim3:green #'clim3:blue
			    #'clim3-color:tile-hpos #'clim3-color:tile-vpos
			    #'clim3-color:tile-part #'clim3-color:solid-ink-p
			    #'clim3-color:compose-over
			    #'clim3-color::kind #'clim3-color::spacing
			    #'clim3-color::stripe-size
			    #'clim3-color::stripe-ink
			    #'clim3-color::background
			    #'clim3:thickness #'clim3:cap #'clim3:joint
			    #'clim3:dashes #'clim3:dash-phase))
      (sb-mop:add-dependent function watcher))
    watcher))

(defmethod clim3-zone::look-known-p ((zone clim3-ext:update-mixin))
  (not (eq (zone-kind zone) :unknown)))
