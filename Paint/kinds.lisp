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

;;; Return the classes that the methods of GENERIC-FUNCTION for an instance of
;;; CLASS are for, the most specific one first, other than those with a name in
;;; IGNORED-CLASSES.  The second value is false if some method is not for a
;;; class.
(defun classes-with-methods (generic-function class ignored-classes)
  (multiple-value-bind (methods certain-p)
      (closer-mop:compute-applicable-methods-using-classes
       generic-function (list class))
    (values (loop for method in methods
		  for specializer = (first (closer-mop:method-specializers method))
		  unless (or (not (typep specializer 'class))
			     (member (class-name specializer) ignored-classes))
		    collect specializer)
	    certain-p)))

;;; CLASS need not have been finalized just because a subclass has instances.
(defun finalized-precedence-list (class)
  (unless (closer-mop:class-finalized-p class)
    (closer-mop:finalize-inheritance class))
  (closer-mop:class-precedence-list class))

;;; Return true if the most specific method on GENERIC-FUNCTION, other than
;;; those for IGNORED-CLASSES, answers for everything that an instance of CLASS
;;; paints.  It does so if its class is the same as, or a subclass of, the class
;;; of every method on PAINT, whatever the qualifiers.  With several
;;; superclasses, some method on PAINT can be less specific and still be for a
;;; class that the method knows nothing about.
(defun answers-for-paint-p
    (generic-function class &optional (ignored-classes '(t)))
  (multiple-value-bind (painters paint-certain-p)
      (classes-with-methods #'clim3-ext:paint class *transparent-classes*)
    (multiple-value-bind (answering certain-p)
	(classes-with-methods generic-function class ignored-classes)
      (and paint-certain-p
	   certain-p
	   (not (null answering))
	   (let ((known (finalized-precedence-list (first answering))))
	     (every (lambda (painter) (member painter known)) painters))))))

;;; Return true if an instance of CLASS paints nothing, except for its children.
(defun paints-only-children-p (class)
  (multiple-value-bind (painters certain-p)
      (classes-with-methods #'clim3-ext:paint class *transparent-classes*)
    (and certain-p (null painters))))

(defun compute-kind (class)
  (let ((ignored-classes '(t clim3-ext:update-mixin)))
    (cond ((answers-for-paint-p #'clim3-ext:appearance class ignored-classes)
	   :known)
	  ((and (paints-only-children-p class)
		(equal '(() t)
		       (multiple-value-list
			(classes-with-methods #'clim3-ext:appearance
					      class ignored-classes))))
	   :transparent)
	  (t
	   :unknown))))

;;; Maps a class to a CONS of its class precedence list and of the kind of
;;; its instances.  The list is another one when some superclass has been
;;; redefined.
(defvar *kinds* (make-hash-table :test #'eq :synchronized t))

(defun zone-kind (zone)
  (let* ((class (class-of zone))
	 (precedence-list (closer-mop:class-precedence-list class))
	 (entry (gethash class *kinds*)))
    (if (and (not (null entry)) (eq (car entry) precedence-list))
	(cdr entry)
	(let ((kind (compute-kind class)))
	  (setf (gethash class *kinds*) (cons precedence-list kind))
	  kind))))

(defun forget-kinds ()
  (clrhash *kinds*))

(pushnew 'forget-kinds clim3-zone::*forgetting-functions*)

(defclass method-watcher () ())

(defmethod closer-mop:update-dependent
    (generic-function (dependent method-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (forget-kinds))

(defvar *method-watcher*
  (let ((watcher (make-instance 'method-watcher)))
    (closer-mop:add-dependent #'clim3-ext:paint watcher)
    (closer-mop:add-dependent #'clim3-ext:appearance watcher)
    watcher))

;;; Whoever develops an application defines methods again while its windows are
;;; open, and the appearance of the zones can say the same as before.  This is
;;; incremented for each definition that the look of some zone can depend on.
;;; A window that was updated with another value is painted completely.
(defvar *look-count* (clim3-zone::make-counter))

(defun look-count ()
  (clim3-zone::counter-value *look-count*))

(defclass look-watcher () ())

(defmethod closer-mop:update-dependent
    (generic-function (dependent look-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (clim3-zone::count-up *look-count*))

;;; The functions of a text style are not here, because the fonts that were
;;; found for a style are kept.
(defvar *look-watcher*
  (let ((watcher (make-instance 'look-watcher)))
    (dolist (function (list #'clim3-ext:paint #'clim3-ext:appearance
			    #'clim3-ext:covers-p
			    #'clim3-ext:looks-the-same-anywhere-p
			    #'even-part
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
      (closer-mop:add-dependent function watcher))
    watcher))

(defmethod clim3-zone::look-known-p ((zone clim3-ext:update-mixin))
  (not (eq (zone-kind zone) :unknown)))
