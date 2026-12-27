;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the pixels of a zone have to do with its place.

(cl:in-package #:clim3-paint)

;;; Maps a class to a list of its class precedence list and of who answers
;;; whether an instance looks the same anywhere, and for its even part.
(defvar *place-answers* (make-hash-table :test #'eq :synchronized t))

(defun compute-place-answers (class)
  (list (cond ((answers-for-paint-p #'clim3-ext:looks-the-same-anywhere-p class)
	       :zone)
	      ((paints-only-children-p class)
	       :nothing-painted)
	      (t
	       nil))
	(answers-for-paint-p #'even-part class)))

(defun place-answers (zone)
  (let* ((class (class-of zone))
	 (precedence-list (closer-mop:class-precedence-list class))
	 (entry (gethash class *place-answers*)))
    (if (and (not (null entry)) (eq (first entry) precedence-list))
	(rest entry)
	(rest (setf (gethash class *place-answers*)
		    (cons precedence-list (compute-place-answers class)))))))

(defun forget-place-answers ()
  (clrhash *place-answers*))

(pushnew 'forget-place-answers clim3-zone::*forgetting-functions*)

(defclass place-watcher () ())

(defmethod closer-mop:update-dependent
    (generic-function (dependent place-watcher) &rest arguments)
  (declare (ignore generic-function arguments))
  (forget-place-answers))

(defvar *place-watcher*
  (let ((watcher (make-instance 'place-watcher)))
    (dolist (function (list #'clim3-ext:paint
			    #'clim3-ext:looks-the-same-anywhere-p
			    #'even-part))
      (closer-mop:add-dependent function watcher))
    watcher))

;;; Return what LOOKS-THE-SAME-ANYWHERE-P returns if that can be believed.
(defun known-independence (zone)
  (ecase (first (place-answers zone))
    (:zone (clim3-ext:looks-the-same-anywhere-p zone))
    (:nothing-painted :clipped)
    ((nil) nil)))

(defun known-even-part (zone)
  (if (second (place-answers zone)) (even-part zone) nil))
