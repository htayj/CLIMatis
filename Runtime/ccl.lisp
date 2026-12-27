(cl:in-package #:clim3-runtime)

;;; CL:DEFGENERIC makes native generic functions, not instances of
;;; CLOSER-MOP:STANDARD-GENERIC-FUNCTION.
(defun methods-using-classes (function classes)
  (ccl:compute-applicable-methods-using-classes function classes))

(defun make-shared-table (test &key weak-keys-p)
  (make-hash-table :test test :shared t :weak (when weak-keys-p :key)))

;;; Serialize the lookups that also install a value.
(defvar *table-lock* (bt:make-recursive-lock "CLIM3 tables"))

(defmacro with-locked-table ((table) &body body)
  (declare (ignore table))
  `(bt:with-recursive-lock-held (*table-lock*) ,@body))

(declaim (inline storage-vector))
(defun storage-vector (array)
  (multiple-value-bind (vector offset) (ccl::array-data-and-offset array)
    (assert (zerop offset))
    vector))

(defun on-restart (function)
  (pushnew function ccl:*lisp-startup-functions*))

(defun install-page (pages index page)
  (if (ccl::conditional-store (svref pages index) 0 page)
      page
      (svref pages index)))
