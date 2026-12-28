(cl:in-package #:clim3-runtime)

(defun methods-using-classes (function classes)
  (closer-mop:compute-applicable-methods-using-classes function classes))

(defun make-shared-table (test &key weakness)
  (make-hash-table :test test :synchronized t :weakness weakness))

(defmacro with-locked-table ((table) &body body)
  `(sb-ext:with-locked-hash-table (,table) ,@body))

(declaim (inline storage-vector))
(defun storage-vector (array)
  (sb-ext:array-storage-vector array))

(defun seed-random-state (seed)
  (sb-ext:seed-random-state seed))

(defun on-restart (function)
  (pushnew function sb-ext:*init-hooks*))

(defun install-page (pages index page)
  (declare (type simple-vector pages) (type fixnum index))
  (let ((old-page (sb-ext:compare-and-swap (svref pages index) 0 page)))
    (if (eql old-page 0) page old-page)))
