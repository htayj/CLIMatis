(cl:in-package #:clim3-listener)

(clim3:define-rendition inspected-value (:inherit clim3:fixed-pitch))
(clim3:define-rendition part-name (:inherit clim3:strong-emphasis))

;;; Abbreviate the text, not the object that a click gives back.
(defun short-text (object)
  (let ((*print-length* 8)
	(*print-level* 3))
    (handler-case
	(let ((text (clim3:present-to-string object 'clim3:form)))
	  (if (> (length text) 120)
	      (concatenate 'string (subseq text 0 117) "...")
	      text))
      (error () "<cannot print>"))))

(defun write-object (object stream)
  (clim3:with-output-as-presentation (stream object :wrap t)
    (clim3:with-rendition (stream 'inspected-value)
      (write-string (short-text object) stream))))

(defun write-part-name (stream name)
  (clim3:with-rendition (stream 'part-name)
    (format stream "~&~a:  " name)))

(defun write-part (stream name value)
  (write-part-name stream name)
  (write-object value stream)
  (terpri stream))

(defun write-slots (object stream)
  (loop for slot in (closer-mop:class-slots (class-of object))
	for name = (closer-mop:slot-definition-name slot)
	do (if (slot-boundp object name)
	       (write-part stream name (slot-value object name))
	       (progn
		 (write-part-name stream name)
		 (clim3:with-rendition (stream 'clim3:emphasis)
		   (write-line "<unbound>" stream))))))

(defun write-parts (object stream)
  (write-part stream "Object" object)
  (write-part stream "Class" (class-of object))
  (terpri stream)
  (typecase object
    (cons
     (write-part stream "CAR" (car object))
     (write-part stream "CDR" (cdr object)))
    (symbol
     (write-part stream "Name" (symbol-name object))
     (write-part stream "Package" (symbol-package object))
     (when (boundp object)
       (write-part stream "Value" (symbol-value object)))
     (when (fboundp object)
       (write-part stream "Function" (symbol-function object)))
     (when (find-class object nil)
       (write-part stream "Named class" (find-class object))))
    (array
     (write-part stream "Dimensions" (array-dimensions object))
     (loop for index below (min 64 (array-total-size object))
	   do (write-part stream index (row-major-aref object index)))
     (when (> (array-total-size object) 64)
       (write-line "..." stream)))
    ((or standard-object structure-object)
     (write-slots object stream))))

(defun inspect-object (object)
  (let ((output (clim3:transcript)))
    (write-parts object (clim3:make-text-output-stream output))
    (setf (clim3:child (inspector clim3:*application*))
	  (clim3-gadgets:scroller (clim3:selectable-output output)))))

;;; Leave the command line alone.  The identity translator for an argument
;;; or part of a form has first choice of the click.
(clim3:define-translator inspect-object (t clim3:command)
    (:command-table *command-table* :action t :priority -1 :documentation "Inspect"
     :tester (lambda (object)
	       (declare (ignore object))
	       (and (boundp 'clim3:*application*)
		    (typep clim3:*application* 'listener))))
  (object)
  (inspect-object object))
