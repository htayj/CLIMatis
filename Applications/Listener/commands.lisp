(cl:in-package #:clim3-listener)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A package can also be named by any of its nicknames.  A form can
;;; have made a new package since the last command.

(clim3:define-presentation-type named-package () ())

(defmethod clim3:describe-type ((type named-package) stream)
  (write-string "a package name" stream))

(defmethod clim3:ptypep (object (type named-package))
  (and (packagep object) (not (null (package-name object)))))

(defmethod clim3:ptype-admits-p ((type named-package) (label clim3:class-type))
  (clim3:ptype-admits-p (clim3:ptype 'package) label))

(defun package-names ()
  (loop for package in (list-all-packages)
	append (loop for name in (cons (package-name package) (package-nicknames package))
		     collect (cons name package))))

(defmethod clim3:parse ((type named-package) buffer view)
  (declare (ignore view))
  (clim3:parse-name (package-names) buffer))

(defmethod clim3:completions ((type named-package) buffer view)
  (declare (ignore view))
  (clim3:complete-names (package-names) buffer))

(defmethod clim3:unparse ((type named-package) object stream view)
  (declare (ignore view))
  (clim3:write-token (package-name object) stream))

(clim3:define-command set-package ((package named-package))
  (setf *package* package))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Descriptions.

(defun describe-value (object)
  (fresh-line)
  (write-object object *standard-output*)
  (terpri)
  (let ((*print-circle* t))
    (clim3:with-rendition (*standard-output* 'clim3:fixed-pitch)
      (describe object *standard-output*)))
  (fresh-line)
  (inspect-object object))

(clim3:define-command describe-object ((object clim3:form))
  (describe-value object))

(clim3:define-command describe-class ((name (or :types (symbol class))))
  (describe-value (if (symbolp name) (find-class name) name)))

(clim3:define-command describe-function ((name (or :types (symbol function))))
  (describe-value (if (symbolp name) (symbol-function name) name)))

(clim3:define-command describe-package ((package named-package))
  (describe-value package))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Files.

(clim3:define-command list-directory (&optional (directory pathname :default #p"./"))
  (let ((directory (truename directory)))
    (when (or (pathname-name directory) (pathname-type directory))
      (error "~a is not a directory." directory))
    (let ((entries (directory (make-pathname :name :wild :type :wild :defaults directory))))
      (loop for path in (sort entries #'string< :key #'namestring)
	    do (clim3:present path :stream *standard-output* :wrap t)
	       (terpri))
      (clim3:with-rendition (*standard-output* 'clim3:informational-message)
	(format t "~d entr~:@p~%" (length entries))))))

(clim3:define-command show-file ((path pathname))
  (with-open-file (input path :direction :input)
    (clim3:with-rendition (*standard-output* 'clim3:fixed-pitch)
      (loop for line = (read-line input nil)
	    while line
	    do (write-line line)))))

(clim3:define-command help ()
  (dolist (line '("Type a Lisp form, e.g. (values (+ 2 3) (list 4 5)), or a command:"
		 "  describe-object (1 2 3)   (the object is not evaluated)"
		 "  describe-class standard-object"
		 "  describe-function mapcar"
		 "  describe-package cl"
		 "  set-package cl-user"
		 "  list-directory ./"
		 "  show-file \"a file.txt\""
		 "  quit"
		 "Click a value to inspect it, or to fill an argument or part of a form."
		 "Page Up and Page Down scroll. Shift-drag to mark; Ctrl-C copies."))
    (clim3:with-rendition (*standard-output* 'clim3:informational-message)
      (write-line line))))
