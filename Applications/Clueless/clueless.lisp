(cl:in-package #:clueless)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The text style and text color to use in order to show the printed
;;; representation of objects to be inspected.

(defparameter *inspectable-object-style*
  (clim3:text-style :free :sans :roman 12))

(defparameter *inspectable-object-color*
  (clim3:make-color 0.0 0.0 0.0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A zone that contains the object to be inspected when clicked on.

(defclass inspectable-object-zone (clim3:pile clim3:action clim3:presentation)
  ((%background :initarg :background :reader background)))

(defmethod initialize-instance :after
    ((zone inspectable-object-zone) &key &allow-other-keys)
  (setf (clim3:depth (background zone)) 100))

(defun make-inspectable-object-zone (object)
  (let ((background (clim3:wrap)))
    (make-instance 'inspectable-object-zone
      :inside-p (constantly t)
      :gem object
      :command-name 'inspect-item
      :children 
      (list
       (clim3-text:text (let ((*print-circle* t)) (format nil "~s" object))
			*inspectable-object-style*
			*inspectable-object-color*)
       background)
      :background background)))

(defmethod clim3:highlight ((zone inspectable-object-zone))
  (let* ((color (clim3:make-color 0.5 1.0 0.5))
	 (opaque (clim3:opaque color)))
    (setf (clim3:children (background zone)) opaque)))

(defmethod clim3:unhighlight ((zone inspectable-object-zone))
  (setf (clim3:children (background zone)) '()))

(defmethod clim3:action ((zone inspectable-object-zone))
  `(inspect-item ,(clim3:gem zone)))

(clim3:define-command inspect-item (object)
  (push object (stack clim3:*application*)))

(clim3:define-command last-item ()
  (let ((application clim3:*application*))
    (unless (null (rest (stack application)))
      (pop (stack application)))))

(defparameter *command-table*
  (clim3:make-command-table
   :commands '(inspect-item last-item clim3:quit)
   :keystrokes '((((#\q)) clim3:quit)
		 (((#\l)) last-item))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function INSPECT-OBJECT.
;;;
;;; Depending on the object to be inspected, this function returns
;;; some zone tree that will be made the child of the WRAP zone that
;;; shows the current object.

(defgeneric inspect-object (object))

(defmethod inspect-object ((object t))
  (let ((color (clim3:make-color 0.0 0.0 0.0))
	(style (clim3:text-style :free :sans :roman 12)))
    (clim3:hbox*
     (clim3:hbrick
      100 (clim3-text:text "Class:" style color))
     (make-inspectable-object-zone (class-of object)))))

(defmethod inspect-object ((object symbol))
  (let ((color (clim3:make-color 0.0 0.0 0.0))
	(style (clim3:text-style :free :sans :roman 12)))
    (clim3:vbox*
     (clim3:hbox*
      (clim3:hbrick
       100 (clim3-text:text "Class:" style color))
      (make-inspectable-object-zone (class-of object))
      (clim3:sponge))
     (clim3:vbrick 5)
     (clim3:hbox*
      (clim3:hbrick
       100 (clim3-text:text "Name:" style color))
      (make-inspectable-object-zone (symbol-name object))
      (clim3:sponge))
     (clim3:vbrick 5)
     (clim3:hbox*
      (clim3:hbrick
       100 (clim3-text:text "Package:" style color))
      (make-inspectable-object-zone (symbol-package object))
      (clim3:sponge))
     (clim3:sponge))))

(defmethod inspect-object ((object cons))
  (let ((color (clim3:make-color 0.0 0.0 0.0))
	(style (clim3:text-style :free :sans :roman 12)))
    (clim3:vbox*
     (clim3:hbox*
      (clim3:hbrick
       100 (clim3-text:text "Class:" style color))
      (make-inspectable-object-zone (class-of object))
      (clim3:sponge))
     (clim3:vbrick 5)
     (clim3:hbox*
      (clim3-text:text "Elements: " style color)
      (clim3:sponge))
     (clim3:vbox
      (loop for element in object
	    collect
	    (clim3:hbox*
	     (make-inspectable-object-zone element)
	     (clim3:sponge)))))))

(defmethod inspect-object ((object standard-object))
  (let ((color (clim3:make-color 0.0 0.0 0.0))
	(style (clim3:text-style :free :sans :roman 12)))
    (clim3:vbox*
     (clim3:hbox*
      (clim3:hbrick
       100 (clim3-text:text "Class:" style color))
      (make-inspectable-object-zone (class-of object))
      (clim3:sponge))
     (clim3:vbrick 5)
     (clim3:vbox
      (loop for slot in (sb-mop:class-slots (class-of object))
	    collect
	    (clim3:hbox*
	     (make-inspectable-object-zone
	      (slot-value slot 'sb-pcl::name))
	     (clim3:hbrick 20)
	     (make-inspectable-object-zone
	      (if (slot-boundp object (slot-value slot 'sb-pcl::name))
		  (slot-value object (slot-value slot 'sb-pcl::name))
		  "Unbound slot"))
	     (clim3:sponge)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The application.

(defclass clueless (clim3:standard-application)
  (;; The objects that have been inspected.  The first one is shown.
   ;; The stack is popped, so that the previous object is inspected,
   ;; when the key `l' is hit.
   (%stack :initarg :stack :accessor stack)
   (%wrap :initform (clim3:wrap) :reader wrap))
  (:default-initargs :command-table *command-table*))

(defmethod clim3:redisplay-application ((application clueless))
  (setf (clim3:children (wrap application))
	(inspect-object (first (stack application)))))

(defmethod clim3:make-application-window ((application clueless))
  (let ((background (clim3:opaque (clim3:make-color 1.0 1.0 1.0))))
    (setf (clim3:depth background) 100)
    (clim3:redisplay-application application)
    (clim3:pile* (clim3:scroll (wrap application))
		 (clim3:brick 800 500)
		 background)))

(defun inspect (object &key port)
  (clim3:run-application (make-instance 'clueless :stack (list object))
			 :port port))
