(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The launcher is the view that is current when no demo is running.
;;; It shows one button for each demo, below the name of its group.

(defclass launcher (clim3:view)
  ((%command-table
    :initform (clim3:make-command-table
	       :commands '(start back quit scroll-page)
	       :keystrokes '((((#\q :control)) quit)))
    :reader clim3:command-table)))

(defmethod page-width ((view launcher))
  1100)

(defmethod page-height ((view launcher))
  550)

(defun group-zone (title names)
  (clim3:hframe
   0 200 nil
   (clim3:vbox
    (append (list (heading title)
		  (clim3:vbrick 10))
	    (loop for name in names
		  for prototype = (demo-prototype name)
		  collect (clim3:vbrick
			   40 (command-button (title prototype)
					      `(start ,name)))
		  collect (clim3:vbrick 8))
	    (list (clim3:sponge))))))

(defun make-launcher-zone ()
  (clim3:border
   20
   (clim3:hbox
    (loop for (group title) in *groups*
	  for first = t then nil
	  unless first
	    collect (clim3:hbrick 16)
	  collect (group-zone
		   title
		   (remove group *demos*
			   :test-not #'eq
			   :key (lambda (name)
				  (group (demo-prototype name)))))))))
