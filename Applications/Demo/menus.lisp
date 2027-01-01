(cl:in-package #:clim3-demo-menus)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The model.

(defclass document ()
  ((%name :initarg :name :accessor name)
   (%color :initarg :color :accessor color)))

(defun make-documents ()
  (loop for (name color) in '(("Letter" :yellow) ("Budget" :green)
			      ("Plan" :blue) ("Recipe" :red))
	collect (make-instance 'document :name name :color color)))

(defparameter *colors*
  (list (list :yellow (clim3:make-color 0.98 0.93 0.65))
	(list :green (clim3:make-color 0.72 0.9 0.72))
	(list :blue (clim3:make-color 0.72 0.82 0.96))
	(list :red (clim3:make-color 0.96 0.75 0.72))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo menus
    ((%documents :initform (make-documents) :accessor documents)
     (%documents-wrap :initform (clim3:wrap) :reader documents-wrap)
     (%new-count :initform 0 :accessor new-count)
     (%scroller :accessor follower))
  :title "Menus"
  :group :input
  :documentation "Use the menu bar, or press the right button on a document."
  :command-table *command-table*
  :commands (new-document copy-document describe-document delete-document delete-all
	     set-color sort-documents show-menu about
	     view-lines view-pages view-oldest jump-to-bottom)
  :keystrokes (((:up) (view-lines -1))
	       ((:down) (view-lines 1))
	       ((:page-up) (view-pages -1))
	       ((:page-down) (view-pages 1))
	       ((:home) view-oldest)
	       ((:end) jump-to-bottom)
	       ((#\n) new-document)
	       ((#\d) delete-document)
	       ((#\a) (sort-documents :name)))
  :menu (("Document"
	  ("New" new-document)
	  ("Copy" copy-document)
	  ("Color"
	   ("Yellow" (set-color clim3:? :yellow))
	   ("Green" (set-color clim3:? :green))
	   ("Other"
	    ("Blue" (set-color clim3:? :blue))
	    ("Red" (set-color clim3:? :red))))
	  :divider
	  ("Delete" delete-document)
	  ("Delete all" delete-all))
	 ("Sort"
	  ("By name" (sort-documents :name))
	  ("By color" (sort-documents :color)))
	 ("Help"
	  ("About" about))))

;;; Without any documents, a command that needs one can not be given.
(defmethod clim3:command-enabled-p (application (view menus) command-name)
  (declare (ignore application))
  (or (not (member command-name '(copy-document delete-document delete-all
				  set-color sort-documents)))
      (not (null (documents view)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; How documents are shown.

(defmethod clim3:unparse (type (object document) stream view)
  (declare (ignore type view))
  (write-string (name object) stream))

(defmethod clim3:presentation-content
    (type (object document) (view menus))
  (declare (ignore type))
  ;; The color behind the presentation shows around the frame when the
  ;; pointer is on it.
  (clim3:brick
   126 86
   (clim3:border
    3
    (clim3-gadgets:framed
     (clim3:center (label (name object) 'clim3:ordinary-text *ink*))
     :background (second (assoc (color object) *colors*))))))

(defun show-documents (demo)
  (setf (clim3:children (documents-wrap demo))
	(clim3:flow (loop for document in (documents demo)
			  collect (clim3:border
				   3 (clim3:present document :view demo))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(defun add-document (demo name color)
  (setf (documents demo)
	(append (documents demo)
		(list (make-instance 'document :name name :color color))))
  (show-documents demo))

(clim3:define-command new-document ()
  (let ((demo (current-demo)))
    (add-document demo (format nil "New ~d" (incf (new-count demo))) :yellow)))

(defun name-of-copy (demo name)
  (loop for number from 1
	for new-name = (format nil "~a copy~[~;~:; ~:*~d~]" name number)
	unless (find new-name (documents demo) :key #'name :test #'string=)
	  return new-name))

(clim3:define-command copy-document ((document document))
  (let ((demo (current-demo)))
    (add-document demo (name-of-copy demo (name document))
		  (color document))))

(clim3:define-command describe-document ((document document))
  (show-message (format nil "~a is ~(~a~).  The right button shows its menu."
			(name document) (color document))))

(clim3:define-command delete-document ((document document))
  (let ((demo (current-demo)))
    (when (clim3:notify-user
	   (format nil "Delete the document ~a?  It can not be brought back."
		   (name document))
	   :title "Delete"
	   :choices '(("Keep" . nil) ("Delete" . t)))
      (setf (documents demo) (remove document (documents demo)))
      (show-documents demo)
      (show-message (format nil "~a is gone." (name document))))))

(clim3:define-command delete-all ()
  (let ((demo (current-demo)))
    (when (clim3:notify-user
	   (format nil "There ~[~;is one document~:;are ~:*~r documents~]. ~
			Delete all of them?"
		   (length (documents demo)))
	   :title "Delete all"
	   :choices '(("Keep" . nil) ("Delete" . t)))
      (setf (documents demo) '())
      (show-documents demo))))

(clim3:define-command set-color ((document document) color)
  (setf (color document) color)
  (show-documents (current-demo)))

(clim3:define-command sort-documents (key)
  (let ((demo (current-demo)))
    (setf (documents demo)
	  (stable-sort (copy-list (documents demo)) #'string<
		       :key (ecase key (:name #'name) (:color #'color))))
    (show-documents demo)))

(clim3:define-command about ()
  (clim3:notify-user
   "The menus, and this message, are zones on top of the other zones."
   :title "About menus"))

;;; The menu of a document has the commands that it can be given to.
(clim3:define-command show-menu ((document document))
  (multiple-value-bind (action chosen-p)
      (clim3:menu-choose
       (list (list "Copy" :value (list 'copy-document document))
	     (list "Color"
		   :items (loop for (color) in *colors*
				collect (list (string-capitalize color)
					      :value (list 'set-color
							   document color)
					      :enabled-p
					      (not (eq color
						       (color document))))))
	     :divider
	     (list "Delete" :value (list 'delete-document document)))
       :label (name document))
    (when chosen-p
      (apply (first action) (rest action)))))

(clim3:define-translator document-menu (document clim3:command)
    (:command-table *command-table* :gesture :menu
     :documentation (lambda (document stream)
		      (format stream "Menu of ~a" (name document))))
  (document)
  `(show-menu ,document))

(clim3:define-translator document-description (document clim3:command)
    (:command-table *command-table*
     :documentation (lambda (document stream)
		      (format stream "Describe ~a" (name document))))
  (document)
  `(describe-document ,document))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zones.

(defmethod make-zone ((demo menus))
  (show-documents demo)
  (let ((scroller (clim3-gadgets:scroller (documents-wrap demo)
					  :horizontal nil)))
    (setf (follower demo) (clim3-gadgets:viewport scroller))
    (clim3:vbox*
     (clim3-gadgets:menu-bar (clim3:command-table demo))
     (clim3:vbrick 28 (clim3:prompt-pane))
     (clim3:sponge
      (clim3:border 10 (clim3:hsponge scroller)))
     (clim3:vsnug
      (clim3-gadgets:themed-pane
       (clim3:pointer-documentation-pane :default "Nothing is under the pointer.")
       :role 'clim3:pointer-documentation-label)))))
