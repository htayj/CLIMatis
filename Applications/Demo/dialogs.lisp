(cl:in-package #:clim3-demo-dialogs)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Colored notes.  A dialog asks for everything that belongs to a new
;;; note, and the color is chosen with a gadget of the demo itself.

(define-demo dialogs
    (;; The most recent one first.
     (%notes :initform '() :accessor notes)
     (%board :initform (clim3:wrap) :reader board)
     ;; Where the next dialog is.
     (%place :initform :modal :accessor place)
     (%own-place :initform (clim3:dialog-place) :reader own-place))
  :title "Dialogs"
  :group :input
  :documentation "Several values at once, and a gadget of the application for one of them."
  :commands (add-note)
  :keystrokes (((#\n) add-note)))

(defclass note ()
  ((%text :initarg :text :reader text)
   (%size :initarg :size :reader size)
   (%color :initarg :color :reader color)
   ;; The day of the month, or NIL.
   (%day :initarg :day :reader day)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A type with a gadget of its own.
;;;
;;; The dialog needs a method on MAKE-FIELD-CONTROL that returns a value
;;; gadget, and one on FIELD-STYLE if the client is not to ask for the style
;;; each time.  What the gadget looks like is up to the application.

(clim3:define-presentation-type note-color () ())

(defmethod clim3:ptypep (object (type note-color))
  (typep object 'clim3:color))

(defmethod clim3:describe-type ((type note-color) stream)
  (write-string "a color" stream))

(defmethod clim3:field-style ((type note-color))
  :mixer)

(defmethod clim3-ext:make-field-control
    ((style (eql :mixer)) (type note-color)
     &key value value-p on-change (enabled-p t))
  (make-instance 'mixer
    :value (if value-p value (clim3:make-color 0.5 0.5 0.5))
    :on-change on-change
    :enabled-p enabled-p))

;;; A slider for each component of a color, and the color next to them.
(defclass mixer (clim3-gadgets:value-gadget clim3:wrap)
  ((%sliders :accessor sliders)
   (%swatch :initform (clim3:wrap) :reader swatch)))

(defparameter *levels* 10)

(defun levels-of-color (color)
  (loop for component in (list (clim3:red color) (clim3:green color)
			       (clim3:blue color))
	collect (round (* component *levels*))))

(defun color-of-sliders (mixer)
  (apply #'clim3:make-color
	 (loop for slider in (sliders mixer)
	       collect (/ (clim3-gadgets:value slider) (float *levels*)))))

(defun show-swatch (mixer color)
  (setf (clim3:child (swatch mixer)) (clim3:opaque color)))

(defun show-color (mixer)
  (let ((color (clim3-gadgets:value mixer)))
    (loop for slider in (sliders mixer)
	  for level in (levels-of-color color)
	  do (setf (clim3-gadgets:value slider) level))
    (show-swatch mixer color)))

;;; The color is shown while a slider is dragged, and the client is told when
;;; the user lets go.
(defun make-slider (mixer)
  (clim3-gadgets:slider
   :max *levels* :step 1 :enabled-p (clim3-gadgets:enabled-p mixer)
   :on-drag (lambda (slider level)
	      (declare (ignore slider level))
	      (show-swatch mixer (color-of-sliders mixer)))
   :on-change (lambda (slider level)
		(declare (ignore slider level))
		(let ((color (color-of-sliders mixer)))
		  (setf (clim3-gadgets:value mixer) color)
		  (clim3-gadgets:value-changed mixer color)))))

(defmethod initialize-instance :after ((mixer mixer) &key)
  (setf (sliders mixer) (loop repeat 3 collect (make-slider mixer)))
  (setf (clim3:child mixer)
	(clim3:hbox*
	 (clim3:hbrick
	  180
	  (clim3:vbox
	   (loop for slider in (sliders mixer)
		 for name in '("Red" "Green" "Blue")
		 collect (clim3:border
			  2 (clim3:hbox*
			     (clim3:hbrick 52 (clim3:left (label name)))
			     slider)))))
	 (clim3:hbrick 8)
	 (clim3:hbrick 40 (swatch mixer))))
  (show-color mixer))

(defmethod (setf clim3-gadgets:value) :after (color (mixer mixer))
  (declare (ignore color))
  (show-color mixer))

;;; When the dialog changes, the mixer stays, with the slider that has the
;;; focus.  It is only given the color, and whether it is enabled.
(defmethod clim3-ext:own-children-p ((zone mixer))
  t)

(defmethod clim3-ext:slot-roles append ((zone mixer))
  '((%sliders :derived) (%swatch :derived)))

(defmethod clim3-ext:take-over ((old mixer) new)
  (declare (ignore new))
  (call-next-method)
  (loop for slider in (sliders old)
	do (setf (clim3-gadgets:enabled-p slider)
		 (clim3-gadgets:enabled-p old)))
  (show-color old))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The dialog.

(defparameter *default-color* (clim3:make-color 0.9 0.8 0.4))

(defparameter *longest-text* 24)

(defparameter *places*
  '((:modal "On top") (:edge "At the edge") (:own "Beside the notes")
    (:window "In a window")))

(defun place-for-dialog (demo)
  (if (eq (place demo) :own)
      (own-place demo)
      (place demo)))

(defun complain-about-text ()
  (if (> (length (clim3:field-value :text)) *longest-text*)
      '(("This text is too long for a note." :text))
      '()))

;;; The dialog only has a field for the day while the note is urgent.
(clim3:define-command add-note ()
  (multiple-value-bind (values done-p)
      (clim3:accepting-values (:title "New note" :check #'complain-about-text
			       :place (place-for-dialog (current-demo)))
	(list (clim3:field :text 'string :prompt "Text")
	      (clim3:field :size '(member :choices (:small :large))
			   :prompt "Size" :default :small)
	      (clim3:field :color 'note-color
			   :prompt "Color" :default *default-color*)
	      (clim3:field :urgent 'boolean :prompt "Urgent")
	      (if (clim3:field-value :urgent)
		  (list (clim3:field :day '(integer :low 1 :high 31)
				     :prompt "Day of the month"))
		  '())))
    (when done-p
      (destructuring-bind (&key text size color urgent day) values
	(declare (ignore urgent))
	(let ((demo (current-demo)))
	  (push (make-instance 'note :text text :size size :color color :day day)
		(notes demo))
	  (fill-board demo))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The board.

(defun note-zone (note)
  (clim3:vsnug
   (clim3:left
    (panel (clim3:border
	    (ecase (size note) (:small 6) (:large 18))
	    (label (if (null (day note))
		       (text note)
		       (format nil "~a (day ~d)" (text note) (day note)))))
	   (color note)))))

(defun fill-board (demo)
  (setf (clim3:child (board demo))
	(clim3:vbox
	 (append (loop for note in (notes demo)
		       collect (note-zone note)
		       collect (clim3:vbrick 8))
		 (list (clim3:sponge))))))

(defmethod make-zone ((demo dialogs))
  (setf (notes demo)
	(list (make-instance 'note :text "Water the plants" :size :small
				   :color *default-color* :day nil)))
  (fill-board demo)
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "New note" 'add-note)
	     (clim3-gadgets:radio-box
	      (mapcar #'first *places*)
	      :value (place demo)
	      :label (lambda (place) (second (assoc place *places*)))
	      :orientation :horizontal
	      :on-change (lambda (gadget place)
			   (declare (ignore gadget))
			   (setf (place demo) place))))
    (clim3:vbrick 12)
    (heading "Notes")
    (clim3:vbrick 6)
    (clim3:sponge
     (clim3:hbox*
      (clim3:sponge (clim3:vscroll (board demo)))
      (clim3:hsnug (clim3:top (own-place demo))))))))
