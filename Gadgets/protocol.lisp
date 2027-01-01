(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What a gadget does.
;;;
;;; What the client wants to happen is given as one of the following:
;;;
;;;   NIL         nothing happens
;;;   a function  it is called in the event loop with the gadget, and
;;;               with the new value if there is one.  It must not run
;;;               for long, because nothing is displayed meanwhile.
;;;   a symbol    the name of a command
;;;   a list      the name of a command and its arguments, in which each
;;;               ? is replaced by the new value if there is one
;;;
;;; A command is only supplied when the application is waiting for one,
;;; and when that command is active.

(defun action-command-name (action)
  (etypecase action
    ((or null function) nil)
    (symbol action)
    (cons (first action))))

(defun available-p (action)
  (or (null (action-command-name action))
      (let ((label (clim3:ptype 'clim3:command)))
	(some (lambda (context)
		(clim3-ext:type-matches-p
		 (clim3:input-context-type context) action label))
	      clim3-ext:*input-context*))))

;;; This function does not return if it supplies a command, so the state
;;; of GADGET must be modified before it is called.
(defun perform (action gadget)
  (etypecase action
    (null nil)
    (function (funcall action gadget))
    ((or symbol cons)
     (clim3:supply action 'clim3:command))))

(defun perform-with-value (action gadget value)
  (etypecase action
    (function (funcall action gadget value))
    (symbol (perform action gadget))
    (cons (perform (subst value 'clim3:? action) gadget))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class GADGET.

(defclass gadget ()
  ((%enabled-p :initform t :initarg :enabled-p :accessor enabled-p)))

;;; Return a list of what GADGET can do, in the form described above.
(defgeneric actions (gadget))

(defmethod actions ((gadget gadget))
  '())

;;; Return true if the user can operate GADGET right now.  This is asked
;;; for each time that it matters.
(defgeneric active-p (gadget))

(defmethod active-p ((gadget gadget))
  (and (enabled-p gadget)
       (every #'available-p (actions gadget))))

;;; When nothing is asked for, no command can be supplied.  This is the
;;; case for a moment when a window is opened, and it is not a reason for
;;; dimming a gadget.
(defun dimmed-p (gadget)
  (not (or (active-p gadget)
	   (and (enabled-p gadget) (null clim3-ext:*input-context*)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VALUE-GADGET.

;;; Return the value of GADGET.  A subclass can have a method that reads
;;; the value from the data of the application.
(defgeneric value (gadget))

;;; Set the value of GADGET.  The functions VALUE-CHANGED and
;;; VALUE-DRAGGED are not called.
(defgeneric (setf value) (new-value gadget))

(defclass value-gadget (gadget)
  ((%value :initform nil :initarg :value :accessor value)
   (%on-change :initform nil :initarg :on-change :accessor on-change)
   (%on-drag :initform nil :initarg :on-drag :accessor on-drag)))

;;; This function is called when the user has given GADGET the value
;;; VALUE.
(defgeneric value-changed (gadget value))

(defmethod value-changed ((gadget value-gadget) value)
  (perform-with-value (on-change gadget) gadget value))

;;; This function is called with each intermediate value while the user
;;; is still busy.
(defgeneric value-dragged (gadget value))

(defmethod value-dragged ((gadget value-gadget) value)
  (perform-with-value (on-drag gadget) gadget value))

(defmethod actions ((gadget value-gadget))
  (list (on-change gadget) (on-drag gadget)))

(defun commit-value (gadget value)
  (setf (value gadget) value)
  (value-changed gadget (value gadget)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The look of a gadget.  The parts below are elastic zones that ask
;;; the gadget about its state each time the display is updated.

(defclass part (clim3:standard-zone clim3-ext:atomic-mixin)
  ((%gadget :initarg :gadget :reader gadget))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

;;; Return the parts of GADGET that are not children of it.
(defgeneric distant-parts (gadget)
  (:method (gadget)
    (declare (ignore gadget))
    '()))

;;; The cover is on top of everything else, and it dims a gadget that is
;;; not active.
(defclass cover (part)
  ()
  (:default-initargs :depth -100))

(defmethod clim3-ext:appearance ((zone cover))
  (if (dimmed-p (gadget zone))
      (list (monochrome-p) (background-color *theme*) (disabled-opacity *theme*))
      nil))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone cover))
  :clipped)

(defmethod clim3-paint:even-part ((zone cover))
  (if (and (not (monochrome-p)) (clim3-color:even-ink-p (background-color *theme*)))
      (clim3-paint:entire-part zone)
      nil))

(defmethod clim3-ext:paint ((zone cover))
  (when (dimmed-p (gadget zone))
    (if (monochrome-p)
        (clim3:paint-rectangle (stipple (background-color *theme*)))
        (clim3:paint-translucent (background-color *theme*)
                                 (disabled-opacity *theme*)))))

;;; A gadget with this class as a superclass is lit up when a click on
;;; it does something.
(defclass highlight-mixin ()
  ((%highlighted-p :initform nil :accessor highlighted-p)))

(defmethod clim3:highlight ((zone highlight-mixin))
  (setf (highlighted-p zone) t))

(defmethod clim3:unhighlight ((zone highlight-mixin))
  (setf (highlighted-p zone) nil))

(defclass backdrop (part)
  ()
  (:default-initargs :depth 100))

(defgeneric backdrop-opacity (gadget))

(defmethod backdrop-opacity ((gadget highlight-mixin))
  (if (highlighted-p gadget) 0.3 0))

(defgeneric feedback-treatment (gadget)
  (:method (gadget) (declare (ignore gadget)) (treatment :feedback)))

(defgeneric feedback-thickness (gadget)
  (:method (gadget) (declare (ignore gadget)) 1))

(defgeneric feedback-ink (gadget)
  (:method (gadget) (declare (ignore gadget)) (selection-ink)))

(defmethod clim3-ext:appearance ((zone backdrop))
  (let ((gadget (gadget zone)))
    (list (feedback-treatment gadget) (feedback-ink gadget) (backdrop-opacity gadget))))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone backdrop))
  :clipped)

(defmethod clim3-paint:even-part ((zone backdrop))
  (if (and (not (eq (feedback-treatment (gadget zone)) :outline))
           (clim3-color:even-ink-p (feedback-ink (gadget zone))))
      (clim3-paint:entire-part zone)
      nil))

(defmethod clim3-ext:paint ((zone backdrop))
  (let* ((gadget (gadget zone)) (opacity (backdrop-opacity gadget)))
    (unless (zerop opacity)
      (let ((ink (feedback-ink gadget)))
        (ecase (feedback-treatment gadget)
          (:wash (clim3:paint-rectangle (faded-ink ink opacity)))
          (:outline (paint-band (feedback-thickness gadget) ink
                                (clim3:width zone) (clim3:height zone)))
          (:inverse (clim3:paint-opaque ink)))))))

;;; A gadget with this class as a superclass is operated by means of the
;;; keyboard when it has the focus.
(defclass focus-mixin (clim3:focusable)
  ((%focused-p :initform nil :accessor focused-p)))

(defmethod clim3:focus-gained progn ((gadget focus-mixin))
  (setf (focused-p gadget) t))

(defmethod clim3:focus-lost progn ((gadget focus-mixin))
  (setf (focused-p gadget) nil))

;;; A command can give the focus to a gadget while nothing is asked for.
(defmethod clim3:accepts-focus-p ((gadget focus-mixin))
  (not (dimmed-p gadget)))

(defclass focus-mark (part)
  ()
  (:default-initargs :depth -50))

;;; Return true if GADGET is what the next key is for.
(defgeneric marked-p (gadget))

(defmethod marked-p ((gadget focus-mixin))
  (focused-p gadget))

(defmethod clim3-ext:appearance ((zone focus-mark))
  (list (marked-p (gadget zone)) (focus-thickness *theme*) (focus-color *theme*)
        (treatment :focus) (background-color *theme*)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone focus-mark))
  (if (thin-band-p (focus-thickness *theme*)) t :clipped))

(defmethod clim3-paint:even-part ((zone focus-mark))
  (unless (eq (treatment :focus) :dotted)
    (part-inside-band (if (marked-p (gadget zone)) (focus-thickness *theme*) 0)
                      (focus-color *theme*) zone)))

(defmethod clim3-ext:paint ((zone focus-mark))
  (when (marked-p (gadget zone))
    (paint-band (focus-thickness *theme*)
                (if (eq (treatment :focus) :dotted)
                    (stipple (focus-color *theme*) (background-color *theme*))
                    (focus-color *theme*))
                (clim3:width zone) (clim3:height zone))))

;;; Return true if a band can be thinner than a pixel although nothing has been
;;; made smaller.  Then it gets pixels that depend on its edges and on how it is
;;; clipped.
(defun thin-band-p (thickness)
  (< 0 thickness 1))

;;; Return the part of ZONE where a band with THICKNESS and COLOR paints
;;; nothing, or all of it if the band fills it evenly.
(defun part-inside-band (thickness color zone)
  (let ((width (clim3:width zone))
	(height (clim3:height zone)))
    (cond ((zerop thickness)
	   (clim3-paint:entire-part zone))
	  ((thin-band-p thickness)
	   nil)
	  ((< (* 2 thickness) (min width height))
	   (list thickness thickness (- width thickness) (- height thickness)))
	  ((clim3-color:even-ink-p color)
	   (clim3-paint:entire-part zone))
	  (t
	   nil))))

;;; Paint the edges of an area with the size WIDTH, HEIGHT.
(defun paint-band (thickness color width height)
  (flet ((paint-area (hpos vpos width height)
	   (clim3:with-area (hpos vpos width height)
	     (clim3:paint-opaque color))))
    (cond ((zerop thickness)
	   nil)
	  ((>= (* 2 thickness) (min width height))
	   (clim3:paint-opaque color))
	  (t
	   (let ((inner-height (- height (* 2 thickness))))
	     (paint-area 0 0 width thickness)
	     (paint-area 0 (- height thickness) width thickness)
	     (paint-area 0 thickness thickness inner-height)
	     (paint-area (- width thickness) thickness
			 thickness inner-height))))))
