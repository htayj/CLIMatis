(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The background and the frame of a text control.

(defclass text-background (part)
  ()
  (:default-initargs :depth 100))

(defun background-of-text (control)
  (or (clim3:rendition-background-ink (control-rendition control))
      (background-color *theme*)))

(defmethod inline-entry-p ((control text-control)) nil)

;;; Return a list with the thickness and the color of each band along the
;;; edges, the innermost one first.  A band covers the outer part of the one
;;; before it, so the focus is visible while something is wrong.
(defun frame-of-text (control)
  (let ((wrong-p (not (null (wrong-marks control))))
        (error-ink (role-ink 'clim3:error-message)))
    (cond ((inline-entry-p control) nil)
          ((eq (treatment :field) :rules)
           (let ((rule (metric :outline)))
             (append (when wrong-p (list (list (+ 2 rule) error-ink)
                                         (list (1+ rule) (background-of-text control))))
                     (list (if (focused-p control)
                               (list (if wrong-p rule (1+ rule)) (focus-color *theme*))
                               (list rule (outline-color *theme*)))))))
          ((focused-p control)
           (let ((focus (list (focus-thickness *theme*) (focus-color *theme*))))
             (if wrong-p (list (list (1+ (first focus)) error-ink) focus) (list focus))))
          (wrong-p (list (list *error-thickness* error-ink)))
          (t (list (list (metric :outline) (outline-color *theme*)))))))

(defmethod clim3-ext:appearance ((zone text-background))
  (cons (background-of-text (gadget zone))
	(apply #'append (frame-of-text (gadget zone)))))

(defmethod clim3-ext:covers-p ((zone text-background))
  (clim3-color:solid-ink-p (background-of-text (gadget zone))))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone text-background))
  (if (some #'thin-band-p (mapcar #'first (frame-of-text (gadget zone))))
      t
      :clipped))

(defmethod clim3-paint:even-part ((zone text-background))
  (when (clim3-color:even-ink-p (background-of-text (gadget zone)))
    (let ((bands (frame-of-text (gadget zone))))
      (if (null bands)
          (clim3-paint:entire-part zone)
          (destructuring-bind ((thickness color) . more) bands
            (when (or (null more)
                      (< (* 2 thickness) (min (clim3:width zone) (clim3:height zone))))
              (part-inside-band thickness color zone)))))))

(defmethod clim3-ext:paint ((zone text-background))
  (clim3:paint-opaque (background-of-text (gadget zone)))
  (loop for (thickness color) in (frame-of-text (gadget zone))
	do (paint-band thickness color (clim3:width zone) (clim3:height zone))))

(defun install-text-content (control content)
  (setf (content control) content)
  (setf (clim3:children control)
	(list content
	      (make-instance 'text-background :gadget control)
	      (make-instance 'cover :gadget control))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TEXT-FIELD.
;;;
;;; A text field shows a single line.  If the line is longer than the
;;; field, then the text moves so that the caret is visible.  A field that
;;; does not have the focus shows the start of the line.
;;;
;;; The value never contains a newline.  Newlines at either end of a text
;;; that is inserted are dropped, and those in between become a space.
;;;
;;; If HIDDEN-P is true, a dot is displayed for each character.  Then the
;;; text can be selected and deleted, but not copied or cut.

(defclass text-field (text-control)
  ((%line :reader field-line)
   (%command-entry-p :initarg :command-entry-p :initform nil :reader command-entry-p)
   ;; The natural width, in characters.
   (%columns :initarg :columns :initform 20 :reader columns)
   (%hidden-p :initarg :hidden-p :initform nil :accessor hidden-p)
   ;; See SHOWN-ANNOTATIONS.
   (%annotations :initform '() :reader annotations)
   (%on-activate :initarg :on-activate :initform nil :accessor on-activate))
  (:default-initargs :before :text-frame-size :after :text-frame-size))

;;; The live and idle fields of an interactor are part of a line of text
;;; in an inline layout. Other fields keep their usual frame and insets.
(defmethod inline-entry-p ((control text-field))
  (and (command-entry-p control) (eq (treatment :command-line) :inline)))

(defmethod before :around ((control text-field))
  (if (inline-entry-p control) 0 (call-next-method)))

(defmethod after :around ((control text-field))
  (if (inline-entry-p control) 0 (call-next-method)))

(defparameter *text-field-table*
  (let ((table (clim3-edit:make-edit-table
		:parent clim3-edit:*standard-edit-table*)))
    (loop for keystroke in '((#\Return) (#\Newline))
	  do (clim3-edit:bind-keystroke table keystroke 'clim3-edit:activate))
    (loop for keystroke in '((:up) (:down) (#\p :control) (#\n :control))
	  do (clim3-edit:bind-keystroke table keystroke nil))
    table))

(defmethod initialize-instance :before ((control text-field) &key)
  (setf (slot-value control '%line)
	(make-instance 'edit-line :control control)))

(defmethod initialize-instance :after ((control text-field) &key)
  (install-text-content control (field-line control)))

(defmethod actions ((control text-field))
  (cons (on-activate control) (call-next-method)))

(defmethod activated ((control text-field) value)
  (perform-with-value (on-activate control) control value))

;;; If nothing happens when the field is activated, then the key can mean
;;; something to a zone that contains the field, or to the application.
(defmethod run-command
    ((control text-field) (command (eql 'clim3-edit:activate)))
  (if (null (on-activate control))
      (clim3-edit:signal-edit-event (buffer control) :not-handled)
      (call-next-method)))

(defmethod make-control-buffer ((control text-field) string)
  (clim3-edit:make-one-line-buffer string))

(defmethod sync-lines ((control text-field))
  (let ((line (field-line control))
	(chars (clim3-edit:buffer-line (buffer control) 0)))
    (clim3-edit:take-changes (buffer control))
    (if (string= chars (chars line))
	nil
	(progn (setf (chars line) chars)
	       t))))

(defmethod forget-text-dimensions ((control text-field))
  (forget-dimensions (field-line control)))

(defmethod find-line ((control text-field) index)
  (declare (ignore index))
  (field-line control))

(defmethod line-number ((control text-field) line)
  (declare (ignore line))
  0)

(defmethod text-zone ((control text-field))
  (field-line control))

(defmethod view-zone ((control text-field))
  (field-line control))

;;; This happens when the line is laid out.
(defmethod reveal-caret ((control text-field) &optional position)
  (declare (ignore position))
  nil)

;;; Show some strings between the characters of the text.  NEW-ANNOTATIONS is a
;;; list with an element (INDEX STRING) for each one, with ascending indices.
;;; The user can neither select nor modify them, and they are not in the value.
(defun (setf annotations) (new-annotations control)
  (check-type control text-field)
  (loop with length = (length (value control))
	for previous = -1 then index
	for (index string) in new-annotations
	do (check-type string string)
	   (unless (and (integerp index) (< previous index) (<= index length))
	     (error "The indices of the annotations ~s do not ascend from 0 ~
		     to ~d."
		    new-annotations length)))
  (unless (equal new-annotations (annotations control))
    (setf (slot-value control '%annotations) new-annotations))
  new-annotations)

;;; When the text gets shorter, an annotation can be behind it until the
;;; client gives new ones.
(defmethod shown-annotations ((control text-field))
  (if (or (null (annotations control)) (prompting-p control))
      '()
      (loop with length = (length (chars (field-line control)))
	    for (index string) in (annotations control)
	    while (<= index length)
	    collect (list index
			  (substitute-if-not #\Space #'graphic-char-p
					     string)))))

(defparameter *hidden-char* (code-char #x2022))

(defmethod displayed-chars ((control text-field) chars)
  (if (hidden-p control)
      (make-string (length chars) :initial-element *hidden-char*)
      (call-next-method)))

(defun average-char-width (control port)
  (clim3:text-width port (control-text-style control) "m"))

(defparameter *smallest-column-count* 4)

(defmethod line-hsprawl ((control text-field) line)
  (let ((char-width (average-char-width control (clim3-ext:client line)))
	(space (+ *caret-width* (* 2 *text-margin*))))
    (flet ((width (columns) (+ space (* columns char-width))))
      (clim3-sprawl:sprawl
       (width (min *smallest-column-count* (columns control)))
       (width (columns control))
       nil))))

;;; Return the offset closest to OFFSET with which the caret is visible, and
;;; with which there is no more space after the text than necessary.
(defun revealing-offset (offset caret-hpos extent width)
  (let ((largest (max 0 (- caret-hpos *text-margin*)))
	(smallest (- (+ caret-hpos *caret-width* *text-margin*) width)))
    (max 0 (min largest
		(max smallest (min offset (- extent width)))))))

(defmethod arrange-line ((control text-field) line)
  (unless (null (clim3-ext:client line))
    (setf (offset line)
	  (if (focused-p control)
	      (multiple-value-bind (chars column) (line-display control line 0)
		(revealing-offset (offset line)
				  (column-position line chars column)
				  (text-extent line chars)
				  (clim3:width line)))
	      0))))

(defmethod position-at ((control text-field) hpos vpos)
  (declare (ignore vpos))
  (let* ((line (field-line control))
	 (chars (displayed-chars control (chars line)))
	 (annotations (shown-annotations control)))
    (multiple-value-bind (caret-column char-column)
	(column-at line
		   (if (null annotations)
		       chars
		       (annotated-chars chars annotations))
		   hpos)
      (flet ((place (column)
	       (cons 0 (column-without-annotations column annotations))))
	(values (place caret-column) (place char-column))))))

;;; Return the horizontal position in CONTROL of the character at INDEX, or of
;;; the edge that it is behind.  The first one is where CONTROL begins.
(defun index-hpos (control index)
  (let* ((line (field-line control))
	 (chars (displayed-chars control (chars line)))
	 (annotations (shown-annotations control))
	 (column (annotated-column (min index (length chars)) annotations)))
    (if (or (zerop column) (null (clim3-ext:client line)))
	0
	(max 0 (min (clim3:width control)
		    (+ (- (column-position
			   line (annotated-chars chars annotations) column)
			  (offset line))
		       (loop for zone = line then (clim3-ext:parent zone)
			     until (eq zone control)
			     sum (clim3:hpos zone))))))))

;;; ON-CHANGE is performed each time that the user has modified the text,
;;; ON-ACTIVATE when the user presses the return key, and
;;; ON-SELECTION-CHANGE when the user has moved the caret or modified the
;;; selection.
(defun text-field (&key (value "") prompt (columns 20) hidden-p
		     (editable-p t) (enabled-p t) text-style wrong-range
		     (edit-table *text-field-table*) replaces-marked-text-p
		     on-change on-activate on-selection-change)
  (check-type columns (integer 1))
  (check-type prompt (or null string))
  (make-instance 'text-field
    :value value :prompt prompt :columns columns :hidden-p hidden-p
    :editable-p editable-p :enabled-p enabled-p :text-style text-style
    :wrong-range wrong-range :edit-table edit-table
    :replaces-marked-text-p replaces-marked-text-p
    :on-change on-change :on-activate on-activate
    :on-selection-change on-selection-change))
