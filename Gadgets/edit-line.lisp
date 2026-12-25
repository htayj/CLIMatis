(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class EDIT-LINE.
;;;
;;; An edit line shows one line of the text of a text control.  It paints
;;; the characters, the part of the selection that is on the line, and the
;;; caret.  Everything but the characters is asked from the control each
;;; time the display is updated, so an edit line only has to be modified
;;; when its characters change.
;;;
;;; A column of the line is not the same as a column of what is displayed
;;; while the user composes text by means of an input method, because that
;;; text is shown in the line but does not belong to it yet.

(defclass edit-line (clim3:standard-zone
		     clim3-ext:atomic-mixin
		     clim3:visit)
  ((%control :initarg :control :reader control)
   (%chars :initarg :chars :initform "" :accessor chars)
   ;; The distance from the left edge of the text to that of the zone.
   (%offset :initform 0 :accessor offset)
   ;; A CONS of a string and the vector of the positions in it, or NIL.
   (%measured :initform nil :accessor measured)))

;;; The space to the left and to the right of the text, for ink that
;;; sticks out of the first or of the last character.
(defparameter *text-margin* 2)

;;; The space above and below the text.
(defparameter *line-padding* 1)

(defparameter *caret-width* 2)

;;; The selection is paler while what the user types goes elsewhere.
(defparameter *selection-opacity* 0.6)

(defparameter *idle-selection-opacity* 0.3)

(defparameter *underline-thickness* 1)

(defparameter *error-thickness* 2)

(defmethod clim3:cursor ((zone edit-line))
  (if (active-p (control zone)) :text nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the control says about a line.

;;; Return the text style of the text of CONTROL.
(defgeneric control-text-style (control))

;;; What is to be painted.  It is a list, so that two of them can be
;;; compared using EQUAL.  The columns are those of CHARS.
(defstruct (look (:type list) (:copier nil))
  ;; The characters that are displayed.
  chars
  ;; The color of the characters.
  color
  ;; A list of the first column and the column after the last one of the
  ;; selection, or NIL.
  selection
  ;; Such a list for each part that stands for an object.
  objects
  selection-opacity
  ;; True if the end of the line is selected.
  end-selected-p
  ;; Lists of two columns, for the text being composed and for what is
  ;; wrong.  Either can be NIL.
  composition
  wrong
  ;; The column of the caret, or NIL if there is none.
  caret)

(defgeneric line-look (control line))

;;; The size that LINE would like to have.
(defgeneric line-hsprawl (control line))

;;; This function is called when LINE has been given a width.
(defgeneric arrange-line (control line))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Dimensions.

(defun line-height (port text-style)
  (+ (clim3:text-style-ascent port text-style)
     (clim3:text-style-descent port text-style)
     1 (* 2 *line-padding*)))

(defmethod clim3-ext:compute-hsprawl ((zone edit-line))
  (setf (clim3-ext:hsprawl zone)
	(line-hsprawl (control zone) zone)))

(defmethod clim3-ext:compute-vsprawl ((zone edit-line))
  (setf (clim3-ext:vsprawl zone)
	(let ((height (line-height (clim3-ext:client zone)
				   (control-text-style (control zone)))))
	  (clim3-sprawl:sprawl height height height))))

(defun forget-dimensions (zone)
  (setf (measured zone) nil)
  (setf (clim3:hsprawl zone) nil)
  (setf (clim3:vsprawl zone) nil))

;;; Text can have other dimensions on another port.
(defmethod (setf clim3-ext:client) :before (new-client (zone edit-line))
  (unless (eq new-client (clim3-ext:client zone))
    (forget-dimensions zone)))

;;; Text can have other dimensions at another scale, too.
(defmethod (setf clim3-ext:scale) :before (new-scale (zone edit-line))
  (declare (ignore new-scale))
  (forget-dimensions zone))

(defmethod (setf clim3-ext:width) :after (new-width (zone edit-line))
  (declare (ignore new-width))
  (arrange-line (control zone) zone))

;;; Return the positions of the characters of STRING, which is what LINE
;;; displays.  LINE has a client.  The positions are remembered, so they
;;; must be the ones for the scale of LINE, no matter who asks.
(defun char-positions (line string)
  (unless (and (not (null (measured line)))
	       (string= string (car (measured line))))
    (setf (measured line)
	  (cons string
		(clim3-ext:with-scale-of (line)
		  (clim3:text-positions (clim3-ext:client line)
					(control-text-style (control line))
					string)))))
  (cdr (measured line)))

;;; Return the horizontal position of the caret when it is at COLUMN,
;;; relative to the left edge of the text.
(defun column-position (line string column)
  (+ *text-margin* (aref (char-positions line string) column)))

;;; Return the width of the text of LINE, together with the space for the
;;; caret.
(defun text-extent (line string)
  (+ (column-position line string (length string))
     *caret-width* *text-margin*))

;;; Return the number of elements at the start of the sorted vector
;;; POSITIONS that are not greater than POSITION.
(defun count-until (positions position)
  (loop with low = 0
	with high = (length positions)
	while (< low high)
	do (let ((middle (floor (+ low high) 2)))
	     (if (<= (aref positions middle) position)
		 (setf low (1+ middle))
		 (setf high middle)))
	finally (return low)))

;;; HPOS is relative to LINE.  Return the column of the caret that is
;;; closest to it, and as a second value the column of the character that
;;; is there.
(defun column-at (line string hpos)
  (let* ((positions (char-positions line string))
	 (position (- (+ hpos (offset line)) *text-margin*))
	 (last (max 0 (1- (count-until positions position))))
	 (index (if (clim3-characters:boundary-p string last)
		    last
		    (clim3-characters:previous-boundary string last))))
    (values (if (and (< index (length string))
		     (> (- position (aref positions index))
			(- (aref positions (1+ index)) position)))
		(clim3-characters:next-boundary string index)
		index)
	    index)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Painting.

(defmethod clim3-ext:appearance ((zone edit-line))
  (let ((control (control zone)))
    (list* (offset zone)
	   (control-text-style control)
	   (selection-color *theme*)
	   (error-color *theme*)
	   (object-color *theme*)
	   (caret-color control)
	   (line-look control zone))))

(defgeneric caret-color (control))

(defmethod clim3-ext:paint ((zone edit-line))
  (let* ((control (control zone))
	 (look (line-look control zone))
	 (chars (look-chars look))
	 (style (control-text-style control))
	 (height (clim3:height zone))
	 (bottom (- height *line-padding*)))
    (flet ((hpos (column)
	     (- (column-position zone chars column) (offset zone)))
	   (paint-area (hpos vpos width height ink)
	     (clim3:with-area (hpos vpos width height)
	       (clim3:paint-rectangle ink))))
      ;; There is some space between two objects.
      (loop for (start end) in (look-objects look)
	    do (paint-area (hpos start) *line-padding*
			   (max 1 (- (hpos end) (hpos start) 1))
			   (- height (* 2 *line-padding*))
			   (object-color *theme*)))
      (destructuring-bind (&optional start end) (look-selection look)
	(unless (null start)
	  (paint-area (hpos start) 0
		      (- (if (look-end-selected-p look)
			     (max (clim3:width zone) (hpos end))
			     (hpos end))
			 (hpos start))
		      height
		      (clim3:make-pixel (selection-color *theme*)
					(look-selection-opacity look)))))
      (clim3:with-position ((- *text-margin* (offset zone)) *line-padding*)
	(clim3:paint-text chars style (look-color look)))
      (destructuring-bind (&optional start end) (look-composition look)
	(unless (null start)
	  (paint-area (hpos start) (- bottom *underline-thickness*)
		      (- (hpos end) (hpos start)) *underline-thickness*
		      (look-color look))))
      ;; Something that is missing has no characters, but it can be wrong.
      (destructuring-bind (&optional start end) (look-wrong look)
	(unless (null start)
	  (paint-area (hpos start) (- height *error-thickness*)
		      (max (- (hpos end) (hpos start))
			   (* 3 *error-thickness*))
		      *error-thickness*
		      (error-color *theme*))))
      (unless (null (look-caret look))
	(paint-area (hpos (look-caret look)) 0 *caret-width* height
		    (caret-color control))))))
