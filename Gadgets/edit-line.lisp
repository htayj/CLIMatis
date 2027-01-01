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
;;;
;;; If the control wraps its lines, then an edit line has several rows, and
;;; its height depends on its width.

(defclass edit-line (clim3:standard-zone
		     clim3-ext:atomic-mixin
		     clim3:visit)
  ((%control :initarg :control :reader control)
   (%chars :initarg :chars :initform "" :accessor chars)
   ;; The distance from the left edge of the text to that of the zone.
   (%offset :initform 0 :accessor offset)
   ;; A CONS of a string and the vector of the positions in it, or NIL.
   (%measured :initform nil :accessor measured)
   ;; An instance of LINE-ROWS, or NIL.
   (%rows :initform nil :accessor known-rows)))

;;; The space to the left and to the right of the text, for ink that
;;; sticks out of the first or of the last character.
(define-symbol-macro *text-margin* (metric :text-margin))

;;; The space above and below the text.
(define-symbol-macro *line-padding* (metric :line-padding))

(define-symbol-macro *caret-width* (metric :caret-width))

;;; The selection is paler while what the user types goes elsewhere.
(define-symbol-macro *selection-opacity* (metric :selection-opacity))

(define-symbol-macro *idle-selection-opacity* (metric :idle-selection-opacity))

(define-symbol-macro *underline-thickness* (metric :underline-thickness))

(define-symbol-macro *error-thickness* (metric :error-thickness))

(defmethod clim3:cursor ((zone edit-line))
  (if (active-p (control zone)) :text nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the control says about a line.

;;; Return the text style of the text of CONTROL.
(defgeneric control-text-style (control))
(defgeneric control-rendition (control))

;;; What is to be painted.  It is a list, so that two of them can be
;;; compared using EQUAL.  The columns are those of CHARS.
(defstruct (look (:type list) (:copier nil))
  ;; The characters that are displayed.
  chars
  ;; The distance of the characters from where they would be otherwise.
  indentation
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
  ;; Such a list for each annotation.  Only a line with a single row has any.
  annotations
  ;; True if a caret between two rows is at the end of the first one.
  caret-at-row-end-p
  ;; The column of the caret, or NIL if there is none.
  caret)

(defgeneric line-look (control line))

;;; The size that LINE would like to have.
(defgeneric line-hsprawl (control line))

;;; Return the string that LINE displays.
(defgeneric line-string (control line))

;;; Return true if a line that is too long continues on another row.
(defgeneric wraps-p (control))

;;; This function is called when LINE has been given a width.
(defgeneric arrange-line (control line))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Dimensions.

(defun line-height (port control)
  (multiple-value-bind (above below)
      (clim3-text::run-dimensions port (control-rendition control))
    (+ above below (* 2 *line-padding*))))

(defmethod clim3-ext:compute-hsprawl ((zone edit-line))
  (setf (clim3-ext:hsprawl zone)
	(line-hsprawl (control zone) zone)))

(defmethod clim3-ext:compute-vsprawl ((zone edit-line))
  (setf (clim3-ext:vsprawl zone)
        (let ((height (line-height (clim3-ext:client zone) (control zone))))
	  (clim3-sprawl:sprawl height height height))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone edit-line))
  (wraps-p (control zone)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone edit-line) width)
  (let* ((control (control zone))
	 (rows (wrapped-rows zone (line-string control zone) width))
	 (height (* (row-count rows)
                    (line-height (clim3-ext:client zone) control))))
    (clim3-sprawl:sprawl height height height)))

(defun forget-dimensions (zone)
  (setf (measured zone) nil)
  (setf (known-rows zone) nil)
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

;;; POSITION is relative to the first one of POSITIONS, which are those of
;;; the characters of STRING.  Return the column of the caret that is closest
;;; to it, and as a second value the column of the character that is there.
(defun column-in-string (string positions position)
  (let* ((last (max 0 (1- (count-until positions position))))
	 (index (if (clim3-characters:boundary-p string last)
		    last
		    (clim3-characters:previous-boundary string last))))
    (values (if (and (< index (length string))
		     (> (- position (aref positions index))
			(- (aref positions (1+ index)) position)))
		(clim3-characters:next-boundary string index)
		index)
	    index)))

;;; The same for HPOS, which is relative to LINE.  LINE has a single row.
(defun column-at (line string hpos)
  (column-in-string string (char-positions line string)
		    (- (+ hpos (offset line)) *text-margin*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The rows of a line.
;;;
;;; A row ends after the spaces that follow the last word that fits, or
;;; between two Chinese or Japanese characters.  See
;;; CLIM3-CHARACTERS:BREAK-ALLOWED-P.  The spaces need not fit.  A word that
;;; is wider than a row is broken between two characters, but never before a
;;; combining one.  A row contains at least one character, no matter how
;;; narrow it is.

(defstruct (line-rows (:copier nil) (:conc-name rows-))
  ;; What the rows were computed for.  WIDTH is NIL if there is one row.
  string
  width
  ;; A vector of the first column of each row.
  starts
  ;; A vector of the positions of the characters of each row, relative to
  ;; its left edge, or NIL if they are not known yet.  They can differ from
  ;; those in the line, because the characters around a break are not next
  ;; to each other.
  positions)

(defun row-count (rows)
  (length (rows-starts rows)))

(defun row-start (rows row)
  (aref (rows-starts rows) row))

;;; Return the column after the last one of ROW.
(defun row-end (rows row)
  (if (< (1+ row) (row-count rows))
      (row-start rows (1+ row))
      (length (rows-string rows))))

;;; Return the column where the row that starts at START ends.  What has a
;;; position up to LIMIT fits.
(defun find-row-end (string positions start limit)
  (let* ((length (length string))
	 (fit (max start (1- (count-until positions limit))))
	 (after-spaces (or (position #\Space string
				     :start fit :test-not #'eql)
			   length)))
    (flet ((break-at-p (column)
	     (let ((before (char string (1- column)))
		   (after (char string column)))
	       (cond ((eql after #\Space) nil)
		     ((clim3-characters:combining-p after) nil)
		     ((eql before #\Space) t)
		     (t (clim3-characters:break-allowed-p
			 (if (clim3-characters:combining-p before)
			     (char string (clim3-characters:previous-boundary
					   string column))
			     before)
			 after))))))
      (cond ((= after-spaces length)
	     length)
	    ((and (< fit after-spaces) (break-at-p after-spaces))
	     after-spaces)
	    ((loop for column from fit above start
		   when (break-at-p column)
		     return column))
	    (t
	     (let ((boundary (if (clim3-characters:boundary-p
				  string after-spaces)
				 after-spaces
				 (clim3-characters:previous-boundary
				  string after-spaces))))
	       (if (> boundary start)
		   boundary
		   (clim3-characters:next-boundary string start))))))))

(defun find-row-starts (string positions width)
  (let ((space (max 0 (- width (* 2 *text-margin*) *caret-width*)))
	(length (length string))
	(start 0)
	(starts (list 0)))
    (loop
      (let ((limit (+ (aref positions start) space)))
	(setf start (if (<= (aref positions length) limit)
			length
			(find-row-end string positions start limit)))
	(when (= start length)
	  (return (coerce (nreverse starts) 'simple-vector)))
	(push start starts)))))

;;; Return the rows of LINE when it displays STRING and is WIDTH units wide,
;;; or a single one if WIDTH is NIL.  LINE has a client.
(defun wrapped-rows (line string width)
  (let ((known (known-rows line)))
    (if (and (not (null known))
	     (eql width (rows-width known))
	     (string= string (rows-string known)))
	known
	(let ((starts (if (or (null width) (string= string ""))
			  (vector 0)
			  (find-row-starts
			   string (char-positions line string) width))))
	  (setf (known-rows line)
		(make-line-rows
		 :string string :width width :starts starts
		 :positions (make-array (length starts)
					:initial-element nil)))))))

(defun row-positions (line rows row)
  (or (aref (rows-positions rows) row)
      (setf (aref (rows-positions rows) row)
	    (if (= (row-count rows) 1)
		(char-positions line (rows-string rows))
		(clim3-ext:with-scale-of (line)
		  (clim3:text-positions
		   (clim3-ext:client line)
		   (control-text-style (control line))
		   (subseq (rows-string rows)
			   (row-start rows row) (row-end rows row))))))))

;;; Return the row that contains COLUMN.  A column between two rows belongs
;;; to the second one, or to the first one if AT-ROW-END-P is true.
(defun row-of-column (rows column &optional at-row-end-p)
  (let ((row (1- (count-until (rows-starts rows) column))))
    (if (and at-row-end-p (plusp row) (= column (row-start rows row)))
	(1- row)
	row)))

;;; Return the horizontal position of COLUMN, which is on ROW, relative to
;;; the left edge of the text.  Spaces at the end of a row can stick out.
(defun row-hpos (line rows row column)
  (let ((hpos (+ *text-margin*
		 (aref (row-positions line rows row)
		       (- column (row-start rows row)))))
	(width (rows-width rows)))
    (if (null width)
	hpos
	(min hpos
	     (max *text-margin* (- width *text-margin* *caret-width*))))))

;;; HPOS is relative to LINE.  Return the column of the caret on ROW that is
;;; closest to it, and that of the character that is there.
(defun column-in-row (line rows row hpos)
  (let ((start (row-start rows row))
	(end (row-end rows row)))
    (multiple-value-bind (caret char)
	(column-in-string (subseq (rows-string rows) start end)
			  (row-positions line rows row)
			  (- (+ hpos (offset line)) *text-margin*))
      (values (+ start caret)
	      (if (and (= (+ start char) end) (< (1+ row) (row-count rows)))
		  (clim3-characters:previous-boundary (rows-string rows) end)
		  (+ start char))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Painting.

(defmethod clim3-ext:appearance ((zone edit-line))
  (let* ((control (control zone))
         (value (control-rendition control)))
    (list* (offset zone)
           (clim3:rendition-text-style value)
           (clim3::rendition-environment)
           (mapcar #'clim3-color:ink-appearance (clim3-text::rendition-inks value))
           (selection-ink) (monochrome-p)
           (role-ink 'clim3:error-message)
           (object-color *theme*)
           (role-ink 'clim3:command-prompt)
	   (caret-color control) *caret-width* (metric :caret-height)
           (background-of-text control)
	   (line-look control zone))))

(defgeneric caret-color (control))

;;; Call FUNCTION with each row that is at least partly on ROWS between START
;;; and END, with the part of the row as two columns.  Nothing has a part on
;;; a row that it only touches, unless START and END are the same.
(defun map-over-row-parts (function rows start end)
  (loop for row from (row-of-column rows start)
	  to (row-of-column rows end (< start end))
	do (funcall function row
		    (max start (row-start rows row))
		    (min end (row-end rows row)))))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone edit-line))
  :clipped)

(defmethod clim3-ext:paint ((zone edit-line))
  (let* ((control (control zone))
	 (look (line-look control zone))
	 (rows (wrapped-rows zone (look-chars look)
			     (if (wraps-p control) (clim3:width zone) nil)))
         (value (control-rendition control))
         (baseline (clim3-text::run-dimensions clim3:*port* value))
	 ;; A line with a single row can be higher than its text.
	 (height (if (wraps-p control)
                     (line-height clim3:*port* control)
		     (clim3:height zone))))
    (labels ((hpos (row column)
	       (- (row-hpos zone rows row column) (offset zone)))
	     (paint-area (row hpos vpos width area-height ink)
	       (clim3:with-area
		   (hpos (+ vpos (* row height)) width area-height)
		 (clim3:paint-rectangle ink)))
	     (map-over-parts (function part)
	       (destructuring-bind (&optional start end) part
		 (unless (null start)
		   (map-over-row-parts function rows start end))))
	     (paint-under (part thickness bottom least-width ink)
	       (map-over-parts
		(lambda (row start end)
		  (paint-area row (hpos row start) (- height bottom)
			      (max least-width
				   (- (hpos row end) (hpos row start)))
			      thickness ink))
                part))
             ;; Clip a second paint of the same run. Splitting at a
             ;; selection or caret could change kerning and hit positions.
             (inverse (row left top width height paper ink)
               (clim3:with-area (left top width height)
                 (clim3:paint-opaque paper)
                 (clim3:with-position ((- left) (- top))
                   (paint-chars row ink))))
             (paint-chars (row &optional override)
               (let* ((string (rows-string rows))
                      (x (- (+ *text-margin* (look-indentation look)) (offset zone)))
                      (y (+ *line-padding* (* row height))))
                 (flet ((draw (x start end ink)
                          (when (< start end)
                            (clim3:with-position (x y)
                              (let ((clim3-text::*feedback-ink* (or override ink)))
                                (clim3-text::paint-run (subseq string start end)
                                                       value baseline))))))
                   (if (null (look-annotations look))
                       (draw x (row-start rows row) (row-end rows row) nil)
                       (loop with position = 0
                             for (start end) in (look-annotations look)
                             do (draw (hpos 0 position) position start nil)
                                (draw (hpos 0 start) start end (role-ink 'clim3:command-prompt))
                                (setf position end)
                             finally (draw (hpos 0 position) position (length string) nil)))))))
      ;; There is some space between two objects.
      (loop for part in (look-objects look)
	    do (map-over-parts
		(lambda (row start end)
		  (paint-area row (hpos row start) *line-padding*
			      (max 1 (- (hpos row end) (hpos row start) 1))
			      (- height (* 2 *line-padding*))
			      (object-color *theme*)))
		part))
      (when (monochrome-p)
        (dotimes (row (row-count rows)) (paint-chars row)))
      (map-over-parts
       (lambda (row start end)
         (let* ((left (hpos row start)) (right (hpos row end))
                (top (* row height))
                (width (- (if (and (look-end-selected-p look)
                                   (= (1+ row) (row-count rows)))
                              (max (clim3:width zone) right) right) left)))
           (if (monochrome-p)
               (if (focused-p control)
                   (inverse row left top width height (selection-ink)
                            (role-ink 'clim3:presentation-selection))
                   (clim3:with-area (left top width height)
                     (paint-band 1 (selection-ink) width height)))
               (paint-area row left 0 width height
                           (faded-ink (selection-ink) (look-selection-opacity look))))))
       (look-selection look))
      (unless (monochrome-p)
        (dotimes (row (row-count rows)) (paint-chars row)))
      (paint-under (look-composition look) *underline-thickness*
		   (+ *line-padding* *underline-thickness*)
		   0 (look-color look))
      ;; Something that is missing has no characters, but it can be wrong.
      (paint-under (look-wrong look) *error-thickness* *error-thickness*
                   (* 3 *error-thickness*) (role-ink 'clim3:error-message))
      (unless (null (look-caret look))
        (let* ((column (look-caret look))
               (row (row-of-column rows column (look-caret-at-row-end-p look)))
               (left (hpos row column))
               (block (metric :caret-height))
               ;; A stretched field still paints the run at the top.
               (cell (if block (min height (line-height clim3:*port* control)) height))
               (size (if block (min cell block) cell))
               (inset (floor (- cell size) 2)))
          (if (and block (< column (row-end rows row)))
              (inverse row left (+ (* row height) inset) *caret-width* size
                       (caret-color control) (background-of-text control))
              (paint-area row left inset *caret-width* size (caret-color control))))))))
