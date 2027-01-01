(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PARAGRAPH.
;;;
;;; A paragraph is a row that shows its contents on as many lines as it
;;; takes for them to fit in its width.  A line ends at a newline, or
;;; before a word that does not fit.  The spaces before that word are not
;;; shown.  Chinese and Japanese have no spaces, so that most of their
;;; characters are words.  See CLIM3-CHARACTERS:BREAK-ALLOWED-P.  A word that is wider than the paragraph is broken between two
;;; characters.  A zone in the contents counts as a character of a word.
;;; A stop is like a space, but it does not have an index.  On a line that
;;; is not broken before it, what follows is where it says.  After a break,
;;; it is as wide as it would be if the line were not broken.
;;;
;;; An index is a number of characters and zones, counted from the
;;; beginning of the contents.  The characters are those of the strings,
;;; so newlines and spaces that are not shown count as well.
;;;
;;; When a paragraph is scaled, the lines are still divided where they are
;;; at scale 1, and the sprawls are the same.  The width of each glyph is
;;; rounded to pixels, so a line can be somewhat wider than that at another
;;; scale.  If it does not fit any more, it is closed up a little.
;;; Therefore the words are measured in units, at scale 1, but the positions
;;; on a line are in pixels.  Vertical positions are always in units.

(defclass clim3:paragraph (row)
  ((%align :initarg :align :initform :left :reader align)
   (%base-direction :initarg :base-direction :initform :left-to-right :reader base-direction)
   ;; The color of the text of a stream that writes to the paragraph.
   (%color :initarg :color :initform *default-color* :reader color)
   ;; The paragraph prefers to be this wide if its lines are longer.
   (%preferred-width :initarg :preferred-width :initform 400
		     :reader preferred-width)
   ;; The number of additional units below each line.
   (%line-spacing :initarg :line-spacing :initform 0
		  :reader line-spacing)
   (%text-items :initform nil :accessor cached-text-items)
   (%spans :initform '() :accessor spans)))

(defmethod clim3-ext:slot-roles append ((zone clim3:paragraph))
  '((%text-items :derived) (%spans :derived)))

;;; A line of text that can be broken with the paragraph around it.  It is
;;; still one child, but the paragraph measures and paints its characters.
(defclass inline-line (line)
  ((%bands :initform '() :accessor bands)))

(defmethod clim3-ext:slot-roles append ((zone inline-line))
  '((%bands :derived)))

(defgeneric inline-feedback (line))

(defmethod inline-feedback ((line inline-line))
  nil)

(defun inline-line-p (item)
  (and (typep item 'inline-line)
       (plusp (length (items item)))
       (zerop (margins (line-format item)))
       (every (lambda (part) (typep part 'run)) (items item))))

(defun inline-p (line)
  (and (typep (clim3-ext:parent line) 'clim3:paragraph)
       (inline-line-p line)))

;;; There are no children to place or unbroken line to measure in this case.
(defmethod clim3-ext:impose-child-layouts ((zone inline-line))
  (unless (inline-p zone) (call-next-method)))

;;; A selection in an inline child has indices in the paragraph itself.
;;; Replace the paragraph's item vector if those places no longer survive.
(defmethod clim3-ext:same-contents-p ((old clim3:paragraph) new)
  (and (call-next-method)
       (loop for a across (items old) for b across (items new)
	     always (if (inline-line-p a)
			(and (inline-line-p b) (clim3-ext:same-contents-p a b))
			(not (inline-line-p b))))))

(defmethod (setf cached-arrangement) :after ((new null) (zone clim3:paragraph))
  (setf (cached-text-items zone) nil
	(cached-motion-text zone) nil
	(spans zone) '()))

;;; Keep ITEMS for parentage, updating and collecting output.  The text
;;; view counts the characters in a span, even before there is a port.
(defun text-items (row)
  (if (typep row 'clim3:paragraph)
      (or (cached-text-items row)
	  (setf (cached-text-items row) (expand-lines row)))
      (items row)))

;;; CONTENTS is either an item or a list of items.  An item is a string, a
;;; zone, or a string with local :RENDITION, :STYLE and :COLOR options.
(defun clim3:paragraph (contents &key style color rendition (align :left)
				   (base-direction :left-to-right)
				   (preferred-width 400) (line-spacing 0))
  (check-type base-direction (member :left-to-right :right-to-left :automatic))
  (check-type align (member :left :center :right))
  (check-type line-spacing (integer 0))
  (check-type preferred-width (integer 0))
  (let* ((layers (local-layers rendition style color))
         (value (resolve-layers layers))
         (style (clim3:rendition-text-style value))
         (color (clim3:rendition-foreground-ink value))
	 (items (if (listp contents) contents (list contents)))
	 (paragraph (make-instance 'clim3:paragraph
                      :layers layers :style style
                      :color color
		      :align align
		      :base-direction base-direction
		      :preferred-width preferred-width
		      :line-spacing line-spacing)))
    (clim3-ext:check-unconnected (remove-if-not #'clim3:zone-p items))
    (flet ((add-string (string &key style color rendition)
             (append-chars paragraph string 0 (length string) style color
                           (extend-layers layers (local-layers rendition style color)))))
      (loop for item in items
	    do (cond ((clim3:zone-p item) (append-child paragraph item))
		     ((stringp item) (add-string item))
		     (t (apply #'add-string item)))))
    paragraph))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Measuring the words.
;;;
;;; The horizontal positions are those that the words would have if the
;;; paragraph were a single line.  A word extends to where its ink does if
;;; that sticks out, so that the ink of a line fits as well.  The spaces at the beginning of the
;;; paragraph and after a newline belong to the word that follows.  Other
;;; spaces are between words.  When there is nothing between two newlines,
;;; there is a word without any characters.

(deftype positions () '(simple-array (signed-byte 32) (*)))

(defstruct (words (:copier nil) (:constructor make-words ()))
  ;; NIL unless some of the text needs the bidirectional algorithm.
  bidi
  ;; The index of the first character and of the one after the last.
  (starts nil :type (or null positions))
  (ends nil :type (or null positions))
  ;; Where the first character starts, and the extent with all ink.
  (origins nil :type (or null positions))
  (lefts nil :type (or null positions))
  (rights nil :type (or null positions))
  ;; The dimensions of each word, or NIL if they are all the same.  They
  ;; are those that it has at the scale of the paragraph.
  (ascents nil :type (or null positions))
  (depths nil :type (or null positions))
  (ascent 0 :type fixnum)
  (depth 0 :type fixnum)
  (widest 0 :type fixnum)
  ;; For each newline, and for the end, the number of words before it.
  (breaks nil :type (or null positions))
  ;; The lines are the same for all spaces between the margins from
  ;; LEAST-WIDTH up to, but not including, END-WIDTH.
  (least-width 1 :type fixnum)
  (end-width 0 :type fixnum)
  (height 0 :type fixnum)
  ;; What CURRENT-LINES returned most recently, and what for.
  (lines #() :type simple-vector)
  (lines-key nil)
  ;; The rows of pixels between which the ink of each line is, relative to its
  ;; baseline, or NIL if they are not known.
  (ink-top nil)
  (ink-bottom nil)
  ;; An alist of the index of each item that is a stop and its width.
  (stop-widths '() :type list)
  ;; The index of the first character of each item, or NIL.
  (item-starts nil :type (or null positions)))

;;; Return the smallest index below COUNT for which PREDICATE is true, or
;;; COUNT if there is none.  If PREDICATE is true for an index, then it must be
;;; true for all greater ones.
(declaim (inline first-index))
(defun first-index (predicate count)
  (let ((low 0)
	(high count))
    (declare (type (and fixnum unsigned-byte) low high))
    (loop while (< low high)
	  do (let ((middle (ash (+ low high) -1)))
	       (if (funcall predicate middle)
		   (setf high middle)
		   (setf low (1+ middle)))))
    low))

(defun to-positions (list)
  (coerce (reverse list) 'positions))

(defun uniform-p (list)
  (every (lambda (element) (eql element (first list))) (rest list)))

(defun units-above (pixels)
  (values (ceiling pixels clim3-ext:*scale*)))

;;; Return the width, the ascent and the depth of ZONE in units.
(defun item-dimensions (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (multiple-value-bind (width height) (clim3:natural-size zone)
    (let ((baseline (clim3-ext:with-scale-of (zone)
		      (clim3-ext:baseline zone))))
      (values width baseline (- height baseline)))))

;;; Return the number of pixels that ZONE needs on a line.  The position of a
;;; zone is an integer in units, so it can not start at every pixel when a
;;; unit is not one pixel.
(defun item-pixels (zone)
  (let ((width (values (item-dimensions zone))))
    (if (= clim3-ext:*scale* 1)
	width
	(values (ceiling (* (1+ width) clim3-ext:*scale*))))))

;;; Return the dimensions of the characters of a text style at scale 1.
(defun unscaled-metrics (port style)
  (let ((clim3-ext:*scale* 1))
    (clim3-fonts:font-metrics port style)))

(defun item-length (item)
  (etypecase item
    (run (length (chars item)))
    (integer 0)
    (clim3:zone 1)))

;;; Join adjacent runs just as ordinary writes do, so even kerning across
;;; the ends of a presentation is the same as for plain text.
(defun expand-lines (paragraph)
  (let ((items (items paragraph)))
    (if (notany #'inline-line-p items)
	items
	(let ((expanded (make-array (length items) :adjustable t :fill-pointer 0))
	      (index 0)
	      (spans '()))
	  (flet ((add (item)
		   (incf index (item-length item))
		   (if (typep item 'run)
		       (add-to-runs expanded (chars item) 0 (length (chars item))
                                    (layers item) :source item)
		       (vector-push-extend item expanded))))
	    (loop for item across items
		  do (if (inline-line-p item)
			 (let ((start index))
			   (map nil #'add (items item))
			   (push (list item start index) spans))
			 (add item))))
	  (setf (spans paragraph) (nreverse spans))
	  expanded))))

(defun measure-words (paragraph)
  (let ((port (clim3-ext:client paragraph))
	(words (make-words))
	(direction (bidi-direction (base-direction paragraph))) (bidi-p nil)
	(starts '()) (ends '()) (origins '()) (lefts '()) (rights '())
	(ascents '()) (depths '()) (breaks '()) (stop-widths '())
	(count 0) (index 0) (pen 0)
	;; The word that is not finished yet, if START is not NIL.  It is
	;; blank as long as it only has spaces.
	(start nil) (origin 0) (left 0) (right 0) (ascent 0) (depth 0) (blank-p nil)
	(line-start-p t)
	;; The left edge of the first word after the last newline, or NIL if
	;; that word is not finished.
	(line-left nil)
	;; The character before INDEX, or NIL if it is a space or not a character.
	(previous nil)
	(metrics nil) (style-ascent 0) (style-depth 0)
	(buffer (make-array 64 :element-type 'character :fill-pointer 0)))
    (declare (fixnum count index pen origin left right ascent depth
		     style-ascent style-depth))
    (labels ((begin-word (position)
	       (setf start index
		     origin position left position right position
		     ascent 0 depth 0 line-start-p nil))
	     (extend-word (new-right new-ascent new-depth)
	       (setf right (max right new-right)
		     ascent (max ascent new-ascent)
		     depth (max depth new-depth)))
	     (finish-word ()
	       (when (null line-left)
		 (setf line-left left))
	       (push start starts) (push index ends)
	       (push origin origins) (push left lefts) (push right rights)
	       (push ascent ascents) (push depth depths)
	       (incf count)
	       (setf start nil))
             (use-style (value)
               (setf metrics (unscaled-metrics port (clim3:rendition-text-style value))
                     (values style-ascent style-depth) (run-dimensions port value)))
	     (finish-line ()
	       (when line-start-p
		 (begin-word pen))
	       (unless (null start)
		 (when (= start index)
		   (when (null metrics)
                     (use-style (row-value paragraph)))
		   (extend-word pen style-ascent style-depth))
		 (finish-word))
	       (push count breaks)
	       (setf line-start-p t
		     line-left nil
		     previous nil))
	     (add-zone (zone)
	       (multiple-value-bind (width ascent depth) (item-dimensions zone)
		 (when (null start)
		   (begin-word pen))
		 (setf blank-p nil)
		 (incf pen width)
		 (extend-word pen ascent depth)
		 (setf previous nil)
		 (incf index)))
	     (add-spaces (width length)
	       (cond (line-start-p
		      (begin-word pen)
		      (setf blank-p t))
		     ((and (not (null start)) (not blank-p))
		      (finish-word)))
	       (incf pen width)
	       (incf index length)
	       (setf previous nil)
	       (unless (null start)
		 (extend-word pen style-ascent style-depth)))
	     ;; POSITION is the one of the stop among the items.
	     (add-stop (stop position)
	       (cond (line-start-p
		      (begin-word pen)
		      (setf blank-p t))
		     ((and (not (null start)) (not blank-p))
		      (finish-word)))
	       (let ((new-pen (max pen (+ stop (or line-left left)))))
		 (push (cons position (- new-pen pen)) stop-widths)
		 (setf pen new-pen
		       previous nil))
	       (unless (null start)
		 (extend-word pen 0 0)))
	     (add-word (word lead)
	       (let ((position (+ pen lead)))
		 (declare (fixnum position))
		 (when (null start)
		   (begin-word position))
		 (setf left (min left
				 (- position
				    (clim3-fonts:word-left-overhang word))))
		 (setf blank-p nil)
		 (setf pen (+ position (clim3-fonts:word-width word)))
		 (extend-word (+ pen (clim3-fonts:word-right-overhang word))
			      style-ascent style-depth)))
	     ;; A mark keeps the line breaking class of its base, also when
	     ;; they belong to different runs.
	     (word-end (string start end)
	       (declare (type (simple-array character (*)) string)
			(fixnum start end))
	       (loop for i from start below end
		     for char = (schar string i)
		     unless (clim3-characters:combining-p char)
		       do (when (and (> i start) previous
				     (clim3-characters:break-allowed-p previous char))
			    (return i))
			  (setf previous char)
		     finally (return end)))
	     ;; Add the characters of STRING from START to END, none of which
	     ;; is a space.  Return the dimensions of the last word.
	     (add-solid-chars (string start end after-space-p)
	       (declare (type (simple-array character (*)) string)
			(fixnum start end))
	       (when (and (not (null previous))
			  (clim3-characters:break-allowed-p
			   previous (schar string start)))
		 (finish-word))
	       (loop
		 with lead = nil
		 do
		 (let* ((next (word-end string start end))
			(word (clim3-fonts:word-metrics-between
			       metrics string start next buffer)))
		   (declare (fixnum next))
		   (add-word word (cond (lead)
					(after-space-p
					 (clim3-fonts:word-lead word))
					(t 0)))
		   (incf index (- next start))
		   (when (= next end)
		     (return word))
		   (finish-word)
		   (setf lead (clim3-fonts:space-between
			       metrics previous (schar string next))
			 start next))))
	     ;; Add the characters of STRING from START to END, none of
	     ;; which is a newline.
	     (add-chars (string start end)
	       (declare (type (simple-array character (*)) string)
			(fixnum start end))
	       (loop with word = nil
		     with after-space-p = nil
		     while (< start end)
		     do (let* ((space-p (char= (schar string start) #\Space))
			       (next (loop for i from (1+ start) below end
					   until (not (eq space-p
							  (char= (schar string i)
								 #\Space)))
					   finally (return i)))
			       (length (- next start)))
			  (declare (fixnum next length))
			  (cond (space-p
				 (add-spaces
				  (+ (if (null word)
					 (clim3-fonts:space-width metrics)
					 (clim3-fonts:word-trail word))
				     (* (1- length) (clim3-fonts:next-space-width metrics)))
				  length))
				(t
				 (setf word (add-solid-chars
					     string start next after-space-p))))
			  (setf after-space-p space-p
				start next)))))
      (loop for item across (text-items paragraph)
	    for position from 0
	    do (etypecase item
		 (clim3:zone (add-zone item))
		 (integer (add-stop item position))
		 (run
		  (let ((string (coerce (chars item)
					'(simple-array character (*)))))
		    (unless bidi-p (setf bidi-p (needs-bidi-p string direction)))
                    (use-style (run-value item))
		    (loop with start = 0
			  for newline = (position #\Newline string
						  :start start)
			  do (add-chars string start
					(or newline (length string)))
			  until (null newline)
			  do (finish-line)
			     (incf index)
			     (setf start (1+ newline)))))))
      (when (null metrics)
        (use-style (row-value paragraph)))
      (finish-line))
    (when (or bidi-p (eq direction :rtl))
      (setf (words-bidi words) (resolve-contents paragraph direction)))
    (setf (words-starts words) (to-positions starts)
	  (words-ends words) (to-positions ends)
	  (words-origins words) (to-positions origins)
	  (words-lefts words) (to-positions lefts)
	  (words-rights words) (to-positions rights)
	  (words-widest words) (loop for left in lefts
				     for right in rights
				     maximize (- right left))
	  (words-breaks words) (to-positions breaks)
	  (words-stop-widths words) stop-widths)
    (if (and (uniform-p ascents) (uniform-p depths))
	(setf (words-ascent words) (first ascents)
	      (words-depth words) (first depths))
	(setf (words-ascents words) (to-positions ascents)
	      (words-depths words) (to-positions depths)))
    words))

(defun paragraph-words (paragraph)
  (or (cached-arrangement paragraph)
      (setf (cached-arrangement paragraph) (measure-words paragraph))))

(defmethod arrangement ((row clim3:paragraph))
  (paragraph-words row))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Breaking lines.

(defun item-starts (paragraph)
  (let ((words (paragraph-words paragraph)))
    (or (words-item-starts words)
	(setf (words-item-starts words)
	      (let ((start 0))
		(map 'positions
		     (lambda (item)
		       (prog1 start
			 (incf start (item-length item))))
		     (text-items paragraph)))))))

;;; Return the number of pixels that the characters of ITEM from FROM to TO
;;; need on a line.
(defun part-pixels (paragraph item from to)
  (if (clim3:zone-p item)
      (item-pixels item)
      (clim3-fonts:text-width
       (clim3-ext:text-style-font (clim3-ext:client paragraph) (style item))
       (subseq (chars item) from to))))

;;; Return true if the line that begins with the index INDEX is not the rest
;;; of another one.
(defun after-newline-p (paragraph index)
  (or (zerop index)
      (let* ((starts (item-starts paragraph))
	     (i (1- (first-index (lambda (i) (>= (aref starts i) index))
				 (length starts))))
	     (item (aref (text-items paragraph) i)))
	(and (typep item 'run)
	     (char= (char (chars item) (- index (aref starts i) 1))
		    #\Newline)))))

;;; Call FUNCTION with each character of ITEM, which is a run, from FROM to TO
;;; when the first one starts PEN pixels to the right of some place.  The
;;; arguments are where the character starts, where the next one does if
;;; nothing comes between, and how far the ink sticks out on either side.
(defun map-over-characters (function port item from to pen)
  (loop with string = (subseq (chars item) from to)
	with style = (style item)
	with metrics = (clim3-fonts:font-metrics port style)
	with positions = (clim3-fonts:text-positions
			  (clim3-ext:text-style-font port style) string)
	for j from 1 to (length string)
	for right = (+ pen (aref positions j))
	do (multiple-value-bind (width left-overhang right-overhang)
	       (values-list
		(clim3-fonts:character-metrics-at metrics string (1- j)))
	     (funcall function
		      (- right width) right left-overhang right-overhang))))

;;; Return the position of the leftmost ink of the characters of ITEM from
;;; FROM to TO when the first one starts at PEN, or PEN if that is less.
(defun part-ink-left (paragraph item from to pen)
  (let ((ink-left pen))
    (unless (clim3:zone-p item)
      (map-over-characters
       (lambda (origin right left-overhang right-overhang)
	 (declare (ignore right right-overhang))
	 (setf ink-left (min ink-left (- origin left-overhang))))
       (clim3-ext:client paragraph) item from to pen))
    ink-left))

;;; Return the width in units of the item with the index I, which is a stop.
(defun stop-width (paragraph i)
  (cdr (assoc i (words-stop-widths (paragraph-words paragraph)))))

;;; The left margin and the stops are rounded down from the left edge of the
;;; paragraph.  Then a zone, which is at an integer position in units, can be
;;; exactly there at any scale that is not less than 1.
(defun left-margin-pixels (paragraph)
  (values (floor (* (left-margin (line-format paragraph))
		    clim3-ext:*scale*))))

;;; Return the distance in pixels from the left margin to STOP.
(defun stop-pixels (paragraph stop)
  (- (floor (* (+ (left-margin (line-format paragraph)) stop)
	       clim3-ext:*scale*))
     (left-margin-pixels paragraph)))

;;; Call FUNCTION with each item that has something between the indices
;;; START and END, which are on the same line, the part of the item as two
;;; positions in it, and the distance in pixels from the left edge of the
;;; line, provided that the line is not closed up.  A part is only measured if
;;; there is another one after it.  The stops are left out.
(defun map-line-parts (function paragraph start end)
  (loop with items = (text-items paragraph)
	with starts of-type positions = (item-starts paragraph)
	with pen = 0
	;; What is known when there is a stop: whether it is on a line that is
	;; not the rest of another one, and the leftmost ink before the parts in
	;; UNMEASURED, which are lists of arguments for PART-INK-LEFT.
	with unbroken-p = :unknown
	with ink-left = 0
	with unmeasured = '()
	with first = (first-index (lambda (i) (>= (aref starts i) start))
				  (length starts))
	for i from (max 0 (1- first)) below (length starts)
	for item = (aref items i)
	for item-start = (aref starts i)
	for item-end = (+ item-start (item-length item))
	while (< item-start end)
	do (cond ((and (integerp item) (>= item-start start))
		  (when (eq unbroken-p :unknown)
		    (setf unbroken-p (after-newline-p paragraph start)))
		  (cond (unbroken-p
			 (loop until (null unmeasured)
			       do (setf ink-left
					(min ink-left
					     (apply #'part-ink-left paragraph
						    (pop unmeasured)))))
			 (setf pen (max pen
					(+ (stop-pixels paragraph item)
					   ink-left))))
			((> item-start start)
			 (incf pen (ceiling (* (stop-width paragraph i)
					       clim3-ext:*scale*))))))
		 ((> item-end start)
		  (let ((from (max 0 (- start item-start)))
			(to (- (min end item-end) item-start)))
		    (funcall function item from to pen)
		    (when (< item-end end)
		      (push (list item from to pen) unmeasured)
		      (incf pen (part-pixels paragraph item from to))))))))

;;; Return the left and the right edges of the characters from START to END
;;; in pixels as two vectors.  They are relative to where the first one starts.  If
;;; INK-P is true, then ink that sticks out is a part of a character, and
;;; the third value is a vector of where the characters start.
(defun character-edges (paragraph start end ink-p)
  (let ((port (clim3-ext:client paragraph))
	(lefts (make-array (- end start) :element-type '(signed-byte 32)))
	(rights (make-array (- end start) :element-type '(signed-byte 32)))
	(origins (make-array (- end start) :element-type '(signed-byte 32)))
	(i 0))
    (flet ((add (origin left right)
	     (setf (aref origins i) origin
		   (aref lefts i) left
		   (aref rights i) right)
	     (incf i)))
      (map-line-parts
       (lambda (item from to pen)
	 (if (clim3:zone-p item)
	     (add pen pen (+ pen (item-pixels item)))
	     (map-over-characters
	      (lambda (origin right left-overhang right-overhang)
		(if ink-p
		    (add origin
			 (- origin left-overhang)
			 (+ right right-overhang))
		    (add origin origin right)))
	      port item from to pen)))
       paragraph start end))
    (values lefts rights origins)))

;;; Call FUNCTION with each line when lines are broken between words so that
;;; they are not wider than WIDTH units, and in a word that is wider than
;;; SPACE units, which is not less.  The arguments are the indices of the first character and
;;; of the one after the last, the width, the width that the line would
;;; have with whatever comes next, or NIL if the line ends for another
;;; reason, the first word and the one after the last one that have
;;; something on the line, and the position of the left edge of the line
;;; relative to where its first character starts, which is not positive.
(defun map-lines (function paragraph width space)
  (declare (optimize speed) (function function) (fixnum width space))
  (let* ((words (paragraph-words paragraph))
	 (starts (words-starts words))
	 (ends (words-ends words))
	 (lefts (words-lefts words))
	 (rights (words-rights words))
	 (origins (words-origins words))
	 (first 0))
    (declare (type positions starts ends lefts rights origins)
	     (fixnum first))
    (loop for break of-type fixnum across (the positions (words-breaks words))
	  do (loop while (< first break)
		   do (let ((start (aref starts first))
			    (left (aref lefts first))
			    ;; The right edge of what is left of the word.
			    (right (aref rights first))
			    (origin (aref origins first))
			    (low (1+ first))
			    (high break)
			    (rest-p t))
			(declare (fixnum start left right origin low high))
			(when (and (> (- right left) space)
				   (> (- (aref ends first) start) 1))
			  (multiple-value-setq (rest-p start left right origin)
			    (break-word function paragraph space first)))
			;; The words below LOW are on the line, and those from
			;; HIGH are not.  Most lines are short.
			(let ((limit (+ left width)))
			  (declare (fixnum limit))
			  (loop with step of-type fixnum = 8
				for probe of-type fixnum = (+ low step)
				while (and (< probe high)
					   (<= (aref rights (1- probe)) limit))
				do (setf low probe
					 step (* 2 step))
				finally (setf high (min high probe)))
			  (loop while (< low high)
				do (let ((middle (ash (+ low high 1) -1)))
				     (if (<= (aref rights (1- middle)) limit)
					 (setf low middle)
					 (setf high (1- middle))))))
			(when rest-p
			  (funcall function
				   start (aref ends (1- low))
				   (- (if (= low (1+ first))
					  right
					  (aref rights (1- low)))
				      left)
				   (if (< low break)
				       (- (aref rights low) left)
				       nil)
				   first low (- left origin)))
			(setf first low))))))

;;; Return a vector of the characters from START to END, which are on the
;;; same line, with NIL for each zone.
(defun characters-between (paragraph start end)
  (let ((characters (make-array (- end start) :initial-element nil))
	(i 0))
    (map-line-parts (lambda (item from to pen)
		      (declare (ignore pen))
		      (unless (clim3:zone-p item)
			(replace characters (chars item)
				 :start1 i :start2 from :end2 to))
		      (incf i (- to from)))
		    paragraph start end)
    characters))

;;; CHARACTERS is what CHARACTERS-BETWEEN returned.
(defun combining-at-p (characters index)
  (let ((char (aref characters index)))
    (and (not (null char)) (clim3-characters:combining-p char))))

;;; Call FUNCTION with each line that is filled by a part of WORD, which
;;; does not fit on a line.  Return true if there is something left of the
;;; word, and then also its index, its left and its right edge, and where
;;; it starts.  A word can begin with spaces, and those after the end of a
;;; line are not shown.
(defun break-word (function paragraph width word)
  (let* ((words (paragraph-words paragraph))
	 (start (aref (words-starts words) word))
	 (position (aref (words-origins words) word))
	 (count (- (aref (words-ends words) word) start))
	 (characters (characters-between paragraph start (+ start count)))
	 (from 0))
    (multiple-value-bind (lefts rights origins)
	(let ((clim3-ext:*scale* 1))
	  (character-edges paragraph start (+ start count) t))
      (loop
	;; There can be a stop before the first character.
	(let ((left (if (zerop from) (min 0 (aref lefts 0)) (aref lefts from)))
	      (right (aref rights from))
	      (origin (if (zerop from) 0 (aref origins from)))
	      (to (1+ from)))
	  (loop while (< to count)
		do (let ((new-left (min left (aref lefts to)))
			 (new-right (max right (aref rights to))))
		     (when (and (> (- new-right new-left) width)
				(not (combining-at-p characters to)))
		       (funcall function
				(+ start from) (+ start to)
				(- right left) (- new-right new-left)
				word (1+ word) (- left origin))
		       (return))
		     (setf left new-left
			   right new-right)
		     (incf to)))
	  (when (= to count)
	    (return (values t (+ start from)
			    (+ position left) (+ position right)
			    (+ position origin))))
	  (setf from (position #\Space characters
			       :start to :test-not #'eql))
	  (when (null from)
	    (return (values nil start 0 0 0))))))))

;;; Return the largest ascent and the largest depth of what is between the
;;; indices START and END.  As for a word, spaces only count when they come
;;; before everything else.
(defun range-dimensions (paragraph start end)
  (let ((port (clim3-ext:client paragraph))
	(max-ascent 0) (max-depth 0) (blank-p t))
    (flet ((add (ascent depth)
	     (setf max-ascent (max max-ascent ascent)
		   max-depth (max max-depth depth))))
      (map-line-parts
       (lambda (item from to pen)
	 (declare (ignore pen))
	 (if (clim3:zone-p item)
	     (multiple-value-bind (width ascent depth) (item-dimensions item)
	       (declare (ignore width))
	       (add ascent depth)
	       (setf blank-p nil))
	     (let ((solid-p (find #\Space (chars item)
				  :start from :end to :test-not #'eql)))
	       (when (or blank-p solid-p)
		 (multiple-value-call #'add
                   (run-dimensions port (run-value item))))
	       (when solid-p
		 (setf blank-p nil)))))
       paragraph start end))
    (values max-ascent max-depth)))

;;; Return the ascent and the depth of the line from START to END, which has
;;; something of the words from FIRST-WORD to END-WORD.
(defun line-dimensions (paragraph start end first-word end-word)
  (let* ((words (paragraph-words paragraph))
	 (ascents (words-ascents words))
	 (depths (words-depths words))
	 (ascent (words-ascent words))
	 (depth (words-depth words)))
    (cond ((or (/= start (aref (words-starts words) first-word))
	       (/= end (aref (words-ends words) (1- end-word))))
	   (setf (values ascent depth)
		 (range-dimensions paragraph start end)))
	  ((not (null ascents))
	   (loop for word from first-word below end-word
		 do (setf ascent (max ascent (aref ascents word))
			  depth (max depth (aref depths word))))))
    (values ascent (+ depth (line-spacing paragraph)))))

;;; Return the width that lines are filled to when PARAGRAPH is WIDTH units
;;; wide, and the space between the margins.  A word that is wider than the
;;; first one is only broken if it is also wider than the second one.
(defun text-width (paragraph width)
  (let* ((format (line-format paragraph))
	 (space (max 0 (- width (margins format)))))
    (values (min space (or (wrap-width format) space))
	    space)))

;;; Return the width that PARAGRAPH prefers for longer lines.
(defun longest-line (paragraph)
  (or (wrap-width (line-format paragraph))
      (preferred-width paragraph)))

;;; Return the height of PARAGRAPH when it is WIDTH units wide.
(defun paragraph-height (paragraph width)
  (let ((words (paragraph-words paragraph)))
    (multiple-value-bind (width space) (text-width paragraph width)
      (unless (and (<= (words-least-width words) space)
		   (< space (words-end-width words)))
	(let ((height 0)
	      (least most-negative-fixnum)
	      (end most-positive-fixnum))
	  (declare (fixnum height least end))
	  (map-lines (lambda (start line-end line-width next-width first-word
			      end-word ink-left)
		       (declare (fixnum start line-end line-width)
				(ignore ink-left))
		       ;; One character is on a line even if it does not fit.
		       (when (> (- line-end start) 1)
			 (setf least (max least line-width)))
		       ;; A line can also end because of the line format.
		       (unless (or (null next-width)
				   (<= (the fixnum next-width) space))
			 (setf end (min end (the fixnum next-width))))
		       (multiple-value-bind (ascent depth)
			   (line-dimensions paragraph start line-end
					    first-word end-word)
			 (declare (fixnum ascent depth))
			 (incf height (+ ascent depth))))
		     paragraph width space)
	  (setf (words-height words) height
		(words-least-width words) least
		(words-end-width words) end))))
    (words-height words)))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:paragraph))
  (let* ((words (paragraph-words zone))
	 (lefts (words-lefts words))
	 (rights (words-rights words))
	 (widest-word (words-widest words))
	 (widest-line (loop for first = 0 then break
			    for break across (words-breaks words)
			    maximize (- (aref rights (1- break))
					(aref lefts first)))))
    (let ((margins (margins (line-format zone))))
      (setf (clim3-ext:hsprawl zone)
	    (clim3-sprawl:sprawl
	     (+ margins widest-word)
	     (+ margins (max widest-word
			     (min widest-line (longest-line zone))))
	     nil)))))

(defmethod clim3-ext:compute-height-depends-on-width-p
    ((zone clim3:paragraph))
  t)

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:paragraph) width)
  (let ((height (paragraph-height zone width)))
    (clim3-sprawl:sprawl height height nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The place of each line.

(defstruct (paragraph-line (:copier nil) (:conc-name line-))
  start end visual
  ;; The position of the first character in pixels, and of the top.
  hpos vpos
  ascent depth
  ;; Either NIL, or for each character the number of pixels that it is moved
  ;; to the left by, so that the line fits.
  shifts
  ;; What PAINTED-PARTS returned, or :UNKNOWN.
  (painted-parts :unknown))

;;; Return a vector of COUNT distances that makes a line EXCESS pixels
;;; narrower.  No space becomes less than half as wide.  If that is not
;;; enough, then all characters move closer together.
(defun character-shifts (characters count excess origins rights)
  (let ((shifts (make-array count)))
    ;; What comes after a stop does not start where the space before it ends.
    (flet ((space-width (i)
	     (if (and (eql (aref characters i) #\Space) (< (1+ i) count))
		 (- (min (aref rights i) (aref origins (1+ i)))
		    (aref origins i))
		 0)))
      (let ((space (loop for i from 0 below count sum (space-width i))))
	(if (<= (* 2 excess) space)
	    (loop with space-before = 0
		  for i from 0 below count
		  do (setf (aref shifts i)
			   (floor (* excess space-before) space))
		     (incf space-before (space-width i)))
	    (loop for i from 0 below count
		  do (setf (aref shifts i) (floor (* excess i) (1- count))))))
      (loop for i from 1 below count
	    do (when (combining-at-p characters i)
		 (setf (aref shifts i) (aref shifts (1- i))))))
    shifts))

(defun closing-shifts (paragraph start count excess origins rights)
  (character-shifts (characters-between paragraph start (+ start count))
		    count excess origins rights))

;;; Return the width in pixels of the line from START to END, the position of
;;; its left edge relative to where its first character starts, and its
;;; shifts, when there are LIMIT pixels.
(defun fit-line (paragraph start end limit)
  (multiple-value-bind (lefts rights origins)
      (character-edges paragraph start end t)
    (let* ((count (- end start))
	   (left (reduce #'min lefts :initial-value 0))
	   (right (reduce #'max rights :initial-value 0))
	   (excess (- right left limit)))
      (if (and (plusp excess) (> count 1))
	  (values limit left
		  (closing-shifts paragraph start count excess
				  origins rights))
	  (values (- right left) left nil)))))

;;; WIDTH is in units.
(defun paragraph-lines-for-width (paragraph width)
  (let ((vpos 0)
	(left (left-margin (line-format paragraph)))
	(left-pixels (left-margin-pixels paragraph))
	(source (words-bidi (paragraph-words paragraph)))
	(lines '()))
    (multiple-value-bind (width space) (text-width paragraph width)
      (map-lines
       (lambda (start end line-width next-width first-word end-word ink-left)
	 (declare (ignore next-width))
	 (multiple-value-bind (ascent depth)
	     (line-dimensions paragraph start end first-word end-word)
	   (let ((limit (max 0 (- (floor (* (+ left (max width line-width))
					    clim3-ext:*scale*))
				  left-pixels))))
	     (multiple-value-bind (line-width ink-left shifts visual)
		 (cond (source (arrange-visual-line paragraph source start end limit))
		       ((= clim3-ext:*scale* 1) (values line-width ink-left nil))
		       (t (fit-line paragraph start end limit)))
	       (let ((free (max 0 (- limit line-width))))
		 (push (make-paragraph-line
			:start start :end end :visual visual
			:hpos (+ left-pixels
				 (ecase (align paragraph)
				   (:left 0)
				   (:center (floor free 2))
				   (:right free))
				 (- ink-left))
			:vpos vpos
			:ascent ascent :depth depth
			:shifts shifts)
		       lines))))
	   (incf vpos (+ ascent depth))))
       paragraph width space))
    (coerce (nreverse lines) 'simple-vector)))

;;; Return the distance that the character with the index INDEX is moved to
;;; the left by.
(defun line-shift (line index)
  (if (null (line-shifts line))
      0
      (aref (line-shifts line) (- index (line-start line)))))

;;; Call FUNCTION with each part of an item that is on LINE and is not
;;; interrupted: the item, the part as two positions in it, and the
;;; horizontal position in PARAGRAPH, in pixels.
(defun map-placed-parts (function paragraph line)
  (when (line-visual line)
    (return-from map-placed-parts (map-visual-parts function line)))
  (let ((index (line-start line))
	(origins (if (null (line-shifts line))
		     nil
		     (nth-value 2 (character-edges
				   paragraph (line-start line) (line-end line)
				   nil)))))
    (map-line-parts
     (lambda (item from to pen)
       (if (null origins)
	   (funcall function item from to (+ (line-hpos line) pen))
	   (loop while (< from to)
		 do (let* ((shift (line-shift line index))
			   (count (loop for i from index
					  below (+ index (- to from))
					while (= shift (line-shift line i))
					count t)))
		      (funcall function item from (+ from count)
			       (+ (line-hpos line)
				  (- (aref origins (- index (line-start line)))
				     shift)))
		      (incf from count)
		      (incf index count)))))
     paragraph (line-start line) (line-end line))))

;;; The lines are remembered, because they are needed each time that some
;;; part of a paragraph is painted.
(defun current-lines (paragraph)
  (let* ((words (arrangement paragraph))
	 (width (clim3:width paragraph))
	 (key (list width clim3-ext:*scale* (align paragraph)
		    (line-spacing paragraph))))
    (unless (equal key (words-lines-key words))
      (setf (words-lines words) (paragraph-lines-for-width paragraph width)
	    (words-lines-key words) key
	    (words-ink-top words) nil))
    (words-lines words)))

(defun line-baseline (line)
  (+ (line-vpos line) (line-ascent line)))

;;; Return the last one of LINES with a value of KEY that is not greater than
;;; VALUE, or the first one.
(defun last-line (lines key value)
  (declare (function key))
  (aref lines (max 0 (1- (first-index (lambda (i)
					(> (funcall key (aref lines i)) value))
				      (length lines))))))

;;; Call FUNCTION with the vertical positions of the top and of the bottom
;;; of each line.  PARAGRAPH must have a size.
(defun map-over-lines (function paragraph)
  (clim3-ext:with-scale-of (paragraph)
    (loop for line across (current-lines paragraph)
	  do (funcall function
		      (line-vpos line)
		      (+ (line-vpos line) (line-ascent line)
			 (line-depth line))))))

;;; Return a list with one element for each line that PARAGRAPH has when it
;;; is WIDTH units wide.  An element is a list of the index of the first
;;; character and that of the one after the last.
(defun clim3-ext:paragraph-lines (paragraph width)
  (clim3-ext:with-scale-of (paragraph)
    (loop for line across (paragraph-lines-for-width paragraph width)
	  collect (list (line-start line) (line-end line)))))

(defmethod clim3-ext:baseline ((zone clim3:paragraph))
  (clim3-ext:ensure-hsprawl-valid zone)
  (line-ascent (aref (paragraph-lines-for-width
		      zone (clim3-sprawl:size (clim3:hsprawl zone)))
		     0)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:paragraph))
  (when (some #'clim3:zone-p (text-items zone))
    (loop for line across (current-lines zone)
	  do (map-placed-parts
	      (lambda (item from to hpos)
		(declare (ignore from to))
		(when (clim3:zone-p item)
		  (multiple-value-bind (width ascent depth)
		      (item-dimensions item)
		    (setf (clim3-ext:hpos item) (units-above hpos))
		    (setf (clim3-ext:vpos item)
			  (+ (line-vpos line) (- (line-ascent line) ascent)))
		    (clim3-ext:impose-size item width (+ ascent depth)))))
	      zone line))))

(defmethod clim3-ext:appearance ((zone clim3:paragraph))
  (let ((appearance (call-next-method)))
    (if (null (spans zone))
	appearance
	(cons (loop for (line start) in (spans zone)
                    for feedback = (inline-feedback line)
                    for changes = (changing-inks line)
                    when (or feedback changes)
                      collect (list start feedback changes))
	      appearance))))

;;; Return a list with an element for each part of LINE that is not a zone: the
;;; characters, the run that they belong to, and their horizontal position in
;;; pixels.
(defun painted-parts (paragraph line)
  (when (eq (line-painted-parts line) :unknown)
    (let ((parts '()))
      (map-placed-parts
       (lambda (item from to hpos)
	 (unless (clim3:zone-p item)
	   (push (list (subseq (chars item) from to) item hpos) parts)))
       paragraph line)
      (setf (line-painted-parts line) (nreverse parts))))
  (line-painted-parts line))

;;; Return two rows of pixels, relative to the baseline of a line, between
;;; which all of the ink of each line is.
(defun ink-rows (paragraph)
  (let ((words (paragraph-words paragraph)))
    (when (null (words-ink-top words))
      (let ((top 0) (bottom 0))
	(flet ((include (item string)
		 (multiple-value-bind (item-top item-bottom)
		     (clim3-fonts:text-ink-rows
		      (clim3-fonts:font-metrics clim3:*port* (style item)) string)
                   (let* ((value (run-value item))
                          (scale clim3-ext:*scale*)
                          (offset (* scale (clim3:rendition-baseline-offset value))))
                     (multiple-value-bind (above below) (run-dimensions clim3:*port* value)
                       (setf top (min top (floor (- item-top offset)) (floor (* (- above) scale)))
                             bottom (max bottom (ceiling (- item-bottom offset))
                                         (ceiling (* below scale)))))))))
	  (if (words-bidi words)
	      (loop for line across (words-lines words)
		    do (loop for (string item) in (painted-parts paragraph line)
			     do (include item string)))
	      (loop for item across (text-items paragraph)
		    when (typep item 'run) do (include item (chars item)))))
	(setf (words-ink-top words) top
	      (words-ink-bottom words) bottom)))
    (values (words-ink-top words) (words-ink-bottom words))))

;;; Return the index of the first line with ink that can be painted right now,
;;; and of the one after the last.
(defun lines-to-paint (paragraph lines)
  (if (clim3-ext:paints-pixels-p clim3:*port*)
      (multiple-value-bind (first-row end-row)
	  (clim3-port:painted-rows clim3:*port*)
	(multiple-value-bind (ink-top ink-bottom) (ink-rows paragraph)
	  (flet ((baseline (i)
		   (clim3-port:edge
		    (+ clim3-port:*vpos*
		       (* clim3-ext:*scale* (line-baseline (aref lines i)))))))
	    (values (first-index (lambda (i)
				   (> (+ (baseline i) ink-bottom) first-row))
				 (length lines))
		    (first-index (lambda (i)
				   (>= (+ (baseline i) ink-top) end-row))
				 (length lines))))))
      (values 0 (length lines))))

;;; Return the index of the first one of LINES that is in *ROWS-IN-VIEW*, and of
;;; the one after the last.
(defun lines-in-view (lines)
  (if (null clim3-ext:*rows-in-view*)
      (values 0 (length lines))
      (destructuring-bind (first-row end-row) clim3-ext:*rows-in-view*
	(flet ((bottom (line)
		 (+ (line-vpos line) (line-ascent line) (line-depth line))))
	  (values (first-index (lambda (i) (> (bottom (aref lines i)) first-row))
			       (length lines))
		  (first-index (lambda (i) (>= (line-vpos (aref lines i)) end-row))
			       (length lines)))))))

;;; The text of an inline line is in here as well.
(defmethod clim3-ext:areas-to-read ((zone clim3:paragraph))
  (let ((lines (current-lines zone)))
    (multiple-value-bind (first end) (lines-in-view lines)
      (loop for i from first below end
	    for line = (aref lines i)
	    append (loop for (string run hpos) in (painted-parts zone line)
			 append (word-areas (clim3-ext:client zone) (style run) string
					    (/ hpos clim3-ext:*scale*)
					    (line-vpos line)
					    (+ (line-ascent line)
					       (line-depth line))))))))

(defmethod clim3-ext:areas-to-read ((zone inline-line))
  (if (inline-p zone)
      (loop with hpos = (clim3:hpos zone) and vpos = (clim3:vpos zone)
	    for (x y width height) in (sort (copy-list (bands zone)) #'< :key #'second)
	    collect (list (- x hpos) (- y vpos) width height))
      (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone clim3:paragraph))
  :clipped)

(defmethod clim3-ext:paint ((zone clim3:paragraph))
  (let ((lines (current-lines zone)))
    (multiple-value-bind (first end) (lines-to-paint zone lines)
      (let ((*feedback-ink* (feedback-ink zone)))
        (flet ((paint-parts (background-pass)
                 (loop for i from first below end
                       for line = (aref lines i)
                       do (loop for (string run hpos) in (painted-parts zone line)
                                for value = (run-value run)
                                when (or (not background-pass) (clim3:rendition-background-ink value))
                                  do (clim3:with-position ((/ hpos clim3-ext:*scale*) 0)
                                       (paint-run string value (line-baseline line)
                                                  background-pass t))))))
          (paint-parts t)
          (loop for (child) in (spans zone) do (paint-feedback child))
          (paint-parts nil)
          ;; A presentation can share a shaped run with its neighbours.
          ;; Repaint through its exact bands, without splitting the run.
          (loop for (child) in (spans zone)
                for ink = (and (inline-feedback child) (feedback-ink child))
                when ink do
                  (let ((*feedback-ink* ink))
                    (loop for (x y width height) in (bands child)
                          do (clim3:with-area (x y width height)
                               (clim3:with-position ((- x) (- y))
                                 (paint-parts nil))))))))))
  (call-next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding characters.  PARAGRAPH must have been laid out.

;;; Return the horizontal position in PARAGRAPH of the place before the
;;; character with the index INDEX, the vertical position of the top of its
;;; line, and the height of that line.  A place between two lines is at the
;;; beginning of the second one, unless there are spaces after it that are
;;; not shown.  TRAILING-P chooses the edge of the preceding character
;;; rather than the following one where they differ.
(defun clim3-ext:paragraph-index-position (paragraph index &key trailing-p)
  (check-type index (integer 0))
  (unless (<= index (reduce #'+ (text-items paragraph) :key #'item-length))
    (error "There is no index ~d in ~s." index paragraph))
  (clim3-ext:with-scale-of (paragraph)
    (index-position paragraph index trailing-p)))

;;; The place at the top of a view is the start of a line.
(defmethod clim3-layout::part-at ((zone clim3:paragraph) vpos)
  (clim3-ext:with-scale-of (zone)
    (line-start (last-line (current-lines zone) #'line-vpos vpos))))

(defmethod clim3-layout::part-extent ((zone clim3:paragraph) (index integer))
  (clim3-ext:with-scale-of (zone)
    (let ((lines (current-lines zone)))
      ;; The paragraph can have become shorter since the last layout.
      (when (<= index (line-end (aref lines (1- (length lines)))))
	(let ((line (last-line lines #'line-start index)))
	  (values (line-vpos line) (+ (line-ascent line) (line-depth line))))))))

;;; Return a vector of the distances in pixels from where LINE starts to the
;;; place before each of its characters, and to the end of the last one.  The
;;; place before a character is where the preceding one ends, unless there is
;;; a stop between them.
(defun places-in-line (paragraph line)
  (let* ((start (line-start line))
	 (end (line-end line))
	 (count (- end start))
	 (rights (nth-value 1 (character-edges paragraph start end nil)))
	 (places (make-array (1+ count) :initial-element 0)))
    (replace places rights :start1 1)
    (let ((i 0))
      (map-line-parts (lambda (item from to pen)
			(declare (ignore item))
			(setf (aref places i) pen)
			(incf i (- to from)))
		      paragraph start end))
    (loop for i from 0 to count
	  do (decf (aref places i)
		   (line-shift line (min (+ start i) (max start (1- end))))))
    places))

(defun line-at-index (paragraph index trailing-p)
  (let* ((lines (current-lines paragraph))
	 (line (last-line lines #'line-start index)))
    (if (and trailing-p (plusp index) (= (line-start line) index))
	(let ((previous (last-line lines #'line-start (1- index))))
	  (if (= (line-end previous) index) previous line))
	line)))

(defun index-position (paragraph index &optional trailing-p)
  (let* ((line (line-at-index paragraph index trailing-p))
	 (offset (- (min index (line-end line)) (line-start line)))
	 (hpos (if (line-visual line)
		   (visual-gap line index trailing-p)
		   (aref (places-in-line paragraph line) offset))))
    (values (values (floor (+ (line-hpos line) hpos) clim3-ext:*scale*))
	    (line-vpos line)
	    (+ (line-ascent line) (line-depth line)))))

;;; Return the index of the place between two characters that is nearest to
;;; the unit at a position in PARAGRAPH.  For bidirectional lines the
;;; second value says whether this is the trailing edge.
(defun clim3-ext:paragraph-index-at (paragraph hpos vpos)
  (clim3-ext:with-scale-of (paragraph)
    (let* ((line (last-line (current-lines paragraph) #'line-vpos vpos))
	   (start (line-start line))
	   (hpos (- (* hpos clim3-ext:*scale*) (line-hpos line))))
      (when (line-visual line)
	(multiple-value-bind (index trailing-p) (visual-hit line hpos)
	  (return-from clim3-ext:paragraph-index-at (values index trailing-p))))
      (let* ((places (places-in-line paragraph line))
	     (rights (nth-value 1 (character-edges paragraph start (line-end line) nil)))
	     (characters (characters-between paragraph start (line-end line)))
	     (count (length characters)))
	(+ start
	   (or (loop for offset from 0 below count
		     for right = (- (aref rights offset)
				    (line-shift line (min (+ start offset 1)
							  (1- (line-end line)))))
		     when (and (< (* 2 hpos) (+ (aref places offset) right))
			       (not (combining-at-p characters offset)))
		       return offset)
	       count))))))
