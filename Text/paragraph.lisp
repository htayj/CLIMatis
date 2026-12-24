(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The dimensions of characters and words.
;;;
;;; Each port remembers those of the fonts that it has used, so that
;;; ports in different threads do not have to wait for each other.

(defclass font-metrics ()
  ((%ascent :initarg :ascent :reader ascent)
   (%depth :initarg :depth :reader depth)
   ;; Maps a character to a list of its width, and the number of pixels
   ;; that its ink sticks out to the left and to the right.
   (%characters :initform (make-hash-table :test #'eql) :reader characters)
   ;; Maps a word to an instance of WORD-METRICS.
   (%words :initform (make-hash-table :test #'equal) :reader known-words)
   (%space-width :initarg :space-width :reader space-width)
   ;; The distance that a space adds after another space.
   (%next-space-width :initarg :next-space-width :reader next-space-width)))

;;; The dimensions of a word that is a part of a longer text.  The distance
;;; between a space and the word next to it depends on the kerning.
(defstruct (word-metrics (:copier nil) (:conc-name word-))
  ;; The distance from the end of a space to the word.
  (lead 0 :type fixnum)
  (width 0 :type fixnum)
  ;; The distance from the end of the word to the end of a space after it.
  (trail 0 :type fixnum)
  (left-overhang 0 :type fixnum)
  (right-overhang 0 :type fixnum))

;;; When there are more words than this, all of them are forgotten.
(defparameter *maximum-known-words* 20000)

(defvar *port-metrics*
  (make-hash-table :test #'eq :weakness :key :synchronized t))

(defun make-font-metrics (port style)
  (let ((spaces (clim3:text-positions port style "  ")))
    (make-instance 'font-metrics
      :ascent (clim3:text-style-ascent port style)
      :depth (1+ (clim3:text-style-descent port style))
      :space-width (aref spaces 1)
      :next-space-width (- (aref spaces 2) (aref spaces 1)))))

(defun font-metrics (port style)
  (let ((table (or (gethash port *port-metrics*)
		   (setf (gethash port *port-metrics*)
			 (make-hash-table :test #'eq :weakness :key))))
	(font (clim3-ext:text-style-font port style)))
    (or (gethash font table)
	(setf (gethash font table) (make-font-metrics port style)))))

(defun character-metrics (port style metrics char)
  (or (gethash char (characters metrics))
      (setf (gethash char (characters metrics))
	    (let* ((string (string char))
		   (width (clim3:text-width port style string)))
	      (multiple-value-bind (left right)
		  (clim3:text-ink-extents port style string)
		(list width (max 0 (- left)) (max 0 (- right width))))))))

(defun measure-word (port style metrics word)
  (let* ((length (length word))
	 (positions (clim3:text-positions
		     port style (concatenate 'string " " word " "))))
    (destructuring-bind (first-width left-overhang right-overhang)
	(character-metrics port style metrics (char word 0))
      (declare (ignore right-overhang))
      (let ((left (- (aref positions 2) first-width))
	    (right (aref positions (1+ length))))
	(make-word-metrics
	 :lead (- left (aref positions 1))
	 :width (- right left)
	 :trail (- (aref positions (+ length 2)) right)
	 :left-overhang left-overhang
	 :right-overhang (third (character-metrics
				 port style metrics
				 (char word (1- length)))))))))

(defun word-metrics (port style metrics word)
  (let ((table (known-words metrics)))
    (or (gethash word table)
	(progn (when (>= (hash-table-count table) *maximum-known-words*)
		 (clrhash table))
	       (setf (gethash word table)
		     (measure-word port style metrics word))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PARAGRAPH.
;;;
;;; A paragraph is a row that shows its contents on as many lines as it
;;; takes for them to fit in its width.  A line ends at a newline, or
;;; before a word that does not fit.  The spaces before that word are not
;;; shown.  A word that is wider than the paragraph is broken between two
;;; characters.  A zone in the contents counts as a character of a word.
;;;
;;; An index is a number of characters and zones, counted from the
;;; beginning of the contents.  The characters are those of the strings,
;;; so newlines and spaces that are not shown count as well.

(defclass clim3:paragraph (row)
  ((%align :initarg :align :initform :left :reader align)
   ;; The color of the text of a stream that writes to the paragraph.
   (%color :initarg :color :initform *default-color* :reader color)
   ;; The paragraph prefers to be this wide if its lines are longer.
   (%preferred-width :initarg :preferred-width :initform 400
		     :reader preferred-width)
   ;; The number of additional pixels below each line.
   (%line-spacing :initarg :line-spacing :initform 0
		  :reader line-spacing)))

;;; CONTENTS is either an item or a list of items.  An item is a string, a
;;; zone, or a list of a string and the keyword arguments :STYLE and
;;; :COLOR.  The style of an item is merged with STYLE.
(defun clim3:paragraph (contents &key style color (align :left)
				   (preferred-width 400) (line-spacing 0))
  (check-type align (member :left :center :right))
  (check-type line-spacing (integer 0))
  (check-type preferred-width (integer 0))
  (let* ((style (if (null style)
		    clim3:*default-text-style*
		    (clim3:merge-text-styles style)))
	 (color (or color *default-color*))
	 (items (if (listp contents) contents (list contents)))
	 (paragraph (make-instance 'clim3:paragraph
		      :style style
		      :color color
		      :align align
		      :preferred-width preferred-width
		      :line-spacing line-spacing)))
    (clim3-ext:check-unconnected (remove-if-not #'clim3:zone-p items))
    (flet ((add-string (string &key ((:style item-style)) ((:color item-color)))
	     (append-chars paragraph string 0 (length string)
			   (if (null item-style)
			       style
			       (clim3:merge-text-styles item-style style))
			   (or item-color color))))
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
;;; paragraph were a single line.  A word starts and ends where the ink of
;;; its first and its last character does if that sticks out, so that the
;;; ink of a line fits as well.  The spaces at the beginning of the
;;; paragraph and after a newline belong to the word that follows.  Other
;;; spaces are between words.  When there is nothing between two newlines,
;;; there is a word without any characters.

(deftype positions () '(simple-array (signed-byte 32) (*)))

(defstruct (words (:copier nil) (:constructor make-words ()))
  ;; The index of the first character and of the one after the last.
  (starts nil :type (or null positions))
  (ends nil :type (or null positions))
  (lefts nil :type (or null positions))
  (rights nil :type (or null positions))
  ;; The dimensions of each word, or NIL if they are all the same.
  (ascents nil :type (or null positions))
  (depths nil :type (or null positions))
  (ascent 0 :type fixnum)
  (depth 0 :type fixnum)
  ;; For each newline, and for the end, the number of words before it.
  (breaks nil :type (or null positions))
  ;; The lines are the same for all widths from LEAST-WIDTH up to, but not
  ;; including, END-WIDTH.
  (least-width 1 :type fixnum)
  (end-width 0 :type fixnum)
  (height 0 :type fixnum))

(defun to-positions (list)
  (coerce (reverse list) 'positions))

(defun uniform-p (list)
  (every (lambda (element) (eql element (first list))) (rest list)))

(defun item-dimensions (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (multiple-value-bind (width height) (clim3:natural-size zone)
    (let ((baseline (clim3-ext:baseline zone)))
      (values width baseline (- height baseline)))))

(defun measure-words (paragraph)
  (let ((port (clim3-ext:client paragraph))
	(words (make-words))
	(starts '()) (ends '()) (lefts '()) (rights '())
	(ascents '()) (depths '()) (breaks '())
	(count 0) (index 0) (pen 0)
	;; The word that is not finished yet, if START is not NIL.  It is
	;; blank as long as it only has spaces.
	(start nil) (left 0) (right 0) (ascent 0) (depth 0) (blank-p nil)
	(line-start-p t))
    (declare (fixnum count index pen left right ascent depth))
    (labels ((begin-word (word-left)
	       (setf start index left word-left right word-left
		     ascent 0 depth 0 line-start-p nil))
	     (extend-word (new-right new-ascent new-depth)
	       (setf right new-right
		     ascent (max ascent new-ascent)
		     depth (max depth new-depth)))
	     (finish-word ()
	       (push start starts) (push index ends)
	       (push left lefts) (push right rights)
	       (push ascent ascents) (push depth depths)
	       (incf count)
	       (setf start nil))
	     (finish-line (metrics)
	       (when line-start-p
		 (begin-word pen)
		 (extend-word pen (ascent metrics) (depth metrics)))
	       (unless (null start)
		 (finish-word))
	       (push count breaks)
	       (setf line-start-p t))
	     (add-zone (zone)
	       (multiple-value-bind (width ascent depth) (item-dimensions zone)
		 (when (null start)
		   (begin-word pen))
		 (setf blank-p nil)
		 (incf pen width)
		 (extend-word pen ascent depth)
		 (incf index)))
	     (add-spaces (width length metrics)
	       (cond (line-start-p
		      (begin-word pen)
		      (setf blank-p t))
		     ((and (not (null start)) (not blank-p))
		      (finish-word)))
	       (incf pen width)
	       (incf index length)
	       (unless (null start)
		 (extend-word pen (ascent metrics) (depth metrics))))
	     (add-word (word lead metrics)
	       (let ((left (+ pen lead)))
		 (declare (fixnum left))
		 (when (null start)
		   (begin-word (- left (word-left-overhang word))))
		 (setf blank-p nil)
		 (setf pen (+ left (word-width word)))
		 (extend-word (+ pen (word-right-overhang word))
			      (ascent metrics) (depth metrics))))
	     ;; Add the characters of STRING from START to END, none of
	     ;; which is a newline.
	     (add-chars (string start end style metrics)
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
					 (space-width metrics)
					 (word-trail word))
				     (* (1- length) (next-space-width metrics)))
				  length metrics))
				(t
				 (setf word (word-metrics
					     port style metrics
					     (subseq string start next)))
				 (add-word word
					   (if after-space-p (word-lead word) 0)
					   metrics)
				 (incf index length)))
			  (setf after-space-p space-p
				start next)))))
      (let ((metrics nil))
	(loop for item across (items paragraph)
	      do (if (clim3:zone-p item)
		     (add-zone item)
		     (let ((string (coerce (chars item)
					   '(simple-array character (*)))))
		       (setf metrics (font-metrics port (style item)))
		       (loop with start = 0
			     for newline = (position #\Newline string
						     :start start)
			     do (add-chars string start
					   (or newline (length string))
					   (style item) metrics)
			     until (null newline)
			     do (finish-line metrics)
				(incf index)
				(setf start (1+ newline))))))
	(finish-line (or metrics (font-metrics port (style paragraph))))))
    (setf (words-starts words) (to-positions starts)
	  (words-ends words) (to-positions ends)
	  (words-lefts words) (to-positions lefts)
	  (words-rights words) (to-positions rights)
	  (words-breaks words) (to-positions breaks))
    (if (and (uniform-p ascents) (uniform-p depths))
	(setf (words-ascent words) (first ascents)
	      (words-depth words) (first depths))
	(setf (words-ascents words) (to-positions ascents)
	      (words-depths words) (to-positions depths)))
    words))

(defun paragraph-words (paragraph)
  (or (cached-arrangement paragraph)
      (setf (cached-arrangement paragraph) (measure-words paragraph))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Breaking lines.

;;; Call FUNCTION with each item that has something between the indices
;;; START and END, which are on the same line, the part of the item as two
;;; positions in it, and the distance from the left edge of the line.
(defun map-line-parts (function paragraph start end)
  (loop with pen = 0
	with port = (clim3-ext:client paragraph)
	for item across (items paragraph)
	for item-start = 0 then item-end
	for item-end = (+ item-start
			  (if (clim3:zone-p item) 1 (length (chars item))))
	until (>= item-start end)
	do (when (> item-end start)
	     (let ((from (max 0 (- start item-start)))
		   (to (- (min end item-end) item-start)))
	       (funcall function item from to pen)
	       (incf pen (if (clim3:zone-p item)
			     (values (item-dimensions item))
			     (clim3:text-width
			      port (style item)
			      (subseq (chars item) from to))))))))

;;; Return the left and the right edges of the characters from START to END
;;; as two vectors.  They are relative to where the first one starts.  If
;;; INK-P is true, then ink that sticks out is a part of a character.
(defun character-edges (paragraph start end ink-p)
  (let ((port (clim3-ext:client paragraph))
	(lefts (make-array (- end start) :element-type '(signed-byte 32)))
	(rights (make-array (- end start) :element-type '(signed-byte 32)))
	(i 0))
    (flet ((add (left right)
	     (setf (aref lefts i) left
		   (aref rights i) right)
	     (incf i)))
      (map-line-parts
       (lambda (item from to pen)
	 (if (clim3:zone-p item)
	     (add pen (+ pen (item-dimensions item)))
	     (loop with string = (subseq (chars item) from to)
		   with style = (style item)
		   with metrics = (font-metrics port style)
		   with positions = (clim3:text-positions port style string)
		   for char across string
		   for j from 1
		   for right = (+ pen (aref positions j))
		   do (destructuring-bind (width left-overhang right-overhang)
			  (character-metrics port style metrics char)
			(if ink-p
			    (add (- right width left-overhang)
				 (+ right right-overhang))
			    (add (- right width) right))))))
       paragraph start end))
    (values lefts rights)))

;;; Call FUNCTION with each line when there are WIDTH pixels for the
;;; characters.  The arguments are the indices of the first character and
;;; of the one after the last, the width, the width that the line would
;;; have with whatever comes next, or NIL if the line ends for another
;;; reason, and the first word and the one after the last one that have
;;; something on the line.
(defun map-lines (function paragraph width)
  (declare (optimize speed) (function function) (fixnum width))
  (let* ((words (paragraph-words paragraph))
	 (starts (words-starts words))
	 (ends (words-ends words))
	 (lefts (words-lefts words))
	 (rights (words-rights words))
	 (first 0))
    (declare (type positions starts ends lefts rights) (fixnum first))
    (loop for break of-type fixnum across (the positions (words-breaks words))
	  do (loop while (< first break)
		   do (let ((start (aref starts first))
			    (left (aref lefts first))
			    (low (1+ first))
			    (high break)
			    (rest-p t))
			(declare (fixnum start left low high))
			(when (and (> (- (aref rights first) left) width)
				   (> (- (aref ends first) start) 1))
			  (multiple-value-setq (rest-p start left)
			    (break-word function paragraph width first)))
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
				   (- (aref rights (1- low)) left)
				   (if (< low break)
				       (- (aref rights low) left)
				       nil)
				   first low))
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

;;; Call FUNCTION with each line that is filled by a part of WORD, which
;;; does not fit on a line.  Return true if there is something left of the
;;; word, and then also its index and its position.  A word can begin with
;;; spaces, and those after the end of a line are not shown.
(defun break-word (function paragraph width word)
  (let* ((words (paragraph-words paragraph))
	 (start (aref (words-starts words) word))
	 (left (aref (words-lefts words) word))
	 (count (- (aref (words-ends words) word) start))
	 (characters (characters-between paragraph start (+ start count)))
	 (from 0))
    (multiple-value-bind (lefts rights)
	(character-edges paragraph start (+ start count) t)
      (loop (let* ((line-left (aref lefts from))
		   (to (position-if (lambda (right)
				      (> (- right line-left) width))
				    rights :start (1+ from))))
	      (when (null to)
		(return))
	      (funcall function
		       (+ start from) (+ start to)
		       (- (aref rights (1- to)) line-left)
		       (- (aref rights to) line-left)
		       word (1+ word))
	      (setf from (position #\Space characters
				   :start to :test-not #'eql))
	      (when (null from)
		(return-from break-word (values nil start left)))))
      (values t (+ start from)
	      (+ left (- (aref lefts from) (aref lefts 0)))))))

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
	     (let ((metrics (font-metrics port (style item)))
		   (solid-p (find #\Space (chars item)
				  :start from :end to :test-not #'eql)))
	       (when (or blank-p solid-p)
		 (add (ascent metrics) (depth metrics)))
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

;;; Return the height of PARAGRAPH when it is WIDTH pixels wide.
(defun paragraph-height (paragraph width)
  (let ((words (paragraph-words paragraph)))
    (unless (and (<= (words-least-width words) width)
		 (< width (words-end-width words)))
      (let ((height 0)
	    (least most-negative-fixnum)
	    (end most-positive-fixnum))
	(declare (fixnum height least end))
	(map-lines (lambda (start line-end line-width next-width first-word
			    end-word)
		     (declare (fixnum start line-end line-width))
		     ;; One character is on a line even if it does not fit.
		     (when (> (- line-end start) 1)
		       (setf least (max least line-width)))
		     (unless (null next-width)
		       (setf end (min end (the fixnum next-width))))
		     (multiple-value-bind (ascent depth)
			 (line-dimensions paragraph start line-end
					  first-word end-word)
		       (declare (fixnum ascent depth))
		       (incf height (+ ascent depth))))
		   paragraph width)
	(setf (words-height words) height
	      (words-least-width words) least
	      (words-end-width words) end)))
    (words-height words)))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:paragraph))
  (let* ((words (paragraph-words zone))
	 (lefts (words-lefts words))
	 (rights (words-rights words))
	 (widest-word (loop for left across lefts
			    for right across rights
			    maximize (- right left)))
	 (widest-line (loop for first = 0 then break
			    for break across (words-breaks words)
			    maximize (- (aref rights (1- break))
					(aref lefts first)))))
    (setf (clim3-ext:hsprawl zone)
	  (clim3-sprawl:sprawl widest-word
			       (max widest-word
				    (min widest-line (preferred-width zone)))
			       nil))))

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
  start end
  ;; The position of the first character, and of the top.
  hpos vpos
  width ascent depth)

;;; Return the position of the ink of the line from START to END, relative
;;; to where its first character starts.  It is not positive.
(defun ink-start (paragraph start end)
  (if (= start end)
      0
      (aref (character-edges paragraph start (1+ start) t) 0)))

(defun paragraph-lines-for-width (paragraph width)
  (let ((vpos 0)
	(lines '()))
    (map-lines
     (lambda (start end line-width next-width first-word end-word)
       (declare (ignore next-width))
       (multiple-value-bind (ascent depth)
	   (line-dimensions paragraph start end first-word end-word)
	 (let ((space (max 0 (- width line-width))))
	   (push (make-paragraph-line
		  :start start :end end
		  :hpos (- (ecase (align paragraph)
			     (:left 0)
			     (:center (floor space 2))
			     (:right space))
			   (ink-start paragraph start end))
		  :vpos vpos
		  :width line-width :ascent ascent :depth depth)
		 lines))
	 (incf vpos (+ ascent depth))))
     paragraph width)
    (nreverse lines)))

(defun current-lines (paragraph)
  (paragraph-lines-for-width paragraph (clim3:width paragraph)))

;;; Return a list with one element for each line that PARAGRAPH has when it
;;; is WIDTH pixels wide.  An element is a list of the index of the first
;;; character and that of the one after the last.
(defun clim3-ext:paragraph-lines (paragraph width)
  (loop for line in (paragraph-lines-for-width paragraph width)
	collect (list (line-start line) (line-end line))))

(defmethod clim3-ext:baseline ((zone clim3:paragraph))
  (clim3-ext:ensure-hsprawl-valid zone)
  (line-ascent (first (paragraph-lines-for-width
		       zone (clim3-sprawl:size (clim3:hsprawl zone))))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:paragraph))
  (when (some #'clim3:zone-p (items zone))
    (loop for line in (current-lines zone)
	  do (map-line-parts
	      (lambda (item from to pen)
		(declare (ignore from to))
		(when (clim3:zone-p item)
		  (multiple-value-bind (width ascent depth)
		      (item-dimensions item)
		    (setf (clim3-ext:hpos item) (+ (line-hpos line) pen))
		    (setf (clim3-ext:vpos item)
			  (+ (line-vpos line) (- (line-ascent line) ascent)))
		    (clim3-ext:impose-size item width (+ ascent depth)))))
	      zone (line-start line) (line-end line)))))

(defmethod clim3-ext:paint ((zone clim3:paragraph))
  (loop for line in (current-lines zone)
	do (map-line-parts
	    (lambda (item from to pen)
	      (unless (clim3:zone-p item)
		(clim3:with-position
		    ((+ (line-hpos line) pen)
		     (+ (line-vpos line)
			(- (line-ascent line)
			   (clim3:text-style-ascent clim3:*port* (style item)))))
		  (clim3:paint-text (subseq (chars item) from to)
				    (style item) (color item)))))
	    zone (line-start line) (line-end line)))
  (call-next-method))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding characters.  PARAGRAPH must have been laid out.

;;; Return the horizontal position in PARAGRAPH of the place before the
;;; character with the index INDEX, the vertical position of the top of its
;;; line, and the height of that line.  A place between two lines is at the
;;; beginning of the second one, unless there are spaces after it that are
;;; not shown.
(defun clim3-ext:paragraph-index-position (paragraph index)
  (check-type index (integer 0))
  (unless (<= index (column paragraph))
    (error "There is no index ~d in ~s." index paragraph))
  (let* ((line (find index (current-lines paragraph)
		     :key #'line-start :test #'>= :from-end t))
	 (start (line-start line))
	 (offset (- (min index (line-end line)) start)))
    (values (+ (line-hpos line)
	       (if (zerop offset)
		   0
		   (aref (nth-value 1 (character-edges
				       paragraph start (+ start offset) nil))
			 (1- offset))))
	    (line-vpos line)
	    (+ (line-ascent line) (line-depth line)))))

;;; Return the index of the place between two characters that is nearest to
;;; a position in PARAGRAPH.
(defun clim3-ext:paragraph-index-at (paragraph hpos vpos)
  (let* ((lines (current-lines paragraph))
	 (line (or (find vpos lines :key #'line-vpos :test #'>= :from-end t)
		   (first lines)))
	 (start (line-start line))
	 (rights (nth-value 1 (character-edges
			       paragraph start (line-end line) nil)))
	 (hpos (- hpos (line-hpos line))))
    (+ start
       (or (loop for left = 0 then right
		 for right across rights
		 for offset from 0
		 when (< (* 2 hpos) (+ left right))
		   return offset)
	   (length rights)))))
