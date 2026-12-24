(cl:in-package #:clim3-text)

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
;;;
;;; The sizes and the positions of words and lines are in pixels, so that
;;; nothing is rounded before the end when the paragraph is scaled.  What
;;; other zones and client code see is in units.

(defclass clim3:paragraph (row)
  ((%align :initarg :align :initform :left :reader align)
   ;; The color of the text of a stream that writes to the paragraph.
   (%color :initarg :color :initform *default-color* :reader color)
   ;; The paragraph prefers to be this wide if its lines are longer.
   (%preferred-width :initarg :preferred-width :initform 400
		     :reader preferred-width)
   ;; The number of additional units below each line.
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
;;; paragraph were a single line.  A word extends to where its ink does if
;;; that sticks out, so that the ink of a line fits as well.  The spaces at the beginning of the
;;; paragraph and after a newline belong to the word that follows.  Other
;;; spaces are between words.  When there is nothing between two newlines,
;;; there is a word without any characters.

(deftype positions () '(simple-array (signed-byte 32) (*)))

(defstruct (words (:copier nil) (:constructor make-words ()))
  ;; The index of the first character and of the one after the last.
  (starts nil :type (or null positions))
  (ends nil :type (or null positions))
  ;; Where the first character starts, and the extent with all ink.
  (origins nil :type (or null positions))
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

(defun pixels-above (units)
  (values (ceiling (* units clim3-ext:*scale*))))

(defun units-above (pixels)
  (values (ceiling pixels clim3-ext:*scale*)))

;;; Return the width, the ascent and the depth of ZONE in units.
(defun item-size (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:ensure-vsprawl-valid zone)
  (multiple-value-bind (width height) (clim3:natural-size zone)
    (let ((baseline (clim3-ext:baseline zone)))
      (values width baseline (- height baseline)))))

;;; Return the number of pixels that a zone needs that is SIZE units large.
;;; The position of a zone is an integer in units, so it can not start at
;;; every pixel when a unit is not one pixel.
(defun pixels-for-zone (size)
  (pixels-above (if (= clim3-ext:*scale* 1) size (1+ size))))

;;; Return the same in pixels.
(defun item-dimensions (zone)
  (multiple-value-bind (width ascent depth) (item-size zone)
    (values (pixels-for-zone width)
	    (pixels-for-zone ascent)
	    (pixels-above depth))))

(defun measure-words (paragraph)
  (let ((port (clim3-ext:client paragraph))
	(words (make-words))
	(starts '()) (ends '()) (origins '()) (lefts '()) (rights '())
	(ascents '()) (depths '()) (breaks '())
	(count 0) (index 0) (pen 0)
	;; The word that is not finished yet, if START is not NIL.  It is
	;; blank as long as it only has spaces.
	(start nil) (origin 0) (left 0) (right 0) (ascent 0) (depth 0) (blank-p nil)
	(line-start-p t))
    (declare (fixnum count index pen origin left right ascent depth))
    (labels ((begin-word (position)
	       (setf start index
		     origin position left position right position
		     ascent 0 depth 0 line-start-p nil))
	     (extend-word (new-right new-ascent new-depth)
	       (setf right (max right new-right)
		     ascent (max ascent new-ascent)
		     depth (max depth new-depth)))
	     (finish-word ()
	       (push start starts) (push index ends)
	       (push origin origins) (push left lefts) (push right rights)
	       (push ascent ascents) (push depth depths)
	       (incf count)
	       (setf start nil))
	     (finish-line (metrics)
	       (when line-start-p
		 (begin-word pen)
		 (extend-word pen (clim3-fonts:metrics-ascent metrics) (clim3-fonts:metrics-depth metrics)))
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
		 (extend-word pen (clim3-fonts:metrics-ascent metrics) (clim3-fonts:metrics-depth metrics))))
	     (add-word (word lead metrics)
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
			      (clim3-fonts:metrics-ascent metrics) (clim3-fonts:metrics-depth metrics))))
	     ;; Add the characters of STRING from START to END, none of
	     ;; which is a newline.
	     (add-chars (string start end metrics)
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
				  length metrics))
				(t
				 (setf word (clim3-fonts:word-metrics
					     metrics (subseq string start next)))
				 (add-word word
					   (if after-space-p
					       (clim3-fonts:word-lead word)
					       0)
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
		       (setf metrics (clim3-fonts:font-metrics port (style item)))
		       (loop with start = 0
			     for newline = (position #\Newline string
						     :start start)
			     do (add-chars string start
					   (or newline (length string))
					   metrics)
			     until (null newline)
			     do (finish-line metrics)
				(incf index)
				(setf start (1+ newline))))))
	(finish-line (or metrics (clim3-fonts:font-metrics port (style paragraph))))))
    (setf (words-starts words) (to-positions starts)
	  (words-ends words) (to-positions ends)
	  (words-origins words) (to-positions origins)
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
			     (clim3-fonts:text-width
			      (clim3-ext:text-style-font port (style item))
			      (subseq (chars item) from to))))))))

;;; Return the left and the right edges of the characters from START to END
;;; as two vectors.  They are relative to where the first one starts.  If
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
	     (add pen pen (+ pen (item-dimensions item)))
	     (loop with string = (subseq (chars item) from to)
		   with style = (style item)
		   with metrics = (clim3-fonts:font-metrics port style)
		   with positions = (clim3-fonts:text-positions
					    (clim3-ext:text-style-font port style)
					    string)
		   for char across string
		   for j from 1
		   for right = (+ pen (aref positions j))
		   do (destructuring-bind (width left-overhang right-overhang)
			  (clim3-fonts:character-metrics metrics char)
			(let ((origin (- right width)))
			  (if ink-p
			      (add origin
				   (- origin left-overhang)
				   (+ right right-overhang))
			      (add origin origin right)))))))
       paragraph start end))
    (values lefts rights origins)))

;;; Call FUNCTION with each line when there are WIDTH pixels for the
;;; characters.  The arguments are the indices of the first character and
;;; of the one after the last, the width, the width that the line would
;;; have with whatever comes next, or NIL if the line ends for another
;;; reason, the first word and the one after the last one that have
;;; something on the line, and the position of the left edge of the line
;;; relative to where its first character starts, which is not positive.
(defun map-lines (function paragraph width)
  (declare (optimize speed) (function function) (fixnum width))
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
			(when (and (> (- right left) width)
				   (> (- (aref ends first) start) 1))
			  (multiple-value-setq (rest-p start left right origin)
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
	(character-edges paragraph start (+ start count) t)
      (loop
	(let ((left (aref lefts from))
	      (right (aref rights from))
	      (origin (aref origins from))
	      (to (1+ from)))
	  (loop while (< to count)
		do (let ((new-left (min left (aref lefts to)))
			 (new-right (max right (aref rights to))))
		     (when (> (- new-right new-left) width)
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
	     (let ((metrics (clim3-fonts:font-metrics port (style item)))
		   (solid-p (find #\Space (chars item)
				  :start from :end to :test-not #'eql)))
	       (when (or blank-p solid-p)
		 (add (clim3-fonts:metrics-ascent metrics) (clim3-fonts:metrics-depth metrics)))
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
    (values ascent (+ depth (pixels-above (line-spacing paragraph))))))

;;; Return the number of pixels for the characters of a line when a
;;; paragraph is WIDTH units wide.
(defun line-width-limit (width)
  (values (floor (* width clim3-ext:*scale*))))

;;; Return the height of PARAGRAPH in pixels when there are WIDTH pixels for
;;; the characters.
(defun paragraph-height (paragraph width)
  (let ((words (paragraph-words paragraph)))
    (unless (and (<= (words-least-width words) width)
		 (< width (words-end-width words)))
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
	  (let ((widest-word (units-above widest-word))
		(widest-line (units-above widest-line)))
	    (clim3-sprawl:sprawl widest-word
				 (max widest-word
				      (min widest-line (preferred-width zone)))
				 nil)))))

(defmethod clim3-ext:compute-height-depends-on-width-p
    ((zone clim3:paragraph))
  t)

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:paragraph) width)
  (let ((height (units-above
		 (paragraph-height zone (line-width-limit width)))))
    (clim3-sprawl:sprawl height height nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The place of each line.

(defstruct (paragraph-line (:copier nil) (:conc-name line-))
  start end
  ;; The position of the first character, and of the top.
  hpos vpos
  width ascent depth)

;;; WIDTH is in units.
(defun paragraph-lines-for-width (paragraph width)
  (let ((vpos 0)
	(width (line-width-limit width))
	(lines '()))
    (map-lines
     (lambda (start end line-width next-width first-word end-word ink-left)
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
			   ink-left)
		  :vpos vpos
		  :width line-width :ascent ascent :depth depth)
		 lines))
	 (incf vpos (+ ascent depth))))
     paragraph width)
    (nreverse lines)))

(defun current-lines (paragraph)
  (paragraph-lines-for-width paragraph (clim3:width paragraph)))

;;; Call FUNCTION with the vertical positions of the top and of the bottom
;;; of each line, which need not be integers when PARAGRAPH is scaled.
;;; PARAGRAPH must have a size.
(defun map-over-lines (function paragraph)
  (clim3-ext:with-scale-of (paragraph)
    (loop for line in (current-lines paragraph)
	  do (funcall function
		      (/ (line-vpos line) clim3-ext:*scale*)
		      (/ (+ (line-vpos line) (line-ascent line)
			    (line-depth line))
			 clim3-ext:*scale*)))))

;;; Return a list with one element for each line that PARAGRAPH has when it
;;; is WIDTH units wide.  An element is a list of the index of the first
;;; character and that of the one after the last.
(defun clim3-ext:paragraph-lines (paragraph width)
  (clim3-ext:with-scale-of (paragraph)
    (loop for line in (paragraph-lines-for-width paragraph width)
	  collect (list (line-start line) (line-end line)))))

(defmethod clim3-ext:baseline ((zone clim3:paragraph))
  (clim3-ext:ensure-hsprawl-valid zone)
  (units-above
   (line-ascent (first (paragraph-lines-for-width
			zone (clim3-sprawl:size (clim3:hsprawl zone)))))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:paragraph))
  (when (some #'clim3:zone-p (items zone))
    (loop for line in (current-lines zone)
	  do (map-line-parts
	      (lambda (item from to pen)
		(declare (ignore from to))
		(when (clim3:zone-p item)
		  (multiple-value-bind (width ascent depth)
		      (item-size item)
		    (setf (clim3-ext:hpos item)
			  (units-above (+ (line-hpos line) pen)))
		    (setf (clim3-ext:vpos item)
			  (- (values (floor (+ (line-vpos line)
					       (line-ascent line))
					    clim3-ext:*scale*))
			     ascent))
		    (clim3-ext:impose-size item width (+ ascent depth)))))
	      zone (line-start line) (line-end line)))))

(defmethod clim3-ext:paint ((zone clim3:paragraph))
  (loop for line in (current-lines zone)
	do (map-line-parts
	    (lambda (item from to pen)
	      (unless (clim3:zone-p item)
		(clim3:with-position
		    ((/ (+ (line-hpos line) pen) clim3-ext:*scale*)
		     (- (/ (+ (line-vpos line) (line-ascent line))
			   clim3-ext:*scale*)
			(clim3:text-style-ascent clim3:*port* (style item))))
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
  (clim3-ext:with-scale-of (paragraph)
    (index-position paragraph index)))

(defun index-position (paragraph index)
  (let* ((line (find index (current-lines paragraph)
		     :key #'line-start :test #'>= :from-end t))
	 (start (line-start line))
	 (offset (- (min index (line-end line)) start)))
    (let ((hpos (+ (line-hpos line)
		   (if (zerop offset)
		       0
		       (aref (nth-value 1 (character-edges
					   paragraph start (+ start offset)
					   nil))
			     (1- offset)))))
	  (top (values (floor (line-vpos line) clim3-ext:*scale*)))
	  (bottom (units-above (+ (line-vpos line) (line-ascent line)
				  (line-depth line)))))
      (values (values (floor hpos clim3-ext:*scale*)) top (- bottom top)))))

;;; Return the index of the place between two characters that is nearest to
;;; the unit at a position in PARAGRAPH.
(defun clim3-ext:paragraph-index-at (paragraph hpos vpos)
  (clim3-ext:with-scale-of (paragraph)
    (index-at paragraph
	      (* hpos clim3-ext:*scale*)
	      ;; The center of the unit, unless it is a pixel.
	      (if (= clim3-ext:*scale* 1)
		  vpos
		  (* (+ vpos 1/2) clim3-ext:*scale*)))))

;;; The position is in pixels.
(defun index-at (paragraph hpos vpos)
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
