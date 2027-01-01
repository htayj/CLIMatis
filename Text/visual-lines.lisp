(cl:in-package #:clim3-text)

;;; A field is a hard paragraph or the part between two tab stops.  The
;;; items stay in logical order.  A field may span many wrapped lines.
(defstruct bidi-field start string paragraph)
(defstruct bidi-source items fields)

(defun resolve-contents (paragraph direction)
  (let* ((items (text-items paragraph))
	 (length (reduce #'+ items :key #'item-length :initial-value 0))
	 (string (make-string length :initial-element (code-char #xfffc)))
	 (owners (make-array length)) (fields (make-array length))
	 (start 0) (i 0))
    (flet ((finish-field ()
	     (map-hard-paragraphs
	      (lambda (offset part resolved)
		(fill fields (make-bidi-field :start offset :string part :paragraph resolved)
		      :start offset :end (+ offset (length part))))
	      string direction start i)
	     (setf start i)))
      (loop for item across items for next = (+ i (item-length item))
	    do (cond ((integerp item) (finish-field))
		     ((typep item 'run) (replace string (chars item) :start1 i)))
	       (fill owners item :start i :end next)
	       (setf i next))
      (finish-field))
    (make-bidi-source :items owners :fields fields)))

;;; One entry per displayed character, with the index and direction of
;;; the original.  L1/L2 are applied only after the logical line break.
(defun characters-in-order (source start end)
  (let* ((count (- end start))
	 (string (make-array count :element-type 'character :fill-pointer 0))
	 (indices (make-array count :fill-pointer 0))
	 (odd (make-array count :element-type 'bit :fill-pointer 0)))
    (loop with i = start while (< i end)
	  do (let* ((field (aref (bidi-source-fields source) i))
		    (offset (bidi-field-start field))
		    (text (bidi-field-string field))
		    (next (min end (+ offset (length text))))
		    (line (clim3-bidi:resolve-line (bidi-field-paragraph field)
						   :start (- i offset) :end (- next offset))))
	       (map-displayed-characters
		(lambda (index char level)
		  (vector-push char string)
		  (vector-push (+ index offset) indices)
		  (vector-push (mod level 2) odd))
		text line)
	       (setf i next)))
    (values string indices odd)))

;;; A cell is a base with its accents or an embedded zone.  Its horizontal
;;; edges are in pixels relative to LINE-HPOS.  The inverse table has NIL
;;; for format controls, which have no ink and no place of their own.
(defstruct visual-cell start end left right odd-p object)
(defstruct visual-layout parts cells inverse rtl-p)

(defun collect-visual-cells (start end owners string indices odd origins rights shifts)
  (let ((cells (make-array (length string) :fill-pointer 0))
	(inverse (make-array (- end start) :initial-element nil))
	(previous nil))
    (loop for index across indices for char across string for i from 0
	  for owner = (aref owners index)
	  for shift = (if shifts (aref shifts i) 0)
	  for right = (- (aref rights i) shift)
	  do (cond ((and previous (not (visual-cell-object previous))
			 (= index (visual-cell-end previous))
			 (clim3-characters:combining-p char))
		    (setf (visual-cell-end previous) (1+ index)
			  (visual-cell-right previous) right))
		   (t
		    (setf previous
			  (make-visual-cell :start index :end (1+ index)
					    :left (- (aref origins i) shift) :right right
					    :odd-p (= 1 (bit odd i))
					    :object (when (clim3:zone-p owner) owner)))
		    (vector-push previous cells)))
	     (setf (aref inverse (- index start)) previous))
    (values cells inverse)))

;;; Reuse the stop calculation of MAP-LINE-PARTS.  The gap stays before
;;; the field, independent of which character is now first in it.
(defun field-gaps (paragraph start end)
  (when (words-stop-widths (paragraph-words paragraph))
    (let ((gaps (make-array (- end start) :initial-element 0)) (i 0) (right 0))
      (map-line-parts
       (lambda (item from to pen)
	 (setf (aref gaps i) (- pen right)
	       right (+ pen (part-pixels paragraph item from to)))
	 (incf i (- to from)))
       paragraph start end)
      gaps)))

(defun shifted-visual-parts (parts origins shifts)
  (let ((result '()))
    (loop for (item first end pen) in parts
	  do (if (null shifts)
		 (push (list item 0 (- end first) pen) result)
		 (loop with i = first while (< i end)
		       do (let* ((shift (aref shifts i))
				 (next (or (position shift shifts :test-not #'=
						    :start i :end end) end)))
			    (push (list item (- i first) (- next first)
					(- (aref origins i) shift)) result)
			    (setf i next)))))
    (nreverse result)))

;;; Measure the actual strings to paint, in their new order, including
;;; their kerning and overhangs.  The usual logical breaker still decides
;;; which characters go on this line at every scale.
(defun arrange-visual-line (paragraph source start end limit)
  (multiple-value-bind (string indices odd) (characters-in-order source start end)
    (let* ((count (length string))
	   (owners (bidi-source-items source)) (fields (bidi-source-fields source))
	   (gaps (field-gaps paragraph start end))
	   (origins (make-array count)) (rights (make-array count))
	   (parts '()) (pen 0) (left 0) (right 0) (i 0) (previous nil))
      (flet ((add (origin next overhang trailing)
	       (setf (aref origins i) pen (aref rights i) next
		     left (min left (- origin overhang))
		     right (max right (+ next trailing)) pen next)
	       (incf i)))
	(loop while (< i count)
	      do (let* ((index (aref indices i)) (field (aref fields index))
			(owner (aref owners index))
			(next (loop for j from (1+ i) below count
				    while (and (eq owner (aref owners (aref indices j)))
					       (eq field (aref fields (aref indices j))))
				    finally (return j))))
		   (when (and gaps (not (eq field previous)))
		     (incf pen (aref gaps (max 0 (- (bidi-field-start field) start)))))
		   (setf previous field)
		   (if (clim3:zone-p owner)
		       (progn
			 (push (list owner i next pen) parts)
			 (add pen (+ pen (item-pixels owner)) 0 0))
		       (let ((run (make-instance 'run :chars (subseq string i next)
						       :layers (layers owner) :outside (outside owner)
                                                       :value (run-value owner))))
			 (push (list run i next pen) parts)
			 (map-over-characters #'add (clim3-ext:client paragraph) run 0 (- next i) pen))))))
      (let* ((width (- right left))
	     (shifts (when (and (> width limit) (> count 1))
		       (character-shifts string count (- width limit) origins rights))))
	(multiple-value-bind (cells inverse)
	    (collect-visual-cells start end owners string indices odd origins rights shifts)
	  (values (if shifts limit width) left nil
		  (make-visual-layout
		   :cells cells :inverse inverse
		   :rtl-p (and (< start end)
			       (oddp (clim3-bidi:paragraph-level
				      (bidi-field-paragraph (aref fields (1- end))))))
		   :parts (shifted-visual-parts (nreverse parts) origins shifts))))))))

(defun map-visual-parts (function line)
  (loop for (item from to pen) in (visual-layout-parts (line-visual line))
	do (funcall function item from to (+ (line-hpos line) pen))))

;;; Group adjacent cells by owner, for both inline text and selection.
;;; A partial selection of a child interrupts the surrounding band.
(defun map-cell-bands (line owner-of band &optional partial)
  (let ((owner nil) (left nil) (right nil))
    (flet ((flush ()
	     (when owner (funcall band owner left right) (setf owner nil))))
      (loop for cell across (visual-layout-cells (line-visual line))
	    do (multiple-value-bind (next from to) (funcall owner-of cell)
		 (when (or (not (eq owner next))
			   (and owner (> (visual-cell-left cell) right)))
		   (flush))
		 (cond (next
			(unless owner (setf owner next left (visual-cell-left cell)))
			(setf right (visual-cell-right cell)))
		       ((or from to) (funcall partial (visual-cell-object cell) from to)))))
      (flush))))

(defun visual-gap (line index trailing-p)
  (let* ((inverse (visual-layout-inverse (line-visual line)))
	 (offset (min (length inverse) (max 0 (- index (line-start line)))))
	 (before (position-if #'identity inverse :from-end t :end offset))
	 (after (position-if #'identity inverse :start offset)))
    (cond ((and before (or trailing-p (not after)))
	   (let ((cell (aref inverse before)))
	     (if (visual-cell-odd-p cell) (visual-cell-left cell) (visual-cell-right cell))))
	  (after
	   (let ((cell (aref inverse after)))
	     (if (visual-cell-odd-p cell) (visual-cell-right cell) (visual-cell-left cell))))
	  (t 0))))

;;; Return a logical gap, which edge, and the cell actually under X.
(defun visual-hit (line x)
  (let* ((cells (visual-layout-cells (line-visual line)))
	 (count (length cells)))
    (if (zerop count)
	(values (line-start line) nil nil)
	(let* ((i (or (position-if (lambda (cell) (< x (visual-cell-right cell))) cells)
		      (1- count)))
	       (cell (aref cells i))
	       (left (visual-cell-left cell)) (right (visual-cell-right cell))
	       (trailing-p (if (visual-cell-odd-p cell) (< (* 2 x) (+ left right))
			       (>= (* 2 x) (+ left right)))))
	  (values (if trailing-p (visual-cell-end cell) (visual-cell-start cell))
		  trailing-p (when (and (<= left x) (< x right)) cell))))))
