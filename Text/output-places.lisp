(cl:in-package #:clim3-text)

;;; A place in a row counts items as PARAGRAPH-INDEX-AT does.  If it is
;;; inside an item, INDEX is the place before the item.  AFTER-P is for
;;; the newline that closes a row of a transcript, not for a soft break.
(defstruct (output-place (:constructor output-place
			      (row index &key inner after-p upstream-p trailing-p)))
  row index inner after-p upstream-p
  ;; A gap at a direction change has two positions even on one line.
  trailing-p
  ;; INSTALL-CHILDREN replaces the vector; appending to a row does not.
  (items (when (typep row 'row) (items row))))

;;; Return a string to copy for an indivisible zone.  A method may include
;;; newlines.  It is called at copy time and must have no side effects.
(defgeneric clim3-ext:zone-copy-text (zone))

(defparameter *no-copy-text* (string (code-char #xfffc)))

(defun join-texts (texts separator)
  (with-output-to-string (stream)
    (loop for (text . more) on (remove "" texts :test #'string=)
	  do (write-string text stream)
	     (unless (null more)
	       (write-char separator stream)))))

;;; Return the text that the user sees in ZONE, or an empty string.
(defun text-in-zone (zone)
  (let ((text (clim3-ext:zone-copy-text zone)))
    (if (string= text *no-copy-text*) "" text)))

(defun texts-of-children (zone)
  (let ((texts '()))
    (labels ((visit (child)
	       (if (typep child 'clim3-layout::node)
		   (clim3-ext:map-over-children #'visit child)
		   (push (text-in-zone child) texts))))
      (clim3-ext:map-over-children #'visit zone))
    (nreverse texts)))

;;; Return the text that the user sees in the children of ZONE.
(defgeneric text-of-children (zone))

(defmethod text-of-children (zone)
  (join-texts (texts-of-children zone) #\Space))

(defmethod text-of-children ((zone clim3:vbox))
  (join-texts (texts-of-children zone) #\Newline))

(defmethod text-of-children ((zone clim3:vtree))
  (join-texts (texts-of-children zone) #\Newline))

(defmethod text-of-children ((zone clim3:grid))
  (let ((children (clim3:children zone)))
    (join-texts
     (loop for row from 0 below (array-dimension children 0)
	   collect (join-texts
		    (loop for column from 0 below (array-dimension children 1)
			  collect (text-in-zone (aref children row column)))
		    #\Space))
     #\Newline)))

(defmethod clim3-ext:zone-copy-text (zone)
  (let* ((content (clim3-ext:output-content zone))
	 (text (if (null content)
		   (text-of-children zone)
		   (string-right-trim '(#\Newline) (output-string content)))))
    (if (string= text "") *no-copy-text* text)))

(defmethod clim3-ext:zone-copy-text ((zone text))
  (coerce (chars zone) 'string))

;;; Only zones that show output in reading order let us look inside.  Return
;;; the row or the transcript in ZONE that has its text, or NIL.  It can be at
;;; any depth in ZONE.
(defgeneric clim3-ext:output-content (zone))

(defmethod clim3-ext:output-content (zone)
  (declare (ignore zone))
  nil)

(defmethod clim3-ext:output-content ((zone row)) zone)
(defmethod clim3-ext:output-content ((zone clim3:transcript)) zone)

(defmethod clim3-ext:output-content ((zone rendition-wrap))
  (clim3-ext:output-content (clim3:child zone)))

(defmethod clim3-ext:output-content ((zone indented))
  (clim3-ext:output-content (clim3:child zone)))

;;; Lay out the path even if ITEM is out of view, and return the position
;;; of CONTENT and the size of one of its units in ITEM.
(defun content-position (item content)
  (let ((path '()))
    (loop for zone = content then (clim3-ext:parent zone)
	  until (eq zone item) do (push zone path))
    (loop with scale = 1
	  for child in path for parent = (clim3-ext:parent child)
	  do (clim3-ext:with-scale-of (parent)
	       (clim3-ext:impose-child-layouts parent))
	     (setf scale (* scale (clim3-ext:child-scale parent)))
	  sum (* scale (clim3:hpos child)) into x
	  sum (* scale (clim3:vpos child)) into y
	  finally (return (values x y scale)))))

(defun block-item (zone)
  (if (typep zone 'indented) (clim3:child zone) zone))

(defun row-end-index (row)
  (if (typep row 'row)
      (reduce #'+ (text-items row) :key #'item-length :initial-value 0)
      1))

(defun closed-output-row-p (output row)
  (and (typep output 'clim3:transcript) (not (eq row (open-line output)))))

(defun output-start (output)
  (if (typep output 'clim3:transcript)
      (unless (zerop (clim3:zone-count output))
	(output-place (clim3:find-zone output 0) 0))
      (output-place output 0)))

(defun output-end (output)
  (let ((row (if (typep output 'clim3:transcript)
		 (unless (zerop (clim3:zone-count output))
		   (clim3:find-zone output (1- (clim3:zone-count output))))
		 output)))
    (when row
      (output-place row (row-end-index row)
		    :after-p (closed-output-row-p output row)))))

(defun output-rank (output row)
  (if (eq output row)
      0
      (let ((rank (clim3:zone-index row)))
	(unless (and (< rank (clim3:zone-count output))
		     (eq row (clim3:find-zone output rank)))
	  (error "~s is no longer in ~s." row output))
	rank)))

(defun output-item-at (row index)
  (if (typep row 'row)
      (loop with offset = 0 for item across (text-items row)
	    when (and (= offset index) (clim3:zone-p item)) return item
	    do (incf offset (item-length item)))
      (block-item row)))

(defun output-place-current-p (output place)
  (let ((row (output-place-row place))
	(inner (output-place-inner place)))
    (and (if (typep output 'clim3:transcript)
	     (let ((leaf (clim3-ext:parent row)))
	       (and (typep leaf '2-3-tree:leaf)
		    (clim3-layout::contains-node-p output leaf)
		    (eq row (clim3:find-zone output (clim3:zone-index row)))))
	     (eq row output))
	 (or (not (typep row 'row)) (eq (items row) (output-place-items place)))
	 (or (not (output-place-after-p place)) (closed-output-row-p output row))
	 (or (null inner)
	     (let ((content (clim3-ext:output-content (output-item-at row (output-place-index place)))))
	       (and content (output-place-current-p content inner)))))))

;;; Return PLACE unchanged unless it is in OLD at some depth.  When OLD
;;; is trimmed, the closest surviving gap is at the start of NEXT.
(defun place-after-trim (place old next)
  (cond ((null place) nil)
	((eq old (output-place-row place)) (output-place next 0))
	(t (let* ((inner (output-place-inner place))
		  (new (place-after-trim inner old next)))
	     (if (eq inner new)
		 place
		 (let ((copy (copy-output-place place)))
		   (setf (output-place-inner copy) new)
		   copy))))))

(defun output-place< (a b)
  (let ((row-a (output-place-row a)) (row-b (output-place-row b))
	(i (output-place-index a)) (j (output-place-index b)))
    (cond ((not (eq row-a row-b))
	   (< (clim3:zone-index row-a) (clim3:zone-index row-b)))
	  ((/= i j) (< i j))
	  ((output-place-after-p a) nil)
	  ((output-place-after-p b) t)
	  ((null (output-place-inner b)) nil)
	  ((null (output-place-inner a)) t)
	  (t (output-place< (output-place-inner a) (output-place-inner b))))))

;;; Visit only the branches that meet [START,END).
(defun map-output-rows (function output start end)
  (labels ((visit (node base)
	     (when (and (< base end) (< start (+ base (2-3-tree:size node))))
	       (if (typep node '2-3-tree:leaf)
		   (funcall function (2-3-tree:item node) base)
		   (clim3-ext:map-over-children
		    (lambda (child)
		      (visit child base)
		      (incf base (2-3-tree:size child)))
		    node)))))
    (when (< start end)
      (if (typep output 'clim3:transcript)
	  (visit (2-3-tree:root output) 0)
	  (funcall function output 0)))))

;;; FUNCTION gets a string, two indices into it, and a function mapping
;;; an index to a place.  An atomic label occupies just one place interval.
(defun map-output-slice (function output start end &key (labels-p t) fence)
  (when (and start end)
    (when (output-place< end start) (rotatef start end))
    (labels
	((walk (output start end wrap)
	   (let ((first (output-rank output (output-place-row start)))
		 (last (output-rank output (output-place-row end))))
	     (map-output-rows
	      (lambda (row rank)
		(unless (and (= rank first) (output-place-after-p start))
		  (let ((left (if (= rank first) start (output-place row 0)))
			(right (if (= rank last) end
				   (output-place row (row-end-index row) :after-p t))))
		    (parts row left right wrap)
		    (when (and (output-place-after-p right)
			       (closed-output-row-p output row))
		      (funcall function (string #\Newline) 0 1
			       (lambda (i)
				 (funcall wrap (output-place
						row (output-place-index right)
						:after-p (plusp i)))) nil)))))
	      output first (1+ last))))
	 (parts (row left right wrap)
	   (let ((lo (output-place-index left)) (hi (output-place-index right))
		 (index 0))
	     (flet ((part (item)
		      (let* ((size (item-length item)) (next (+ index size))
			     (a (and (= index lo) (output-place-inner left)))
			     (b (and (= index hi) (output-place-inner right))))
			(when (and fence (not (typep item 'run))) (funcall fence))
			(when (and (< lo next) (or (< index hi) b) (plusp size))
			  (if (typep item 'run)
			      (funcall function (chars item) (max 0 (- lo index))
				       (min size (- hi index))
				       (lambda (i)
					 (funcall wrap (output-place row (+ index i))))
				       nil)
			      (let ((content (clim3-ext:output-content item)))
				(if content
				    (let ((from (or a (output-start content)))
					  (to (or b (output-end content))))
				      (when (and from to)
					(walk content from to
					      (lambda (inner)
						(funcall wrap (output-place row index
								    :inner inner))))))
				    (let ((text (if labels-p
						    (clim3-ext:zone-copy-text item)
						    *no-copy-text*)))
				      (funcall function text 0 (length text)
					       (lambda (i)
						 (funcall wrap (output-place row
							 (if (zerop i) index next)))) t))))))
			(when (and fence (clim3:zone-p item)) (funcall fence))
			(setf index next))))
	       (if (typep row 'row)
		   (loop for item across (text-items row) while (<= index hi)
			 do (part item))
		   (part (block-item row)))))))
      (walk output start end #'identity))))

(defun output-string (output &optional (start (output-start output))
				      (end (output-end output)) limit)
  (with-output-to-string (stream)
    (map-output-slice
     (lambda (string from to place atomic-p)
       (declare (ignore place atomic-p))
       (when (and limit (minusp (decf limit (- to from))))
	 (return-from output-string (values nil :too-large)))
       (write-string string stream :start from :end to))
     output start end)))
