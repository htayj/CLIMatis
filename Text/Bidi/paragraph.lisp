(cl:in-package #:clim3-bidi)

;;; From here through I2, a position in TYPES is a position in one
;;; isolating run sequence.  INDICES translates it to a string index.

(defun resolve-weak (types sos)
  ;; W1-W3.  Remember AL before turning it into R.
  (loop with strong = sos and previous = sos
	for type across types for i from 0
	do (when (eq type :nsm)
	     (setf type (if (or (isolate-p previous) (eq previous :pdi))
			    :on previous)))
	   (setf previous type)
	   (case type
	     ((:l :r :al) (setf strong type))
	     (:en (when (eq strong :al) (setf type :an))))
	   (setf (aref types i) (if (eq type :al) :r type)))
  ;; W4
  (loop for i from 1 below (1- (length types))
	for before = (aref types (1- i))
	when (and (eq before (aref types (1+ i)))
		  (case (aref types i)
		    (:es (eq before :en))
		    (:cs (member before '(:en :an)))))
	  do (setf (aref types i) before))
  ;; W5
  (loop with i = 0 while (< i (length types))
	do (if (eq (aref types i) :et)
	       (let ((end (or (position :et types :start i :test-not #'eq)
			      (length types))))
		 (when (or (and (plusp i) (eq (aref types (1- i)) :en))
			   (and (< end (length types)) (eq (aref types end) :en)))
		   (fill types :en :start i :end end))
		 (setf i end))
	       (incf i)))
  ;; W6, W7
  (loop with strong = sos for type across types for i from 0
	do (case type
	     ((:es :et :cs) (setf (aref types i) :on))
	     ((:l :r) (setf strong type))
	     (:en (when (eq strong :l) (setf (aref types i) :l))))))

(defun canonical-bracket (char)
  (case (char-code char)
    (#x2329 (code-char #x3008))
    (#x232a (code-char #x3009))
    (otherwise char)))

;;; BD14-BD16.  BidiBrackets.txt defines the pairs by the Ps/Pe
;;; categories and the mirroring glyph.  Store them in opening order.
(defun bracket-pairs (string indices types)
  (let ((pairs nil) (stack '()))
    (loop for index across indices for type across types for i from 0
	  when (eq type :on)
	    do (let ((char (canonical-bracket (char string index))))
		 (case (clim3-characters:general-category char)
		   (:ps
		    (let ((mirror (clim3-characters:bidi-mirroring-glyph char)))
		      (when mirror
			(when (= (length stack) 63) (return))
			(push (cons mirror i) stack))))
		   (:pe
		    (let ((tail (member char stack :key #'car)))
		      (when tail
			(unless pairs
			  (setf pairs (make-array (length types) :initial-element nil)))
			(setf (aref pairs (cdar tail)) i
			      stack (rest tail))))))))
    pairs))

(defun strong-direction (type)
  (case type
    (:l :l)
    ((:r :en :an) :r)))

(defun bracket-direction (types start end embedding before)
  (loop with opposite-p = nil
	for i from (1+ start) below end
	for direction = (strong-direction (aref types i))
	when (eq direction embedding) return embedding
	when direction do (setf opposite-p t)
	finally (return (when opposite-p before))))

;;; N0.  A pair containing only strong characters of the opposite
;;; direction takes the preceding strong direction.  An earlier pair
;;; may have supplied it, so resolve pairs in order of opening bracket.
(defun resolve-brackets (string classes indices types embedding sos)
  (let ((pairs (bracket-pairs string indices types)))
    (when pairs
      (flet ((assign (position direction)
	       (setf (aref types position) direction)
	       (loop for i from (1+ position) below (length types)
		     while (eq (aref classes (aref indices i)) :nsm)
		     do (setf (aref types i) direction))))
	(loop with before = sos
	      for end across pairs for i from 0
	      do (when end
		   (let ((direction (bracket-direction types i end embedding before)))
		     (when direction
		       (assign i direction)
		       (assign end direction))))
		 (setf before (or (strong-direction (aref types i)) before)))))))

;;; N1, N2.  Resolve the gap before each strong type, including EOS.
(defun resolve-neutrals (types embedding sos eos)
  (loop with start = 0 and before = sos
	for i from 0 to (length types)
	for after = (if (= i (length types)) eos (strong-direction (aref types i)))
	when after
	  do (when (< start i)
	       (fill types (if (eq before after) before embedding) :start start :end i))
	     (setf start (1+ i) before after)))

(defun implicit-level (type level)
  (if (evenp level)
      (+ level (ecase type (:l 0) (:r 1) ((:en :an) 2)))
      (if (eq type :r) level (1+ level))))

(defun resolved-levels (string classes matches base)
  (multiple-value-bind (levels overrides) (explicit-levels classes matches base)
    (let ((result (make-array (length string) :initial-element nil)))
      (flet ((resolve (indices level sos eos)
	       (let ((types (map 'vector (lambda (i) (aref overrides i)) indices))
		     (embedding (direction level)))
		 (resolve-weak types sos)
		 (resolve-brackets string classes indices types embedding sos)
		 (resolve-neutrals types embedding sos eos)
		 (loop for type across types for index across indices
		       do (setf (aref result index) (implicit-level type level))))))
	(map-sequences #'resolve classes matches levels base))
      result)))

(defstruct (paragraph (:copier nil))
  length level classes levels)

(defun resolve-paragraph (string &key (direction :auto))
  "Resolve one paragraph through I2. DIRECTION is :AUTO, :LTR or :RTL.
A paragraph separator may occur only at the end. The result can be reused
across line breaks and does not retain STRING."
  (check-type string string)
  (check-type direction (member :auto :ltr :rtl))
  (let ((length (length string)))
    (if (and (not (eq direction :rtl)) (simple-ltr-p string))
	(make-paragraph :length length :level 0)
	(let* ((classes (map 'vector #'clim3-characters:bidi-class string))
	       (separator (position :b classes)))
	  (when (and separator (< separator (1- length)))
	    (error "A paragraph separator at ~D precedes the end of the string." separator))
	  (let* ((matches (matching-pdis classes))
		 (base (ecase direction
			 (:ltr 0) (:rtl 1)
			 (:auto (first-direction classes matches 0 length)))))
	    (make-paragraph :length length :level base :classes classes
			    :levels (resolved-levels string classes matches base)))))))
