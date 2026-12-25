(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Subsets of TrueType fonts.
;;;
;;; A subset has the glyphs that are used, and those that they are composed
;;; of.  All others are empty, so each glyph keeps its index.  The tables that
;;; a reader of the document does not need are left out, because the document
;;; says what the characters and the widths are.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

;;; Return the unsigned integer of SIZE octets at INDEX.
(defun octets-integer (octets index size)
  (loop with value = 0
	for i from index below (+ index size)
	do (setf value (logior (ash value 8) (aref octets i)))
	finally (return value)))

(defun (setf octets-integer) (value octets index size)
  (loop for i from (+ index size -1) downto index
	for rest = value then (ash rest -8)
	do (setf (aref octets i) (logand rest 255)))
  value)

(defun signed-word (octets index)
  (let ((value (octets-integer octets index 2)))
    (if (logbitp 15 value) (- value 65536) value)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Reading a font file.

;;; A file can be a collection of fonts.  Return where the font with the
;;; number NUMBER starts.
(defun font-start (octets number)
  (if (= (octets-integer octets 0 4) #x74746366)
      (octets-integer octets (+ 12 (* 4 number)) 4)
      0))

;;; Return a list with an element (TAG . CONTENTS) for each of the tables with
;;; the names TAGS that the font has.
(defun read-tables (octets start tags)
  (loop repeat (octets-integer octets (+ start 4) 2)
	for entry from (+ start 12) by 16
	for tag = (map 'string #'code-char (subseq octets entry (+ entry 4)))
	when (member tag tags :test #'string=)
	  collect (let ((offset (octets-integer octets (+ entry 8) 4)))
		    (cons tag
			  (subseq octets offset
				  (+ offset (octets-integer
					     octets (+ entry 12) 4)))))))

(defun table (tables tag)
  (or (cdr (assoc tag tables :test #'string=))
      (error "The font does not have a table ~s." tag)))

;;; Return a vector of the positions in the table glyf where the glyphs
;;; start, and of the end of the last one.
(defun glyph-offsets (tables)
  (let ((loca (table tables "loca"))
	(count (1+ (octets-integer (table tables "maxp") 4 2)))
	(long-p (= 1 (octets-integer (table tables "head") 50 2))))
    (coerce (loop for i below count
		  collect (if long-p
			      (octets-integer loca (* 4 i) 4)
			      (* 2 (octets-integer loca (* 2 i) 2))))
	    'vector)))

;;; Return the indices of the glyphs that the glyph at START in GLYF is
;;; composed of, or NIL if it consists of contours.
(defun component-indices (glyf start end)
  (if (or (= start end) (not (minusp (signed-word glyf start))))
      '()
      (loop with position = (+ start 10)
	    for flags = (octets-integer glyf position 2)
	    collect (octets-integer glyf (+ position 2) 2)
	    do (incf position
		     (+ 4
			(if (logbitp 0 flags) 4 2)
			(cond ((logbitp 3 flags) 2)
			      ((logbitp 6 flags) 4)
			      ((logbitp 7 flags) 8)
			      (t 0))))
	    while (logbitp 5 flags))))

;;; Return a bit vector of the glyphs that are necessary for INDICES.  The
;;; first glyph is the one for characters that are missing, and a font must
;;; have it.
(defun necessary-glyphs (glyf offsets indices)
  (let ((necessary (make-array (1- (length offsets))
			       :element-type 'bit :initial-element 0))
	(rest (cons 0 (copy-list indices))))
    (loop until (null rest)
	  do (let ((index (pop rest)))
	       (when (and (< index (length necessary))
			  (zerop (bit necessary index)))
		 (setf (bit necessary index) 1)
		 (setf rest (append (component-indices
				     glyf (aref offsets index)
				     (aref offsets (1+ index)))
				    rest)))))
    necessary))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Writing a font file.

(defun aligned (size)
  (* 4 (ceiling size 4)))

;;; Return the tables glyf and loca with only the glyphs in NECESSARY.
(defun subset-glyphs (glyf offsets necessary)
  (let* ((count (length necessary))
	 (sizes (map 'vector (lambda (bit start end)
			       (if (zerop bit) 0 (- end start)))
		     necessary offsets (subseq offsets 1)))
	 (new-glyf (make-octets (reduce #'+ sizes :key #'aligned)))
	 (new-loca (make-octets (* 4 (1+ count))))
	 (position 0))
    (dotimes (index count)
      (setf (octets-integer new-loca (* 4 index) 4) position)
      (replace new-glyf glyf
	       :start1 position :start2 (aref offsets index)
	       :end2 (+ (aref offsets index) (aref sizes index)))
      (incf position (aligned (aref sizes index))))
    (setf (octets-integer new-loca (* 4 count) 4) position)
    (values new-glyf new-loca)))

;;; Return a copy of the table hmtx in which the glyphs that are not NECESSARY
;;; have no width, so that it can be compressed well.
(defun subset-widths (tables necessary)
  (let ((hmtx (copy-seq (table tables "hmtx")))
	(count (octets-integer (table tables "hhea") 34 2)))
    ;; The last width is also that of all the glyphs after it.
    (loop for index below (min (1- count) (length necessary))
	  do (when (zerop (bit necessary index))
	       (setf (octets-integer hmtx (* 4 index) 4) 0)))
    hmtx))

(defun checksum (octets)
  (let ((sum 0))
    (loop for index from 0 below (length octets)
	  do (incf sum (ash (aref octets index)
			    (* 8 (- 3 (mod index 4))))))
    (ldb (byte 32 0) sum)))

;;; Return the contents of a font file.  TABLES is sorted by the names.
(defun font-file (tables)
  (let* ((count (length tables))
	 (power (1- (integer-length count)))
	 (start (+ 12 (* 16 count)))
	 (file (make-octets (+ start (reduce #'+ tables
					     :key (lambda (entry)
						    (aligned
						     (length (cdr entry))))))))
	 (head nil))
    (setf (octets-integer file 0 4) #x00010000)
    (setf (octets-integer file 4 2) count)
    (setf (octets-integer file 6 2) (* 16 (expt 2 power)))
    (setf (octets-integer file 8 2) power)
    (setf (octets-integer file 10 2) (* 16 (- count (expt 2 power))))
    (loop with position = start
	  for (tag . contents) in tables
	  for entry from 12 by 16
	  do (replace file (map 'vector #'char-code tag) :start1 entry)
	     (setf (octets-integer file (+ entry 4) 4) (checksum contents))
	     (setf (octets-integer file (+ entry 8) 4) position)
	     (setf (octets-integer file (+ entry 12) 4) (length contents))
	     (replace file contents :start1 position)
	     (when (string= tag "head")
	       (setf head position))
	     (incf position (aligned (length contents))))
    (setf (octets-integer file (+ head 8) 4)
	  (ldb (byte 32 0) (- #xb1b0afba (checksum file))))
    file))

;;; The programs in fpgm and prep, and the values in cvt, are for the hints of
;;; the glyphs.
(defparameter *subset-tables*
  '("cvt " "fpgm" "glyf" "head" "hhea" "hmtx" "loca" "maxp" "prep"))

;;; OCTETS is the contents of a font file.  Return that of a file for the font
;;; with the number NUMBER in it with only the glyphs with the indices
;;; INDICES.
(defun subset-font (octets indices &optional (number 0))
  (let* ((tables (read-tables octets (font-start octets number)
			      *subset-tables*))
	 (glyf (table tables "glyf"))
	 (offsets (glyph-offsets tables))
	 (necessary (necessary-glyphs glyf offsets indices))
	 (head (copy-seq (table tables "head"))))
    ;; The checksum of the file is computed as if it were 0.
    (setf (octets-integer head 8 4) 0)
    ;; The table loca has long entries.
    (setf (octets-integer head 50 2) 1)
    (multiple-value-bind (new-glyf new-loca)
	(subset-glyphs glyf offsets necessary)
      (let ((new `(("glyf" . ,new-glyf) ("loca" . ,new-loca) ("head" . ,head)
		   ("hmtx" . ,(subset-widths tables necessary)))))
	(font-file (sort (append new
				 (remove-if (lambda (entry)
					      (assoc (car entry) new
						     :test #'string=))
					    tables))
			 #'string< :key #'car))))))

;;; Return the six letters before the name of a subset.  Two different subsets
;;; in one document must not have the same ones, and the same document is
;;; always written in the same way.  The checksum of a font file is the same
;;; for all files, so this is another function of the octets, FNV-1a.
(defun subset-tag (octets)
  (let ((number 2166136261))
    (loop for octet across octets
	  do (setf number (ldb (byte 32 0)
			       (* 16777619 (logxor number octet)))))
    (coerce (loop repeat 6
		  collect (multiple-value-bind (rest digit) (floor number 26)
			    (setf number rest)
			    (code-char (+ (char-code #\A) digit))))
	    'string)))
