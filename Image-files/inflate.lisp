(cl:in-package #:clim3-image-files)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decompression of the zlib format, RFC 1950 and RFC 1951, into a
;;; vector of a size that is known in advance.

(deftype code-table () '(simple-array fixnum (*)))

;;; LENGTHS contains the length of the code of each symbol, and 0 for a
;;; symbol that does not occur.  Return a vector that is indexed by the
;;; next bits of the input, as many as the longest code has.  An element
;;; is 16 times the symbol plus the length of its code, or 0 if no code
;;; starts with these bits.
(defun make-code-table (lengths)
  (let* ((longest (reduce #'max lengths :initial-value 0))
	 (table (make-array (expt 2 longest)
			    :element-type 'fixnum :initial-element 0))
	 (code 0))
    (loop for length from 1 to longest
	  do (setf code (* 2 code))
	     (loop for symbol from 0 below (length lengths)
		   when (= length (elt lengths symbol))
		     do (when (>= code (expt 2 length))
			  (malformed "The compressed data have too many codes."))
			(loop with step = (expt 2 length)
			      for i from (reverse-bits code length)
				below (length table) by step
			      do (setf (aref table i)
				       (+ (* 16 symbol) length)))
			(incf code)))
    table))

(defun reverse-bits (value count)
  (loop with result = 0
	repeat count
	do (setf result (+ (* 2 result) (ldb (byte 1 0) value))
		 value (ash value -1))
	finally (return result)))

(defparameter *fixed-tables*
  (list (make-code-table (loop for symbol from 0 below 288
			       collect (cond ((< symbol 144) 8)
					     ((< symbol 256) 9)
					     ((< symbol 280) 7)
					     (t 8))))
	(make-code-table (make-list 30 :initial-element 5))))

(defun code-values (values)
  (coerce values '(simple-array fixnum (*))))

(declaim (type (simple-array fixnum (*))
	       *length-bases* *length-bits* *distance-bases* *distance-bits*))

(defparameter *length-bases*
  (code-values '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83
		 99 115 131 163 195 227 258)))

(defparameter *length-bits*
  (code-values '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0)))

(defparameter *distance-bases*
  (code-values '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769
		 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577)))

(defparameter *distance-bits*
  (code-values '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12
		 12 13 13)))

(defparameter *code-length-order*
  '(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

;;; Salza2's Adler-32 update indexes a circular buffer of 65536 octets.
;;; Here the output is a single vector that can be larger than that.
(defun adler32 (octets)
  (declare (type octets octets))
  (let ((a 1) (b 0))
    (declare (type fixnum a b))
    (loop for start from 0 below (length octets) by 4096
	  do (loop for i from start below (min (+ start 4096) (length octets))
		   do (incf a (aref octets i))
		      (incf b a))
	     (setf a (mod a 65521) b (mod b 65521)))
    (+ (ash b 16) a)))

;;; Return a vector with the SIZE octets that INPUT contains.  Signal an
;;; error if it contains fewer or more.
(defun inflate (input size)
  (declare (type octets input) (type fixnum size))
  (unless (and (> (length input) 2)
	       (= 8 (ldb (byte 4 0) (aref input 0)))
	       (zerop (mod (big-endian input 0 2) 31))
	       (not (logbitp 5 (aref input 1))))
    (malformed "The compressed data have no valid header."))
  (let ((output (make-array size :element-type '(unsigned-byte 8)))
	(end 0)
	(position 2)
	;; The bits that have been taken from INPUT and not used yet.
	(bits 0)
	(bit-count 0))
    (declare (type fixnum end position)
	     (type (unsigned-byte 48) bits)
	     (type (integer 0 48) bit-count)
	     (optimize speed (safety 1))
	     #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))
    (labels ((fill-bits (count)
	       (declare (type (integer 0 16) count))
	       (loop while (< bit-count count)
		     ;; A few bits after the end can be looked at, but
		     ;; they can not be used.
		     do (when (< position (length input))
			  (setf bits (logior bits (ash (aref input position)
						       bit-count))))
			(when (> (incf position) (+ (length input) 4))
			  (malformed "The compressed data are truncated."))
			(incf bit-count 8)))
	     (use-bits (count)
	       (declare (type (integer 0 16) count))
	       (setf bits (ash bits (- count)))
	       (decf bit-count count))
	     (next-bits (count)
	       (declare (type (integer 0 16) count))
	       (fill-bits count)
	       (prog1 (ldb (byte count 0) bits)
		 (use-bits count)))
	     (next-symbol (table)
	       (declare (type code-table table))
	       (fill-bits (integer-length (1- (length table))))
	       (let* ((entry (aref table (logand bits (1- (length table)))))
		      (length (ldb (byte 4 0) entry)))
		 (when (zerop length)
		   (malformed "The compressed data have an invalid code."))
		 (use-bits length)
		 (the (unsigned-byte 16) (ash entry -4))))
	     (check-space (count)
	       (declare (type fixnum count))
	       (when (> (+ end count) size)
		 (malformed "There are too many compressed data.")))
	     (copy-stored ()
	       (use-bits (mod bit-count 8))
	       (let ((count (next-bits 16)))
		 (unless (= (logxor count #xffff) (next-bits 16))
		   (malformed "The size of a compressed block is wrong."))
		 (check-space count)
		 (loop repeat count
		       do (setf (aref output end) (next-bits 8))
			  (incf end))))
	     (read-tables ()
	       (let* ((literal-count (+ 257 (next-bits 5)))
		      (distance-count (+ 1 (next-bits 5)))
		      (count (+ literal-count distance-count))
		      (length-lengths (make-array 19 :initial-element 0))
		      (lengths (make-array count :initial-element 0))
		      (i 0))
		 (declare (type fixnum count i))
		 (loop repeat (+ 4 (next-bits 4))
		       for symbol in *code-length-order*
		       do (setf (svref length-lengths symbol) (next-bits 3)))
		 (loop with table = (make-code-table length-lengths)
		       while (< i count)
		       do (let ((symbol (next-symbol table)))
			    (multiple-value-bind (value repetitions)
				(case symbol
				  (16 (when (zerop i)
					(malformed "There is no length to repeat."))
				   (values (svref lengths (1- i))
					   (+ 3 (next-bits 2))))
				  (17 (values 0 (+ 3 (next-bits 3))))
				  (18 (values 0 (+ 11 (next-bits 7))))
				  (t (values symbol 1)))
			      (declare (type fixnum repetitions))
			      (when (> (+ i repetitions) count)
				(malformed "There are too many code lengths."))
			      (fill lengths value :start i
						  :end (+ i repetitions))
			      (incf i repetitions))))
		 (list (make-code-table (subseq lengths 0 literal-count))
		       (make-code-table (subseq lengths literal-count)))))
	     (decode-value (symbol bases bits)
	       (declare (type (simple-array fixnum (*)) bases bits)
			(type fixnum symbol))
	       (unless (< symbol (length bases))
		 (malformed "The compressed data have an invalid symbol."))
	       (the fixnum (+ (aref bases symbol)
			      (the fixnum (next-bits (aref bits symbol))))))
	     (decode-block (literals distances)
	       (loop
		 (let ((symbol (next-symbol literals)))
		   (cond ((< symbol 256)
			  (check-space 1)
			  (setf (aref output end) symbol)
			  (incf end))
			 ((= symbol 256)
			  (return))
			 (t
			  ;; mallet:suppress needless-let* -- the order matters
			  (let* ((count (decode-value (- symbol 257)
						      *length-bases*
						      *length-bits*))
				 (distance (decode-value (next-symbol distances)
							 *distance-bases*
							 *distance-bits*)))
			    (declare (type fixnum count distance))
			    (when (> distance end)
			      (malformed "A distance is too large."))
			    (check-space count)
			    ;; The two parts can overlap.
			    (loop repeat count
				  do (setf (aref output end)
					   (aref output (- end distance)))
				     (incf end)))))))))
      (loop for last-p = (= 1 (the fixnum (next-bits 1)))
	    do (ecase (next-bits 2)
		 (0 (copy-stored))
		 (1 (apply #'decode-block *fixed-tables*))
		 (2 (apply #'decode-block (read-tables)))
		 (3 (malformed "The kind of a compressed block is not valid.")))
	    until last-p)
      (when (< end size)
	(malformed "There are not enough compressed data."))
      ;; Whole unused octets have been read ahead from the trailer.
      (let ((trailer (- position (floor bit-count 8))))
	(unless (= (big-endian input trailer 4) (adler32 output))
	  (malformed "The checksum of the decompressed data is wrong.")))
      output)))
