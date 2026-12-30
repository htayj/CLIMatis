(cl:in-package #:clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts.  All these ports have the same font families.

(defmethod clim3-ext:text-style-font ((port clim3-port:clipping-port) text-style)
  (text-style-to-font text-style clim3-ext:*scale*))

(defmethod clim3-ext:register-font-family
    ((port clim3-port:clipping-port) name &key files generic)
  (register-font-family name :files files :generic generic))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text dimensions.
;;;
;;; The text is measured with the font that it is painted with, so its size
;;; in units is not the same at every scale: the width of each glyph is
;;; rounded to pixels.  The results are integers.  They are rounded in such a
;;; way that whatever has the size that they say contains the text.

(declaim (inline units-below units-above))
(defun units-below (pixels)
  (values (floor pixels clim3-ext:*scale*)))

(defun units-above (pixels)
  (values (ceiling pixels clim3-ext:*scale*)))

(defmethod clim3:text-style-ascent ((port clim3-port:clipping-port) text-style)
  (units-above (ascent (clim3-ext:text-style-font port text-style))))

;;; The baseline itself is a row of units between the ascent and the descent,
;;; and it need not be as high as a row of pixels.
(defmethod clim3:text-style-descent ((port clim3-port:clipping-port) text-style)
  (1- (units-above (1+ (descent (clim3-ext:text-style-font port text-style))))))

(defmethod clim3:text-positions ((port clim3-port:clipping-port) text-style string)
  (let ((positions (text-positions
		    (clim3-ext:text-style-font port text-style) string)))
    (if (= clim3-ext:*scale* 1)
	positions
	(map-into positions #'units-above positions))))

(defmethod clim3:text-ink-extents ((port clim3-port:clipping-port) text-style string)
  (multiple-value-bind (left right top bottom)
      (text-ink-extents (clim3-ext:text-style-font port text-style) string)
    (values (units-below left) (units-above right)
	    (units-below top) (units-above bottom))))

(defmethod clim3:text-width ((port clim3-port:clipping-port) text-style string)
  (units-above (text-width (clim3-ext:text-style-font port text-style) string)))

(defmethod clim3:text-prefix-length
    ((port clim3-port:clipping-port) text-style string width)
  (text-prefix-length
   (clim3-ext:text-style-font port text-style) string
   (* width clim3-ext:*scale*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The dimensions of characters and words.
;;;
;;; A port remembers them for each font that it has used.  The font that
;;; a text style stands for, and its size, can be different on another
;;; port.  All of these dimensions are in pixels.

;;; Characters with a code that is not smaller than this are looked up each
;;; time.
(defconstant +painted-codes+ 8192)

(defclass font-metrics ()
  ((%font :initarg :font :reader font)
   (%ascent :initarg :ascent :reader metrics-ascent)
   ;; The number of pixels from the baseline to the bottom of a line.
   (%depth :initarg :depth :reader metrics-depth)
   ;; Maps a character to a list of its width, and the number of pixels
   ;; that its ink sticks out to the left and to the right.
   (%characters :initform (make-hash-table :test #'eql) :reader characters)
   ;; Maps a word to an instance of WORD-METRICS.
   (%words :initform (make-hash-table :test #'equal) :reader known-words)
   ;; The sum of WORD-SIZE of these words.
   (%known-size :initform 0 :accessor known-size)
   (%space-width :initarg :space-width :reader space-width)
   ;; The distance that a space adds after another space.
   (%next-space-width :initarg :next-space-width :reader next-space-width)
   ;; The rows of pixels between which all of the ink is of the characters
   ;; that have been painted, relative to the baseline.
   (%ink-top :initform 0 :accessor ink-top)
   (%ink-bottom :initform 0 :accessor ink-bottom)
   ;; For each character code, 1 if its ink is between these rows.
   (%painted-codes :initform (make-array +painted-codes+
					 :element-type 'bit :initial-element 0)
		   :reader painted-codes)))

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

;;; When the sizes of the words that are remembered add up to more than
;;; this, all of them are forgotten.
(defparameter *maximum-known-size* (expt 2 18))

;;; A longer word is measured each time.  Without a space, a text that
;;; arrives in pieces is a new and longer word with each of them.
(defparameter *maximum-known-length* 256)

;;; What is remembered with a word needs about as much space as this many
;;; characters.
(defconstant +word-overhead+ 8)

(defun word-size (word)
  (+ (length word) +word-overhead+))

(defun make-font-metrics (font)
  (let ((spaces (text-positions font "  ")))
    (make-instance 'font-metrics
      :font font
      :ascent (ascent font)
      :depth (1+ (descent font))
      :space-width (aref spaces 1)
      :next-space-width (- (aref spaces 2) (aref spaces 1)))))

(defparameter *maximum-font-metrics* 200)

(defun font-metrics (port text-style)
  (let ((font (clim3-ext:text-style-font port text-style))
	(table (clim3-port:known-font-metrics port)))
    (or (gethash font table)
	(progn (when (>= (hash-table-count table) *maximum-font-metrics*)
		 (clrhash table))
	       (setf (gethash font table) (make-font-metrics font))))))

;;; Return a list like CHARACTER-METRICS does for a cluster.
(defun cluster-metrics (font string)
  (let ((width (text-width font string)))
    (multiple-value-bind (left right) (text-ink-extents font string)
      (list width (max 0 (- left)) (max 0 (- right width))))))

(defun character-metrics (metrics char)
  (or (gethash char (characters metrics))
      (setf (gethash char (characters metrics))
	    (if (clim3-characters:combining-p char)
		(cluster-metrics (font metrics) (string char))
		(let* ((entry (find-entry (font metrics) char))
		       (width (entry-advance entry)))
		  (list width
			(max 0 (- (entry-left entry)))
			(max 0 (- (entry-right entry) width))))))))

;;; Return a list like CHARACTER-METRICS does for the character at INDEX in
;;; STRING.  The ink of a cluster belongs to its first character.
(defun character-metrics-at (metrics string index)
  (cond ((not (clim3-characters:boundary-p string index))
	 (list 0 0 0))
	((= (clim3-characters:next-boundary string index) (1+ index))
	 (character-metrics metrics (char string index)))
	(t
	 (cluster-metrics
	  (font metrics)
	  (subseq string index (clim3-characters:next-boundary string index))))))

(defun measure-word (metrics word)
  (let ((length (length word))
	(positions (text-positions
		    (font metrics) (concatenate 'string " " word " "))))
    (destructuring-bind (first-width left-overhang right-overhang)
	(character-metrics-at metrics word 0)
      (declare (ignore right-overhang))
      (let ((left (- (aref positions 2) first-width))
	    (right (aref positions (1+ length))))
	(make-word-metrics
	 :lead (- left (aref positions 1))
	 :width (- right left)
	 :trail (- (aref positions (+ length 2)) right)
	 :left-overhang left-overhang
	 :right-overhang (third (character-metrics-at
				 metrics word
				 (clim3-characters:previous-boundary
				  word length))))))))

(defun word-metrics (metrics word)
  (let ((table (known-words metrics)))
    (cond ((> (length word) *maximum-known-length*)
	   (measure-word metrics word))
	  ((gethash word table))
	  (t
	   (when (> (incf (known-size metrics) (word-size word))
		    *maximum-known-size*)
	     (clrhash table)
	     (setf (known-size metrics) (word-size word)))
	   (setf (gethash word table) (measure-word metrics word))))))

;;; Do the same for the word in STRING from START to END.  BUFFER is a string
;;; with a fill pointer, in which a word is looked up without making a new one.
(defun word-metrics-between (metrics string start end buffer)
  (let ((length (- end start)))
    (or (if (> length (min (array-dimension buffer 0) *maximum-known-length*))
	    nil
	    (progn (setf (fill-pointer buffer) length)
		   (replace buffer string :start2 start :end2 end)
		   (values (gethash buffer (known-words metrics)))))
	(word-metrics metrics (subseq string start end)))))

;;; Return the distance that the pen moves between two characters, neither of
;;; which is a space, in addition to the width of each.
(defun space-between (metrics char1 char2)
  (if (clim3-characters:combining-p char2)
      0
      (let* ((font (font metrics))
	     (entry (find-entry font char2)))
	(if (kerned-p font)
	    (max (glyph-kerning font (find-glyph font char1) (entry-glyph entry))
		 (- (entry-advance entry)))
	    0))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint text

(defun include-ink (metrics glyph)
  (let ((top (glyph-y-offset glyph)))
    (setf (ink-top metrics) (min top (ink-top metrics))
	  (ink-bottom metrics) (max (+ top (array-dimension (glyph-mask glyph) 0))
				    (ink-bottom metrics)))))

;;; Return two rows of pixels, relative to the baseline, between which all
;;; of the ink of TEXT is.  There can be some space between them and the ink.
(defun text-ink-rows (metrics text)
  (let ((painted-codes (painted-codes metrics)))
    (declare (type simple-bit-vector painted-codes)
	     (type string text))
    ;; Where the ink of a combining character is depends on what is before it.
    (when (find-if #'clim3-characters:combining-p text)
      (map-over-glyphs (lambda (glyph origin pen)
			 (declare (ignore origin pen))
			 (include-ink metrics glyph))
		       (font metrics) text)
      (return-from text-ink-rows
	(values (ink-top metrics) (ink-bottom metrics))))
    (loop for char across text
	  for code = (char-code char)
	  for small-p = (< code +painted-codes+)
	  do (unless (and small-p (= 1 (sbit painted-codes code)))
	       (include-ink metrics (find-glyph (font metrics) char))
	       (when small-p
		 (setf (sbit painted-codes code) 1))))
    (values (ink-top metrics) (ink-bottom metrics))))

;;; Paint TEXT with FONT.  The baseline is at the origin, which is between
;;; pixels, and the scale is 1.
(defgeneric paint-glyphs (port font text ink))

(defmethod paint-glyphs ((port clim3-port:clipping-port) font text ink)
  (map-over-glyphs
   (lambda (glyph origin pen)
     (declare (ignore pen))
     (clim3:with-position ((+ origin (glyph-x-offset glyph))
			   (glyph-y-offset glyph))
       (clim3-ext:paint-mask port (glyph-mask glyph) ink)))
   font text))

;;; The baseline is as many units below the origin as the text style has
;;; above it.  So texts with different styles are on the same baseline if
;;; they are placed by means of TEXT-STYLE-ASCENT.
(defmethod clim3-ext:paint-text
    ((port clim3-port:clipping-port) text text-style ink)
  (clim3-port:count-work clim3-port:counters-texts-painted)
  (let* ((metrics (font-metrics port text-style))
	 (font (font metrics)))
    (clim3:with-position (0 (units-above (metrics-ascent metrics)))
      (clim3-port:call-in-pixels
       (lambda ()
	 (multiple-value-bind (top bottom) (text-ink-rows metrics text)
	   (when (clim3-port:rows-painted-p port
					    (+ clim3-port:*vpos* top)
					    (+ clim3-port:*vpos* bottom))
	     (paint-glyphs port font text ink))))))))
