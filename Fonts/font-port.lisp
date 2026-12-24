(cl:in-package #:clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts.  All these ports have the same font families.

(defmethod clim3-ext:text-style-font ((port clim3-port:clipping-port) text-style)
  (text-style-to-font text-style))

(defmethod clim3-ext:register-font-family
    ((port clim3-port:clipping-port) name &key files generic)
  (register-font-family name :files files :generic generic))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text dimensions.

(defmethod clim3:text-style-ascent ((port clim3-port:clipping-port) text-style)
  (ascent (clim3-ext:text-style-font port text-style)))

(defmethod clim3:text-style-descent ((port clim3-port:clipping-port) text-style)
  (descent (clim3-ext:text-style-font port text-style)))

(defmethod clim3:text-positions ((port clim3-port:clipping-port) text-style string)
  (text-positions
   (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-ink-extents ((port clim3-port:clipping-port) text-style string)
  (text-ink-extents
   (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-width ((port clim3-port:clipping-port) text-style string)
  (text-width (clim3-ext:text-style-font port text-style) string))

(defmethod clim3:text-prefix-length
    ((port clim3-port:clipping-port) text-style string width)
  (text-prefix-length
   (clim3-ext:text-style-font port text-style) string width))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The dimensions of characters and words.
;;;
;;; A port remembers them for each font that it has used.  The font that
;;; a text style stands for, and its size, can be different on another
;;; port.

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

(defun make-font-metrics (font)
  (let ((spaces (text-positions font "  ")))
    (make-instance 'font-metrics
      :font font
      :ascent (ascent font)
      :depth (1+ (descent font))
      :space-width (aref spaces 1)
      :next-space-width (- (aref spaces 2) (aref spaces 1)))))

(defun font-metrics (port text-style)
  (let ((font (clim3-ext:text-style-font port text-style))
	(table (clim3-port:known-font-metrics port)))
    (or (gethash font table)
	(setf (gethash font table) (make-font-metrics font)))))

(defun character-metrics (metrics char)
  (or (gethash char (characters metrics))
      (setf (gethash char (characters metrics))
	    (let* ((font (font metrics))
		   (string (string char))
		   (width (text-width font string)))
	      (multiple-value-bind (left right) (text-ink-extents font string)
		(list width (max 0 (- left)) (max 0 (- right width))))))))

(defun measure-word (metrics word)
  (let* ((length (length word))
	 (positions (text-positions
		     (font metrics) (concatenate 'string " " word " "))))
    (destructuring-bind (first-width left-overhang right-overhang)
	(character-metrics metrics (char word 0))
      (declare (ignore right-overhang))
      (let ((left (- (aref positions 2) first-width))
	    (right (aref positions (1+ length))))
	(make-word-metrics
	 :lead (- left (aref positions 1))
	 :width (- right left)
	 :trail (- (aref positions (+ length 2)) right)
	 :left-overhang left-overhang
	 :right-overhang (third (character-metrics
				 metrics (char word (1- length)))))))))

(defun word-metrics (metrics word)
  (let ((table (known-words metrics)))
    (or (gethash word table)
	(progn (when (>= (hash-table-count table) *maximum-known-words*)
		 (clrhash table))
	       (setf (gethash word table) (measure-word metrics word))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paint text

(defun font-instance-paint-text (port text font ink)
  (let ((ascent (ascent font)))
    (map-over-glyphs
     (lambda (glyph origin pen)
       (declare (ignore pen))
       (clim3:with-position ((+ origin (glyph-x-offset glyph))
			     (+ ascent (glyph-y-offset glyph)))
	 (clim3-ext:paint-mask port (glyph-mask glyph) ink)))
     font text)))

(defmethod clim3-ext:paint-text
    ((port clim3-port:clipping-port) text text-style ink)
  (font-instance-paint-text
   port text (clim3-ext:text-style-font port text-style) ink))
