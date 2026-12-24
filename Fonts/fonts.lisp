(in-package :clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding font files.
;;;
;;; A font file is looked for in the directories listed in the
;;; environment variable CLIM3_FONT_PATH, separated by colons, then in
;;; the usual directories, and finally among the files that Fontconfig
;;; knows about.

(defun environment-font-directories ()
  (let ((value (uiop:getenv "CLIM3_FONT_PATH")))
    (if (null value)
	'()
	(loop for name in (uiop:split-string value :separator ":")
	      unless (string= name "")
		collect (uiop:ensure-directory-pathname name)))))

(defparameter *font-directories*
  '(#p"/usr/share/fonts/truetype/freefont/"
    #p"/usr/local/share/fonts/freefont/"
    #p"/usr/share/fonts/truetype/ubuntu-font-family/"
    #p"/usr/local/share/fonts/ubuntu/"
    #p"/usr/share/fonts/TTF/"))

(defvar *fontconfig-files* :unknown)

;;; Return the names of the font files that Fontconfig knows about, or
;;; the empty list if Fontconfig can not be asked.
(defun fontconfig-files ()
  (when (eq *fontconfig-files* :unknown)
    (setf *fontconfig-files*
	  (or (ignore-errors
	       (uiop:split-string
		(uiop:run-program
		 (list "fc-list" "--format" (format nil "%{file}~%"))
		 :output :string)
		:separator '(#\Newline)))
	      '())))
  *fontconfig-files*)

;;; Return the pathname of a font file, or NIL if there is none.
(defun find-font-file (filename)
  (or (loop for directory in (append (environment-font-directories)
				     *font-directories*)
	    for pathname = (merge-pathnames filename directory)
	    when (probe-file pathname)
	      return pathname)
      (loop for name in (fontconfig-files)
	    when (and (string= (file-namestring filename) (file-namestring name))
		      (probe-file name))
	      return (pathname name))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Font families.

(defclass font-family ()
  ((%name :initarg :name :reader name)
   ;; One of :FIXED, :SANS, and :SERIF.
   (%generic :initarg :generic :reader generic)
   ;; A list of elements of the form (FACE SOURCE), where SOURCE is
   ;; the name of a TrueType file, or a function that takes a size and
   ;; returns a font.
   (%sources :initarg :sources :reader sources)))

;;; The families in the order of registration.
(defvar *font-families* '())

;;; The fonts that have been made already.  Keys are fully specified
;;; text styles.
(defvar *fonts* (make-hash-table :test #'eq))

;;; Fonts for scales other than 1.  Keys are lists of a text style and a
;;; scale.  Zooming makes many of them, so all of them are forgotten when
;;; there are more than *MAXIMUM-SCALED-FONTS*.
(defvar *scaled-fonts* (make-hash-table :test #'equal :synchronized t))

(defparameter *maximum-scaled-fonts* 200)

;;; Keys are pathnames.
(defvar *font-loaders* (make-hash-table :test #'equal))

;;; Make a font family known.  FILES is a list of elements of the form
;;; (FACE FILENAME).  A generic family stands for the first family that
;;; was registered for it and that has an installed font for the face.
(defun register-font-family (name &key files generic)
  (check-type name string)
  (check-type generic (member :fixed :sans :serif))
  (let ((family (make-instance 'font-family
		  :name name
		  :generic generic
		  :sources (loop for (face source) in files
				 collect (list (canonical-face face) source))))
	(position (position name *font-families*
			    :key #'name :test #'string-equal)))
    (if (null position)
	(setf *font-families* (append *font-families* (list family)))
	(setf (nth position *font-families*) family))
    (clrhash *fonts*)
    (clrhash *scaled-fonts*)
    name))

(defun canonical-face (face)
  (clim3:face (clim3:make-text-style nil face nil)))

;;; Few families have both an oblique and an italic face.
(defun similar-face (face)
  (case face
    (:oblique :italic)
    (:italic :oblique)
    (t (cond ((equal face '(:bold :oblique)) '(:bold :italic))
	     ((equal face '(:bold :italic)) '(:bold :oblique))
	     (t face)))))

(defun find-font-loader (pathname)
  (or (gethash pathname *font-loaders*)
      (setf (gethash pathname *font-loaders*)
	    (zpb-ttf:open-font-loader pathname))))

;;; Return a font, or NIL if FAMILY has none for FACE that is installed.
(defun family-font (family face size)
  (loop for candidate in (list face (similar-face face))
	for source = (second (assoc candidate (sources family) :test #'equal))
	for pathname = (if (or (null source) (functionp source))
			   nil
			   (find-font-file source))
	when (functionp source)
	  return (funcall source size)
	unless (null pathname)
	  return (clim3-truetype:instantiate-font
		  (find-font-loader pathname) size)))

;;; Return the families to look for a font in.  If the family with a
;;; given name lacks the font, then another one with the same generic
;;; family takes its place.
(defun candidate-families (family)
  (flet ((generic-families (generic)
	   (remove generic *font-families* :key #'generic :test-not #'eq)))
    (if (stringp family)
	(let ((named (find family *font-families*
			   :key #'name :test #'string-equal)))
	  (when (null named)
	    (error "There is no font family with the name ~s.  The families ~
		    are ~{~s~^, ~}."
		   family (mapcar #'name *font-families*)))
	  (cons named (generic-families (generic named))))
	(generic-families family))))

;;; Return the font for TEXT-STYLE when a unit is SCALE pixels.  The
;;; components that TEXT-STYLE does not specify are those of the default
;;; text style.
(defun text-style-to-font (text-style &optional (scale 1))
  (let ((style (clim3:merge-text-styles text-style)))
    (if (= scale 1)
	(or (gethash style *fonts*)
	    (setf (gethash style *fonts*) (find-font style 1)))
	(let ((key (list style scale)))
	  (or (gethash key *scaled-fonts*)
	      (progn (when (>= (hash-table-count *scaled-fonts*)
			       *maximum-scaled-fonts*)
		       (clrhash *scaled-fonts*))
		     (setf (gethash key *scaled-fonts*)
			   (find-font style scale))))))))

(defun find-font (style scale)
  (or (loop for family in (candidate-families (clim3:family style))
	    thereis (family-font family
				 (clim3:face style)
				 (* scale (clim3:size style))))
      (error "No font for ~s was found.  Install one of the font files~{ ~a~}, ~
	      or put the directory that contains it in the environment ~
	      variable CLIM3_FONT_PATH."
	     style
	     (loop for family in (candidate-families (clim3:family style))
		   append (loop for (nil source) in (sources family)
				unless (functionp source)
				  collect source)))))

(register-font-family
 "FreeSans" :generic :sans
 :files '((:roman           "FreeSans.ttf")
	  (:bold            "FreeSansBold.ttf")
	  (:oblique         "FreeSansOblique.ttf")
	  ((:bold :oblique) "FreeSansBoldOblique.ttf")))

(register-font-family
 "FreeSerif" :generic :serif
 :files '((:roman          "FreeSerif.ttf")
	  (:bold           "FreeSerifBold.ttf")
	  (:italic         "FreeSerifItalic.ttf")
	  ((:bold :italic) "FreeSerifBoldItalic.ttf")))

(register-font-family
 "FreeMono" :generic :fixed
 :files '((:roman           "FreeMono.ttf")
	  (:bold            "FreeMonoBold.ttf")
	  (:oblique         "FreeMonoOblique.ttf")
	  ((:bold :oblique) "FreeMonoBoldOblique.ttf")))

(register-font-family
 "Ubuntu" :generic :sans
 :files '((:roman           "Ubuntu-R.ttf")
	  (:bold            "Ubuntu-B.ttf")
	  (:oblique         "Ubuntu-RI.ttf")
	  ((:bold :oblique) "Ubuntu-BI.ttf")))

(register-font-family
 "Ubuntu Mono" :generic :fixed
 :files '((:roman           "UbuntuMono-R.ttf")
	  (:bold            "UbuntuMono-B.ttf")
	  (:oblique         "UbuntuMono-RI.ttf")
	  ((:bold :oblique) "UbuntuMono-BI.ttf")))

(register-font-family
 "Camfer" :generic :sans
 :files (list (list :roman (lambda (size) (camfer:make-font size 100)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts and glyphs.

(defgeneric ascent (font))

(defmethod ascent ((font camfer:font))
  (camfer:ascent font))

(defmethod ascent ((font clim3-truetype:font-instance))
  (- (clim3-truetype:ascender font)))

(defgeneric descent (font))

(defmethod descent ((font camfer:font))
  (camfer:descent font))

(defmethod descent ((font clim3-truetype:font-instance))
  (clim3-truetype:descender font))

(defgeneric find-glyph (font char))

(defmethod find-glyph ((font camfer:font) char)
  (camfer:find-glyph font char))

(defmethod find-glyph ((font clim3-truetype:font-instance) char)
  (clim3-truetype:find-glyph-instance font char))

;;; The distance from the pen position before CHAR to the pen position
;;; after it, when there is no kerning.
(defgeneric glyph-advance (font char))

(defmethod glyph-advance ((font camfer:font) char)
  (+ (* 2 (camfer::stroke-width font))
     ;; Wing it for the space character for now.
     (if (eql char #\Space)
	 10
	 (array-dimension (camfer:mask (camfer:find-glyph font char)) 1))))

(defmethod glyph-advance ((font clim3-truetype:font-instance) char)
  (clim3-truetype:advance-width (find-glyph font char)))

;;; The distance to add to the pen position between CHAR1 and CHAR2.
(defgeneric kerning (font char1 char2))

(defmethod kerning ((font camfer:font) char1 char2)
  (- (camfer:kerning font
		     (camfer:find-glyph font char1)
		     (camfer:find-glyph font char2))))

(defmethod kerning ((font clim3-truetype:font-instance) char1 char2)
  (clim3-truetype:kerning font char1 char2))

(defgeneric glyph-x-offset (glyph))

(defmethod glyph-x-offset ((glyph camfer:glyph)) 0)

(defmethod glyph-x-offset ((glyph clim3-truetype:glyph-instance))
  (clim3-truetype:x-offset glyph))

(defgeneric glyph-y-offset (glyph))

;;; A Camfer glyph without a descender has its lowest row of pixels at
;;; the vertical position 0, whereas that row is at -1 in a TrueType
;;; glyph.
(defmethod glyph-y-offset ((glyph camfer:glyph))
  (1- (camfer:y-offset glyph)))

(defmethod glyph-y-offset ((glyph clim3-truetype:glyph-instance))
  (clim3-truetype:y-offset glyph))

;;; Return the first column, the column after the last one, the first
;;; row, and the row after the last one of the part of the mask that
;;; contains the visible pixels.
(defgeneric glyph-ink-bounds (glyph))

(defmethod glyph-ink-bounds ((glyph camfer:glyph))
  (clim3-truetype:ink-bounds (camfer:mask glyph)))

;;; The masks of these glyphs have no empty rows or columns.
(defmethod glyph-ink-bounds ((glyph clim3-truetype:glyph-instance))
  (destructuring-bind (height width)
      (array-dimensions (clim3-truetype:mask glyph))
    (values 0 width 0 height)))

(defgeneric glyph-mask (glyph))

(defmethod glyph-mask ((glyph camfer:glyph))
  (camfer:mask glyph))

(defmethod glyph-mask ((glyph clim3-truetype:glyph-instance))
  (clim3-truetype:mask glyph))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Layout of a string.
;;;
;;; The pen position after a character is the pen position before it,
;;; plus the kerning between the preceding character and it, plus its
;;; advance.  The origin of its glyph is where the pen is after the
;;; kerning.  Everything that measures or paints a string does it by
;;; calling MAP-OVER-GLYPHS.

;;; Call FUNCTION with each glyph of STRING, the horizontal position of
;;; the origin of the glyph, and the pen position after the glyph.
(defun map-over-glyphs (function font string)
  (loop with pen = 0
	for previous = nil then char
	for char across string
	for advance = (glyph-advance font char)
	for origin = (if (null previous)
			 pen
			 ;; The pen never moves to the left.
			 (max (+ pen (kerning font previous char))
			      (- pen advance)))
	do (setf pen (+ origin advance))
	   (funcall function (find-glyph font char) origin pen)))

;;; Return a vector with one more element than STRING.  Element I is
;;; the pen position after the first I characters.
(defun text-positions (font string)
  (let ((positions (make-array (1+ (length string)) :initial-element 0))
	(i 0))
    (map-over-glyphs (lambda (glyph origin pen)
		       (declare (ignore glyph origin))
		       (setf (aref positions (incf i)) pen))
		     font string)
    positions))

(defun text-width (font string)
  (let ((width 0))
    (map-over-glyphs (lambda (glyph origin pen)
		       (declare (ignore glyph origin))
		       (setf width pen))
		     font string)
    width))

(defun text-prefix-length (font string width)
  (let ((count 0))
    (map-over-glyphs (lambda (glyph origin pen)
		       (declare (ignore glyph origin))
		       (when (> pen width)
			 (return-from text-prefix-length count))
		       (incf count))
		     font string)
    count))

;;; Return the left, right, top, and bottom edge of the smallest
;;; rectangle that contains every pixel that painting STRING modifies.
;;; The positions are relative to the initial pen position and to the
;;; baseline.  All four are 0 if there are no such pixels.
(defun text-ink-extents (font string)
  (let ((left nil) (right nil) (top nil) (bottom nil))
    (map-over-glyphs
     (lambda (glyph origin pen)
       (declare (ignore pen))
       (multiple-value-bind (gleft gright gtop gbottom)
	   (glyph-ink-bounds glyph)
	 (unless (= gleft gright)
	   (let ((x (+ origin (glyph-x-offset glyph)))
		 (y (glyph-y-offset glyph)))
	     (setf left (min (+ x gleft) (or left (+ x gleft)))
		   right (max (+ x gright) (or right (+ x gright)))
		   top (min (+ y gtop) (or top (+ y gtop)))
		   bottom (max (+ y gbottom) (or bottom (+ y gbottom))))))))
     font string)
    (if (null left)
	(values 0 0 0 0)
	(values left right top bottom))))

(defgeneric glyphs-string (font))

(defmethod glyphs-string ((font camfer:font))
  (coerce (loop for k being the hash-keys in (camfer::glyphs font)
                when (characterp k)
                  collect k) 'string))

(defmethod glyphs-string ((font clim3-truetype:font-instance))
  "The quick fox jumps over the lazy dog")
