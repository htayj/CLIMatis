(in-package :clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Mapping from text styles to font instances.
;;;
;;; Do this better later.

(defparameter *camfer-sans-roman* (make-hash-table))

;;; Finding font files.
;;;
;;; A font file is looked for in the directory that is the value of
;;; the variable given for its foundry, then in the directories listed
;;; in the environment variable CLIM3_FONT_PATH, separated by colons,
;;; and finally among the files that Fontconfig knows about.

(defun environment-font-directories ()
  (let ((value (uiop:getenv "CLIM3_FONT_PATH")))
    (if (null value)
	'()
	(loop for name in (uiop:split-string value :separator ":")
	      unless (string= name "")
		collect (uiop:ensure-directory-pathname name)))))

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

(defun find-font-file (filename directory)
  (or (loop for candidate in (append (if (null directory) '() (list directory))
				     (environment-font-directories))
	    for pathname = (merge-pathnames filename candidate)
	    when (probe-file pathname)
	      return pathname)
      (loop for name in (fontconfig-files)
	    when (and (string= filename (file-namestring name))
		      (probe-file name))
	      return (pathname name))
      (error "The font file ~a was not found.  Install the font, or put the ~
              directory that contains it in the environment variable ~
              CLIM3_FONT_PATH."
	     filename)))

(defparameter *freefont-directory*
  (or (cl-fad:directory-exists-p #p"/usr/share/fonts/truetype/freefont/")
      (cl-fad:directory-exists-p #p"/usr/local/share/fonts/freefont/")
      (cl-fad:directory-exists-p #p"/usr/share/fonts/TTF/")))

(defparameter *freefont-files*
  '(((:fixed :roman)            "FreeMono.ttf")
    ((:fixed :bold)             "FreeMonoBold.ttf")
    ((:fixed :oblique)          "FreeMonoOblique.ttf")
    ((:fixed (:bold :oblique))  "FreeMonoBoldOblique.ttf")
    ((:sans :roman)             "FreeSans.ttf")
    ((:sans :bold)              "FreeSansBold.ttf")
    ((:sans :oblique)           "FreeSansOblique.ttf")
    ((:sans (:bold :oblique))   "FreeSansBoldOblique.ttf")
    ((:serif :roman)            "FreeSerif.ttf")
    ((:serif :bold)             "FreeSerifBold.ttf")
    ((:serif :italic)           "FreeSerifItalic.ttf")
    ((:serif (:bold :italic))   "FreeSerifBoldItalic.ttf")))

;;; Keys are lists of the form (<family> <face>).  Values are of the
;;; form (<font loader> . <instances>) where <instances> is a hash
;;; table with the size as a key and a font instance as the value.
(defparameter *freefont-fonts* (make-hash-table :test #'equal))
  
(defparameter *ubuntufont-directory*
  (or (cl-fad:directory-exists-p #p"/usr/share/fonts/truetype/ubuntu-font-family/")
      (cl-fad:directory-exists-p #p"/usr/local/share/fonts/ubuntu/")
      (cl-fad:directory-exists-p #p"/usr/share/fonts/TTF/")))

(defparameter *ubuntufont-files*
  '(((:fixed :roman)            "UbuntuMono-R.ttf")
    ((:fixed :bold)             "UbuntuMono-B.ttf")
    ((:fixed :oblique)          "UbuntuMono-RI.ttf")
    ((:fixed (:bold :oblique))  "UbuntuMono-BI.ttf")
    ((:sans :roman)             "Ubuntu-R.ttf")
    ((:sans :bold)              "Ubuntu-B.ttf")
    ((:sans :oblique)           "Ubuntu-RI.ttf")
    ((:sans (:bold :oblique))   "Ubuntu-BI.ttf")))

;;; Keys are lists of the form (<family> <face>).  Values are of the
;;; form (<font loader> . <instances>) where <instances> is a hash
;;; table with the size as a key and a font instance as the value.
(defparameter *ubuntufont-fonts* (make-hash-table :test #'equal))

(defun text-style-to-font (text-style)
  (with-accessors ((foundry clim3:foundry)
		   (family clim3:family)
		   (face clim3:face)
		   (size clim3:size))
      text-style
    (ecase foundry
      (:camfer (progn (unless (and (eq family :sans)
				   (eq face :roman))
			(error "Camfer font currently has only sans roman"))
		      (or (gethash size *camfer-sans-roman*)
			  (setf (gethash size *camfer-sans-roman*)
				(camfer:make-font size 100)))))
      (:free
       (let* ((family-face (list (clim3:family text-style)
				 (clim3:face text-style)))
	      (font (gethash family-face *freefont-fonts*)))
	 (cond ((null font)
		(let ((filename (cadr (find family-face *freefont-files*
					    :key #'car
					    :test #'equal))))
		  (when (null filename)
		    (error "No font file found"))
		  (let* ((pathname (find-font-file filename *freefont-directory*))
			 (font-loader (zpb-ttf:open-font-loader pathname))
			 (instances (make-hash-table)))
		    (setf (gethash family-face *freefont-fonts*)
			  (cons font-loader instances))
		    (let ((instance (clim3-truetype:instantiate-font
				     font-loader
				     size)))
		      (setf (gethash size instances) instance)))))
	       ((null (gethash size (cdr font)))
		(let ((instance (clim3-truetype:instantiate-font
				 (car font)
				 size)))
		  (setf (gethash size (cdr font)) instance)))
	       (t
		(gethash size (cdr font))))))
      (:ubuntu
       (let* ((family-face (list (clim3:family text-style)
				 (clim3:face text-style)))
	      (font (gethash family-face *ubuntufont-fonts*)))
	 (cond ((null font)
		(let ((filename (cadr (find family-face *ubuntufont-files*
					    :key #'car
					    :test #'equal))))
		  (when (null filename)
		    (error "No font file found"))
		  (let* ((pathname (find-font-file filename *ubuntufont-directory*))
			 (font-loader (zpb-ttf:open-font-loader pathname))
			 (instances (make-hash-table)))
		    (setf (gethash family-face *ubuntufont-fonts*)
			  (cons font-loader instances))
		    (let ((instance (clim3-truetype:instantiate-font
				     font-loader
				     size)))
		      (setf (gethash size instances) instance)))))
	       ((null (gethash size (cdr font)))
		(let ((instance (clim3-truetype:instantiate-font
				 (car font)
				 size)))
		  (setf (gethash size (cdr font)) instance)))
	       (t
		(gethash size (cdr font)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text styles.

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
	   (clim3-truetype:ink-bounds (glyph-mask glyph))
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
