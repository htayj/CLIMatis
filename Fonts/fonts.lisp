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

(defgeneric glyph-space (font char1 char2))

(defmethod glyph-space ((font camfer:font) char1 char2)
  (- (* 2 (camfer::stroke-width font))
     (camfer:kerning font
                     (camfer:find-glyph font char1)
                     (camfer:find-glyph font char2))))

(defmethod glyph-space ((font clim3-truetype:font-instance) char1 char2)
  (clim3-truetype:kerning font char1 char2))

(defgeneric glyph-width (font char))

(defmethod glyph-width ((font camfer:font) char)
  ;; Wing it for the space character for now.
  (if (eql char #\Space)
      10
      (array-dimension (camfer:mask (camfer:find-glyph font char)) 1)))

(defmethod glyph-width ((font clim3-truetype:font-instance) char)
  (clim3-truetype:advance-width (find-glyph font char)))

(defgeneric glyph-x-offset (glyph))

(defmethod glyph-x-offset ((glyph camfer:glyph)) 0)

(defmethod glyph-x-offset ((glyph clim3-truetype:glyph-instance))
  (clim3-truetype:x-offset glyph))

(defgeneric glyph-y-offset (glyph))

(defmethod glyph-y-offset ((glyph camfer:glyph))
  (camfer:y-offset glyph))

(defmethod glyph-y-offset ((glyph clim3-truetype:glyph-instance))
  (clim3-truetype:y-offset glyph))

(defgeneric glyph-mask (glyph))

(defmethod glyph-mask ((glyph camfer:glyph))
  (camfer:mask glyph))

(defmethod glyph-mask ((glyph clim3-truetype:glyph-instance))
  (clim3-truetype:mask glyph))

(defgeneric text-width (font text))

(defmethod text-width ((font camfer:font) string)
  (if (zerop (length string))
      0
      (+ (glyph-width font (char string 0))
	 (loop for i from 1 below (length string)
	       sum (+ (glyph-width font (char string i))
		      (glyph-space font
				   (char string (1- i))
				   (char string i)))))))

(defmethod text-width ((font clim3-truetype:font-instance) string)
  (let ((length (length string))
	(glyphs (map 'vector
		     (lambda (char)
		       (clim3-truetype:find-glyph-instance font char))
		     string)))
    (if (zerop length)
	0
	(- (+ ;; This is not perfect, but also not too bad
	    (clim3-truetype:x-offset (aref glyphs (1- length)))
	    (loop for i from 0 to (1- length)
		  sum (clim3-truetype:advance-width (aref glyphs i))))
	   (clim3-truetype:x-offset (aref glyphs 0))))))

(defgeneric text-prefix-length (font text width))

(defmethod text-prefix-length
    ((font camfer:font) string width)
  (if (or (zerop (length string))
	  (> (glyph-width font (char string 0)) width))
      0
      (loop with w = (glyph-width font (char string 0))
	    for i from 1 below (length string)
	    for prev = (char string (1- i))
	    for cur = (char string i)
	    for space = (glyph-space font prev cur)
	    for cur-width = (glyph-width font cur)
	    do (incf w (+ space cur-width))
	       (when (> w width)
		 (return i))
	    finally (return (length string)))))

(defmethod text-prefix-length
    ((font clim3-truetype:font-instance) string width)
  (let ((length (length string))
	(glyphs (map 'vector
		     (lambda (char)
		       (clim3-truetype:find-glyph-instance font char))
		     string)))
    ;; The width of a prefix must be computed in the same way as in
    ;; TEXT-WIDTH.
    (loop with w = 0
	  for i from 0 below length
	  for glyph = (aref glyphs i)
	  do (incf w (clim3-truetype:advance-width glyph))
	     (when (> (+ w (- (clim3-truetype:x-offset glyph)
			      (clim3-truetype:x-offset (aref glyphs 0))))
		      width)
	       (return i))
	  finally (return length))))

(defgeneric glyphs-string (font))

(defmethod glyphs-string ((font camfer:font))
  (coerce (loop for k being the hash-keys in (camfer::glyphs font)
                when (characterp k)
                  collect k) 'string))

(defmethod glyphs-string ((font clim3-truetype:font-instance))
  "The quick fox jumps over the lazy dog")
