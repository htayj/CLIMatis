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

(defparameter *list-program* "fc-list")

;;; Return the pathname of a font file, or NIL if there is none.  If PATIENT-P
;;; is false and it is not known yet, the second value is true.
(defun find-font-file (filename patient-p)
  (or (loop for directory in (append (environment-font-directories)
				     *font-directories*)
	    for pathname = (merge-pathnames filename directory)
	    when (probe-file pathname)
	      return pathname)
      (multiple-value-bind (names late-p)
	  (ask-fontconfig (list *list-program* "--format" "%{file}\\n") patient-p)
	(values (loop with end = (concatenate 'string
					      "/" (file-namestring filename))
		      for name in names
		      for pathname = (if (uiop:string-suffix-p name end)
					 (uiop:parse-native-namestring name)
					 nil)
		      when (and (not (null pathname)) (probe-file pathname))
			return pathname)
		late-p))))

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

;;; The fonts that have been made already.  Keys are fully specified
;;; text styles.
(defvar *fonts* (make-hash-table :test #'eq :synchronized t))

;;; Fonts for scales other than 1.  Keys are lists of a text style and a
;;; scale.  Zooming can vary either the scale or the size in the style,
;;; so both tables have the same limit.
(defvar *scaled-fonts* (make-hash-table :test #'equal :synchronized t))

(defparameter *maximum-scaled-fonts* 200)

;;; Keys are pathnames.
(defvar *font-loaders* (make-hash-table :test #'equal :synchronized t))

(defun make-font-tables ()
  (values (make-hash-table :test #'eq :synchronized t)
	  (make-hash-table :test #'equal :synchronized t)))

;;; The number of times that texts had to be measured again, because other
;;; fonts have been found or registered.
(defvar *font-generation* 0)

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
				 collect (list (canonical-face face) source)))))
    (sb-thread:with-recursive-lock (*search-lock*)
      (let ((position (position name *font-families*
				:key #'name :test #'string-equal)))
	(if (null position)
	    (setf *font-families* (append *font-families* (list family)))
	    (progn
	      (setf (nth position *font-families*) family)
	      ;; A file can have been replaced under the same name.  Active
	      ;; fonts and documents still need their old loaders.
	      (setf *font-loaders* (make-hash-table :test #'equal :synchronized t))))))
    (forget-fonts)
    ;; Texts have been measured with the fonts of before.
    (sb-thread:with-recursive-lock (*search-lock*)
      (incf *font-generation*))
    name))

(defun forget-instances ()
  ;; Another thread can be looking for a font, and it must not remember in the
  ;; new tables what it finds.
  (setf (values *fonts* *scaled-fonts*) (make-font-tables)))

(defun forget-fonts ()
  (forget-instances)
  (forget-found-glyphs))

;;; When a saved image starts, the fonts can be in other places, and the files
;;; that were open are not open any more.
(defun forget-installed-fonts ()
  (forget-questions)
  (clrhash *font-loaders*)
  (forget-fonts))

(pushnew 'forget-installed-fonts sb-ext:*init-hooks*)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Late answers.
;;;
;;; A font remembers its glyphs, and ports remember dimensions for each font.
;;; When Fontconfig answers after somebody has stopped waiting, new fonts are
;;; made, and the texts have to be measured again with them.

;;; Return a number that is not the same as before if texts have to be measured
;;; again.  This must only be called when no text is being measured or painted.
(defun font-generation ()
  (when (late-answer-p)
    (sb-thread:with-recursive-lock (*search-lock*)
      (let ((questions (remove-if-not #'question-done-p (awaited-questions))))
	(unless (null questions)
	  (dolist (question questions)
	    (setf (question-awaited-p question) nil))
	  (forget-instances)
	  (incf *font-generation*)))))
  *font-generation*)

;;; Return true if texts that were measured when FONT-GENERATION returned
;;; GENERATION have to be measured again.
(defun fonts-outdated-p (generation)
  (or (/= generation *font-generation*)
      (late-answer-p)))

;;; Wait until there are no more late answers.  Return true if there was one.
(defun wait-for-late-answers ()
  (let ((questions (awaited-questions)))
    (dolist (question questions)
      (wait-for-answer question (long-wait question)))
    (not (null questions))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Patient fonts.
;;;
;;; What is painted with these fonts can not be painted again later, so they
;;; wait until Fontconfig has answered.  Other fonts can already have remembered
;;; that a character is missing, so they are not shared.

(defvar *patient-p* nil)

(defun make-patient-fonts ()
  (multiple-value-call #'cons (make-font-tables)))

(defun call-with-patient-fonts (function fonts)
  (let ((*patient-p* t)
	(*fonts* (car fonts))
	(*scaled-fonts* (cdr fonts)))
    (funcall function)))

;;; Evaluate BODY such that the fonts of text styles are those in FONTS, which
;;; MAKE-PATIENT-FONTS has made.
(defmacro with-patient-fonts ((fonts) &body body)
  `(call-with-patient-fonts (lambda () ,@body) ,fonts))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts.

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

;;; Return the value for KEY in TABLE, which is VALUE if there was none.  When
;;; two threads make something at the same time, both get the first one.
(defun remember (key value table &optional limit)
  (sb-ext:with-locked-hash-table (table)
    (or (gethash key table)
	(progn
	  (when (and limit (>= (hash-table-count table) limit))
	    (clrhash table))
	  (setf (gethash key table) value)))))

(defun find-font-loader (pathname)
  (let ((loaders *font-loaders*))
    (or (gethash pathname loaders)
	(let* ((new-loader (zpb-ttf:open-font-loader pathname))
	       (loader (remember pathname new-loader loaders)))
	  (unless (eq loader new-loader)
	    (zpb-ttf:close-font-loader new-loader))
	  loader))))

;;; Return a font, or NIL if FAMILY has none for FACE that is installed.
(defun family-font (family face size)
  (loop for candidate in (list face (similar-face face))
	for source = (second (assoc candidate (sources family) :test #'equal))
	for pathname = (if (or (null source) (functionp source))
			   nil
			   ;; Without a font, there is nothing to show meanwhile.
			   (values (find-font-file source t)))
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
  (let* ((style (clim3:merge-text-styles text-style))
	 (unit-p (= scale 1))
	 (table (if unit-p *fonts* *scaled-fonts*))
	 (key (if unit-p style (list style scale))))
    (or (gethash key table)
	(remember key (find-font style (if unit-p 1 scale)) table
		  *maximum-scaled-fonts*))))

(defun find-font (style scale)
  (or (loop with families = (candidate-families (clim3:family style))
	    for family in families
	    for font = (family-font family
				    (clim3:face style)
				    (* scale (clim3:size style)))
	    unless (null font)
	      do (setf (known-characters font)
		       (make-known-characters
			:generic (generic (first families))
			:face (clim3:face style)
			:pixel-size (pixel-size (* scale (clim3:size style)))
			:patient-p *patient-p*))
		 (return font))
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

(defun pixel-size (size)
  (/ (* size clim3-truetype:*screen-resolution*)
     clim3-truetype:+points-per-inch+))

(defconstant +page-size+ 1024)

;;; What a font remembers.  It is made for a text style, which decides where
;;; characters that the font does not have are looked for.
(defstruct (known-characters (:copier nil) (:conc-name known-))
  (generic :sans)
  (face :roman)
  (pixel-size 0)
  ;; True if it waits as long as it takes to find a character.
  (patient-p nil)
  ;; The entries of the characters with the smallest codes, or 0 where the
  ;; entry is not known yet.  Several threads can use a font.
  (common (make-array #x300 :initial-element 0)
   :type (simple-vector #x300))
  ;; The same for the other ones, in pages, or 0 for a page without entries.
  ;; There is no lock, because this is read for each character of a text.
  (pages (make-array (ceiling char-code-limit +page-size+) :initial-element 0)
   :type simple-vector)
  ;; Maps a character with the combining characters after it to a list of
  ;; glyphs.
  (clusters (make-hash-table :test #'equal :synchronized t))
  ;; Maps a string to an instance of GLYPH-RUN, and the number of characters
  ;; that these strings have.
  (runs (make-hash-table :test #'equal :synchronized t))
  (run-characters 0 :type fixnum)
  ;; A list of the relative ascent and the relative descent, or NIL.
  (extent nil))

(defgeneric known-characters (font))

(defmethod known-characters ((font camfer:font))
  (camfer:known-characters font))

(defmethod known-characters ((font clim3-truetype:font-instance))
  (clim3-truetype:known-characters font))

(defgeneric (setf known-characters) (new-value font))

(defmethod (setf known-characters) (new-value (font camfer:font))
  (setf (camfer:known-characters font) new-value))

(defmethod (setf known-characters) (new-value (font clim3-truetype:font-instance))
  (setf (clim3-truetype:known-characters font) new-value))

;;; Functions that only know the font itself.

(defgeneric has-character-p (font char))

(defmethod has-character-p ((font camfer:font) char)
  (camfer:has-character-p font char))

(defmethod has-character-p ((font clim3-truetype:font-instance) char)
  (clim3-truetype:has-character-p (clim3-truetype:font-loader font) char))

;;; If the font does not have CHAR, this is what is painted instead.
(defgeneric own-glyph (font char))

(defmethod own-glyph ((font camfer:font) char)
  (camfer:find-glyph font char))

(defmethod own-glyph ((font clim3-truetype:font-instance) char)
  (clim3-truetype:find-glyph-instance font char))

(defgeneric relative-extent (font))

(defmethod relative-extent ((font camfer:font))
  (let ((pixel-size (known-pixel-size (known-characters font))))
    (list (/ (ascent font) pixel-size) (/ (descent font) pixel-size))))

(defmethod relative-extent ((font clim3-truetype:font-instance))
  (multiple-value-list (clim3-truetype:relative-extent font *tall-letters*)))

(defun foreign-p (glyph)
  (typep glyph 'clim3-truetype:foreign-glyph-instance))

;;; Return the glyph with the index INDEX of OTHER-FONT for use on a line with
;;; FONT.  OUTLINE is its outline, or NIL if that has to be read.
(defun foreign-glyph (font other-font index outline)
  (let* ((known (known-characters font))
	 (extent (or (known-extent known)
		     (setf (known-extent known) (relative-extent font))))
	 (outline (or outline (clim3-outline:glyph-outline other-font index))))
    (if (null outline)
	nil
	(clim3-truetype:instantiate-foreign-glyph
	 other-font index outline
	 (* (known-pixel-size known)
	    (apply #'fitting-factor other-font extent))
	 (ascent font) (1+ (descent font))))))

(defun empty-glyph ()
  (make-instance 'clim3-truetype:glyph-instance
    :x-offset 0 :y-offset 0 :advance-width 0
    :mask (make-array '(0 0) :element-type 'double-float)))

(defun search-character-p (char)
  (not (or (char= char #\Space)
	   (member (sb-unicode:general-category char) '(:cc :cs :zl :zp)))))

(defun make-glyph (font char)
  (or (if (or (has-character-p font char)
	      (not (search-character-p char)))
	  (own-glyph font char)
	  (let ((known (known-characters font)))
	    (multiple-value-bind (found outline)
		(search-glyph (known-generic known) (known-face known)
			      char (known-patient-p known))
	      (if (null found)
		  nil
		  (foreign-glyph font (first found) (second found) outline)))))
      (if (sb-unicode:default-ignorable-p char)
	  (empty-glyph)
	  (own-glyph font char))))

;;; What is needed of a glyph to measure and to paint a text.  The functions on
;;; glyphs are called once, when it is made.
(defstruct (glyph-entry (:copier nil) (:conc-name entry-))
  glyph
  (advance 0 :type fixnum)
  ;; The mask, as MASK-OF-DOUBLES returns it, or NIL if it is empty.
  (mask nil :type (or null (simple-array double-float (* *))))
  (x-offset 0 :type fixnum)
  (y-offset 0 :type fixnum)
  ;; The edges of the ink relative to the origin of the glyph, or 0 if there
  ;; is none.
  (left 0 :type fixnum)
  (right 0 :type fixnum)
  (top 0 :type fixnum)
  (bottom 0 :type fixnum))

(defun glyph-entry (glyph advance)
  (let ((mask (glyph-mask glyph)))
    (destructuring-bind (left right top bottom)
	(or (ink-edges glyph) '(0 0 0 0))
      (make-glyph-entry
       :glyph glyph
       :advance advance
       :mask (if (zerop (array-total-size mask)) nil (mask-of-doubles mask))
       :x-offset (glyph-x-offset glyph)
       :y-offset (glyph-y-offset glyph)
       :left left :right right :top top :bottom bottom))))

(defun character-entry (font char)
  (let ((glyph (make-glyph font char)))
    (glyph-entry glyph (advance font glyph char))))

;;; When two threads make the same page, both get the first one.
(defun ensure-page (pages index)
  (declare (type simple-vector pages) (type fixnum index))
  (let ((page (svref pages index)))
    (if (eql page 0)
	(let* ((new-page (make-array +page-size+ :initial-element 0))
	       (old-page (sb-ext:compare-and-swap (svref pages index) 0 new-page)))
	  (if (eql old-page 0) new-page old-page))
	page)))

(defun find-entry (font char)
  (let ((known (known-characters font))
	(code (char-code char)))
    (declare (type known-characters known))
    (the glyph-entry
	 (multiple-value-bind (entries index)
	     (if (< code #x300)
		 (values (known-common known) code)
		 (multiple-value-bind (page index) (floor code +page-size+)
		   (values (ensure-page (known-pages known) page) index)))
	   (declare (type simple-vector entries) (type fixnum index))
	   (let ((entry (svref entries index)))
	     (if (eql entry 0)
		 (setf (svref entries index) (character-entry font char))
		 entry))))))

(defun find-glyph (font char)
  (entry-glyph (find-entry font char)))

;;; The distance from the pen position before a character to the pen position
;;; after it, when there is no kerning.
(defgeneric own-advance (font glyph char))

(defmethod own-advance ((font camfer:font) glyph char)
  (+ (* 2 (camfer::stroke-width font))
     ;; Wing it for the space character for now.
     (if (eql char #\Space)
	 10
	 (array-dimension (camfer:mask glyph) 1))))

(defmethod own-advance ((font clim3-truetype:font-instance) glyph char)
  (declare (ignore char))
  (clim3-truetype:advance-width glyph))

(defun advance (font glyph char)
  (cond ((clim3-characters:combining-p char) 0)
	((typep glyph 'clim3-truetype:glyph-instance)
	 (clim3-truetype:advance-width glyph))
	(t (own-advance font glyph char))))

(defun glyph-advance (font char)
  (advance font (find-glyph font char) char))

;;; The distance to add to the pen position between two glyphs of FONT.
(defgeneric own-kerning (font glyph1 glyph2))

(defmethod own-kerning ((font camfer:font) glyph1 glyph2)
  (- (camfer:kerning font glyph1 glyph2)))

(defmethod own-kerning ((font clim3-truetype:font-instance) glyph1 glyph2)
  (clim3-truetype:kerning font glyph1 glyph2))

;;; Return false if the kerning between all glyphs is 0.
(defgeneric kerned-p (font))

(defmethod kerned-p ((font camfer:font))
  t)

(defmethod kerned-p ((font clim3-truetype:font-instance))
  (clim3-truetype:kerned-p font))

;;; There is no kerning between glyphs of different fonts, and that of other
;;; fonts is not used.
(defun glyph-kerning (font glyph1 glyph2)
  (flet ((own-p (glyph)
	   (or (typep glyph 'camfer:glyph)
	       (not (null (clim3-truetype:glyph glyph))))))
    (if (and (own-p glyph1) (own-p glyph2))
	(own-kerning font glyph1 glyph2)
	0)))

(defun kerning (font char1 char2)
  (glyph-kerning font (find-glyph font char1) (find-glyph font char2)))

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
;;; Combining characters.
;;;
;;; A cluster is a character with the combining characters after it.  If the
;;; font has a glyph for all of it, or for a part of it, then that is used.
;;; Otherwise the glyph of a combining character is moved to where it belongs
;;; above or below the glyphs before it.  A cluster is as wide as its first
;;; character is without the others.

;;; Return the edges of the ink of GLYPH relative to the pen position and the
;;; baseline, as a list of the left, the right, the top and the bottom one,
;;; or NIL if there is no ink.
(defun ink-edges (glyph)
  (multiple-value-bind (left right top bottom) (glyph-ink-bounds glyph)
    (if (= left right)
	nil
	(let ((x (glyph-x-offset glyph))
	      (y (glyph-y-offset glyph)))
	  (list (+ x left) (+ x right) (+ y top) (+ y bottom))))))

;;; Return the glyph and the character for CHAR together with MARK, or NIL if
;;; there is none.  A glyph of another font does not replace one of FONT.
(defun composed-glyph (font char mark)
  (let ((composed (sb-unicode:normalize-string (coerce (list char mark) 'string)
					       :nfc)))
    (if (= (length composed) 1)
	(let ((glyph (find-glyph font (char composed 0))))
	  (if (or (has-character-p font (char composed 0))
		  (and (foreign-p glyph)
		       (not (has-character-p font char))))
	      (values glyph (char composed 0))
	      nil))
	nil)))

;;; Return the distances that a mark is moved by to the right and downward.
;;; EDGES are the edges of the ink of the mark, and INK those of what it
;;; belongs to, the advance of which is ADVANCE.  See the combining classes
;;; of the Unicode Standard.
(defun mark-shift (font mark edges ink advance)
  (destructuring-bind (left right top bottom) edges
    (destructuring-bind (ink-left ink-right ink-top ink-bottom)
	(or ink (list 0 advance nil nil))
      (let ((class (sb-unicode:combining-class mark))
	    (gap (max 1 (round (known-pixel-size (known-characters font)) 20)))
	    (highest (- (ascent font)))
	    (lowest (1+ (descent font))))
	(values
	 (if (and (< 1 class 200) (<= right 1))
	     ;; The font has it to the left of the pen position after the
	     ;; character.
	     advance
	     (round (- (+ ink-left ink-right) left right) 2))
	 (cond ((null ink-top) 0)
	       ((member class '(214 216 228 230 232 234))
		(max (min 0 (- ink-top gap bottom))
		     (min 0 (- highest top))))
	       ((member class '(218 220 222 233 240))
		(min (max 0 (- (+ ink-bottom gap) top))
		     (max 0 (- lowest bottom))))
	       (t 0)))))))

(defun union-of-edges (edges1 edges2)
  (if (or (null edges1) (null edges2))
      (or edges1 edges2)
      (mapcar #'funcall (list #'min #'max #'min #'max) edges1 edges2)))

(defun make-cluster (font string)
  (let* ((char (char string 0))
	 (glyph (find-glyph font char)))
    (if (clim3-characters:combining-p char)
	;; There is nothing that these belong to.
	(loop for mark across string
	      for glyph = (find-glyph font mark)
	      for edges = (ink-edges glyph)
	      collect (if (or (null edges) (typep glyph 'camfer:glyph))
			  glyph
			  (clim3-truetype:shifted-glyph
			   glyph (- (first edges)) 0)))
	(let* ((advance (advance font glyph char))
	       (rest (loop with composed-p = t
			   for i from 1 below (length string)
			   for mark = (char string i)
			   collect (multiple-value-bind (new-glyph new-char)
				       (if composed-p
					   (composed-glyph font char mark)
					   nil)
				     (cond ((null new-glyph)
					    (setf composed-p nil)
					    mark)
					   (t
					    (setf glyph new-glyph
						  char new-char)
					    nil)))))
	       (shift (round (- advance (advance font glyph char)) 2))
	       (glyph (if (eql char (char string 0))
			  glyph
			  (let ((glyph (clim3-truetype:shifted-glyph
					glyph shift 0)))
			    (setf (clim3-truetype:composed glyph) char)
			    glyph)))
	       (ink (ink-edges glyph)))
	  (cons glyph
		(loop for mark in rest
		      collect
		      (let* ((glyph (if (null mark)
					(empty-glyph)
					(find-glyph font mark)))
			     (edges (ink-edges glyph)))
			(cond ((or (null edges)
				   (typep glyph 'camfer:glyph))
			       glyph)
			      (t
			       (let ((glyph (multiple-value-call
						#'clim3-truetype:shifted-glyph
					      glyph
					      (mark-shift font mark edges ink
							  advance))))
				 (setf ink (union-of-edges ink (ink-edges glyph)))
				 glyph))))))))))

(defparameter *maximum-known-clusters* 5000)

;;; Return a list of glyphs, one for each character of STRING, which is a
;;; cluster.
(defun cluster-glyphs (font string)
  (let ((table (known-clusters (known-characters font))))
    (or (gethash string table)
	(progn (when (>= (hash-table-count table) *maximum-known-clusters*)
		 (clrhash table))
	       (setf (gethash string table) (make-cluster font string))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Layout of a string.
;;;
;;; The pen position after a character is the pen position before it,
;;; plus the kerning between the preceding character and it, plus its
;;; advance.  The origin of its glyph is where the pen is after the
;;; kerning.  Combining characters do not move the pen, and have the same
;;; origin as the character that they belong to.  Everything that measures
;;; or paints a string does it by calling MAP-OVER-GLYPHS.

;;; Call FUNCTION for each cluster of STRING with the entry of its first
;;; character, the indices of its start and its end, the horizontal position of
;;; its origin, and the pen position after it.
(declaim (inline map-over-clusters))
(defun map-over-clusters (function font string)
  (let* ((string (coerce string '(simple-array character (*))))
	 (length (length string))
	 (kerned-p (kerned-p font))
	 (previous nil)
	 (pen 0)
	 (start 0))
    (declare (type fixnum start pen))
    (loop while (< start length)
	  do (let* ((next (1+ start))
		    (end (if (or (= next length)
				 (< (char-code (schar string next)) #x300))
			     next
			     (clim3-characters:next-boundary string start)))
		    (entry (find-entry font (schar string start)))
		    (advance (entry-advance entry))
		    (kerning (if (and kerned-p (not (null previous)))
				 (glyph-kerning font (entry-glyph previous)
						(entry-glyph entry))
				 0))
		    ;; The pen never moves to the left.
		    (origin (max (+ pen kerning) (- pen advance))))
	       (declare (type fixnum next end kerning origin))
	       (setf pen (+ origin advance)
		     previous entry)
	       (funcall function entry start end origin pen)
	       (setf start end)))))

;;; Return the glyphs of the cluster of STRING from START to END, or NIL if it
;;; is a character that has nothing to do with others.
(declaim (inline glyphs-of-cluster))
(defun glyphs-of-cluster (font string start end)
  (if (and (= end (1+ start))
	   (not (clim3-characters:combining-p (char string start))))
      '()
      (cluster-glyphs font (coerce (subseq string start end) 'simple-string))))

;;; Call FUNCTION with each glyph of STRING, the horizontal position of
;;; the origin of the glyph, and the pen position after the glyph.
(defun map-over-glyphs (function font string)
  (map-over-clusters
   (lambda (entry start end origin pen)
     (let ((glyphs (glyphs-of-cluster font string start end)))
       (if (null glyphs)
	   (funcall function (entry-glyph entry) origin pen)
	   (dolist (glyph glyphs)
	     (funcall function glyph origin pen)))))
   font string))

;;; Return a vector with one more element than STRING.  Element I is
;;; the pen position after the first I characters.
(defun text-positions (font string)
  (let ((positions (make-array (1+ (length string)) :initial-element 0)))
    (map-over-clusters (lambda (entry start end origin pen)
			 (declare (ignore entry origin))
			 (fill positions pen :start (1+ start) :end (1+ end)))
		       font string)
    positions))

(defun text-prefix-length (font string width)
  (map-over-clusters (lambda (entry start end origin pen)
		       (declare (ignore entry end origin))
		       (when (> pen width)
			 (return-from text-prefix-length start)))
		     font string)
  (length string))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Strings that are used again.
;;;
;;; The same string is usually measured and then painted many times.  A font
;;; remembers where the glyphs are, and nothing in a run is modified.

(defstruct (glyph-run (:copier nil) (:conc-name run-))
  ;; The masks that have any ink, and the positions of their upper-left
  ;; corners relative to the initial pen position and to the baseline.
  (masks #() :type simple-vector)
  (lefts #() :type simple-vector)
  (tops #() :type simple-vector)
  ;; The final pen position.
  (width 0)
  ;; What TEXT-INK-EXTENTS returns.
  (left 0) (right 0) (top 0) (bottom 0))

;;; Return a mask that looks like MASK, the elements of which are double floats
;;; between 0 and 1.  Where the strokes of a Camfer glyph overlap, its mask has
;;; greater ones.
(defun mask-of-doubles (mask)
  (if (and (typep mask '(simple-array double-float (* *)))
	   (every (lambda (opacity) (<= 0d0 opacity 1d0))
		  (sb-ext:array-storage-vector mask)))
      mask
      (let ((result (make-array (array-dimensions mask)
				:element-type 'double-float)))
	(dotimes (i (array-total-size mask) result)
	  (setf (row-major-aref result i)
		(let ((opacity (coerce (row-major-aref mask i) 'double-float)))
		  (cond ((>= opacity 1d0) 1d0)
			((> opacity 0d0) opacity)
			(t 0d0))))))))

(defun make-run (font string)
  (let* ((length (length string))
	 (masks (make-array length))
	 (lefts (make-array length))
	 (tops (make-array length))
	 (count 0) (width 0)
	 (left most-positive-fixnum) (right most-negative-fixnum)
	 (top most-positive-fixnum) (bottom most-negative-fixnum))
    (declare (type fixnum count width left right top bottom))
    (flet ((include (entry origin)
	     (declare (type glyph-entry entry) (type fixnum origin))
	     (unless (null (entry-mask entry))
	       (setf (svref masks count) (entry-mask entry)
		     (svref lefts count) (+ origin (entry-x-offset entry))
		     (svref tops count) (entry-y-offset entry))
	       (incf count))
	     (unless (= (entry-left entry) (entry-right entry))
	       (setf left (min left (+ origin (entry-left entry)))
		     right (max right (+ origin (entry-right entry)))
		     top (min top (entry-top entry))
		     bottom (max bottom (entry-bottom entry)))))
	   (used (vector)
	     (if (= count length) vector (subseq vector 0 count))))
      (map-over-clusters
       (lambda (entry start end origin pen)
	 (let ((glyphs (glyphs-of-cluster font string start end)))
	   (if (null glyphs)
	       (include entry origin)
	       (dolist (glyph glyphs)
		 (include (glyph-entry glyph 0) origin))))
	 (setf width pen))
       font string)
      (when (> left right)
	(setf left 0 right 0 top 0 bottom 0))
      (make-glyph-run :masks (used masks) :lefts (used lefts) :tops (used tops)
		      :width width
		      :left left :right right :top top :bottom bottom))))

;;; When the strings with a run have more characters than this, all of the runs
;;; of the font are forgotten.  A large window shows less than a third of it.
(defparameter *maximum-run-characters* (expt 2 18))

(defun glyph-run (font string)
  (when (> (length string) *maximum-run-characters*)
    (return-from glyph-run (make-run font string)))
  (let* ((known (known-characters font))
	 (table (known-runs known)))
    (declare (type known-characters known))
    (or (gethash string table)
	(let ((run (make-run font string)))
	  (sb-ext:with-locked-hash-table (table)
	    (or (gethash string table)
		(progn
		  (when (> (incf (known-run-characters known) (length string))
			   *maximum-run-characters*)
		    (clrhash table)
		    (setf (known-run-characters known) (length string)))
		  ;; The client can modify STRING.
		  (setf (gethash (copy-seq string) table) run))))))))

(defun text-width (font string)
  (run-width (glyph-run font string)))

;;; Return the left, right, top, and bottom edge of the smallest
;;; rectangle that contains every pixel that painting STRING modifies.
;;; The positions are relative to the initial pen position and to the
;;; baseline.  All four are 0 if there are no such pixels.
(defun text-ink-extents (font string)
  (let ((run (glyph-run font string)))
    (values (run-left run) (run-right run) (run-top run) (run-bottom run))))

(defgeneric glyphs-string (font))

(defmethod glyphs-string ((font camfer:font))
  (coerce (loop for k being the hash-keys in (camfer::glyphs font)
                when (characterp k)
                  collect k) 'string))

(defmethod glyphs-string ((font clim3-truetype:font-instance))
  "The quick fox jumps over the lazy dog")
