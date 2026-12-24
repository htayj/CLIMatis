(cl:in-package #:clim3-fonts)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Characters that the font of a text style does not have.
;;;
;;; Such a character is painted with the first font that has it.  These
;;; fonts are looked for in the registered families with the same generic
;;; family, then among all those that Fontconfig knows, in the order that it
;;; prefers for the generic family and the face, and then in the remaining
;;; registered families.  Which font is found therefore depends only on the
;;; generic family, the face, the character, and what is installed, and not on
;;; which characters were used before.
;;;
;;; Fontconfig is asked once for each generic family and weight, when the
;;; first character is missing.

(defstruct (candidate (:copier nil))
  pathname
  (index 0)
  ;; The weight to use if the font is a variable one.
  (weight 400)
  ;; A sorted vector of the first and the last code of each range of
  ;; characters, or NIL if it is not known.
  (coverage nil :type (or null (simple-array (unsigned-byte 32) (*))))
  ;; An instance of CLIM3-OUTLINE:FONT, NIL if the font can not be used, or
  ;; :UNKNOWN.
  (font :unknown))

(defun covers-p (coverage code)
  (let ((low 0)
	(high (floor (length coverage) 2)))
    (loop while (< low high)
	  do (let ((middle (floor (+ low high) 2)))
	       (if (< (aref coverage (1+ (* 2 middle))) code)
		   (setf low (1+ middle))
		   (setf high middle))))
    (and (< (* 2 low) (length coverage))
	 (<= (aref coverage (* 2 low)) code))))

;;; STRING consists of hexadecimal numbers and ranges, for example "20-7e a0".
(defun parse-coverage (string)
  (let ((numbers '()))
    (dolist (range (uiop:split-string string :separator " "))
      (unless (string= range "")
	(let ((hyphen (position #\- range)))
	  (push (parse-integer range :end hyphen :radix 16) numbers)
	  (push (parse-integer range :start (if (null hyphen) 0 (1+ hyphen))
				     :radix 16)
		numbers))))
    (coerce (nreverse numbers) '(simple-array (unsigned-byte 32) (*)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The fonts of Fontconfig.

(defun bold-p (face)
  (and (member :bold (if (listp face) face (list face))) t))

(defun slanted-p (face)
  (and (intersection '(:oblique :italic) (if (listp face) face (list face))) t))

(defun fontconfig-pattern (generic face)
  (format nil "~a~:[~;:weight=bold~]~:[~;:slant=italic~]"
	  (ecase generic
	    (:sans "sans-serif") (:serif "serif") (:fixed "monospace"))
	  (bold-p face) (slanted-p face)))

(defparameter *candidate-format*
  "%{file}|%{index}|%{fontformat}|%{outline}|%{color}|%{charset}\\n")

;;; The upper half of an index is the number of a named instance of a
;;; variable font, or says that it is the variable font itself.
(defun parse-candidate (line face)
  (destructuring-bind (&optional file index format outline color coverage)
      (uiop:split-string line :separator "|")
    (if (and coverage
	     (member format '("TrueType" "CFF") :test #'string=)
	     (string= outline "True")
	     (string= color "False"))
	(make-candidate :pathname (uiop:parse-native-namestring file)
			:index (ldb (byte 16 0) (parse-integer index))
			:weight (if (bold-p face) 700 400)
			:coverage (parse-coverage coverage))
	nil)))

(defun fontconfig-candidates (generic face)
  (let ((known (make-hash-table :test #'equal))
	(result '()))
    (dolist (line (fontconfig-lines
		   "fc-match" "-a" "--format" *candidate-format*
		   (fontconfig-pattern generic face)))
      (let ((candidate (ignore-errors (parse-candidate line face))))
	(unless (null candidate)
	  (let ((key (list (candidate-pathname candidate)
			   (candidate-index candidate))))
	    (unless (gethash key known)
	      (setf (gethash key known) t)
	      (push candidate result))))))
    (nreverse result)))

;;; A function of a generic family and a face that returns a list of candidates.
(defvar *candidate-source* 'fontconfig-candidates)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The search.

;;; The registered families in the order of registration.
(defvar *font-families* '())

(defvar *search-lock* (sb-thread:make-mutex :name "missing characters"))

;;; Keys are lists of a generic family and a face, and values are lists of
;;; candidates.
(defvar *candidates* (make-hash-table :test #'equal))

;;; Keys are lists of a generic family, a face, and a character.  A value is a
;;; list of a font and the index of a glyph, or NIL if no font has the
;;; character.
(defvar *found-glyphs* (make-hash-table :test #'equal :synchronized t))

;;; Keys are fonts, and values are lists of how far the letters of the font
;;; reach above and below the baseline, as fractions of its size.
(defvar *letter-extents* (make-hash-table :test #'eq :synchronized t))

(defun family-candidate (family face)
  (loop for candidate in (list face (similar-face face) :roman)
	for source = (second (assoc candidate (sources family) :test #'equal))
	for pathname = (if (stringp source) (find-font-file source) nil)
	unless (null pathname)
	  return (make-candidate :pathname pathname
				 :weight (if (bold-p face) 700 400))))

(defun family-candidates (families face)
  (remove nil (loop for family in families
		    collect (family-candidate family face))))

(defun find-candidates (generic face)
  (flet ((same-generic-p (family) (eq (generic family) generic)))
    (append (family-candidates
	     (remove-if-not #'same-generic-p *font-families*) face)
	    (funcall *candidate-source* generic face)
	    (family-candidates
	     (remove-if #'same-generic-p *font-families*) face))))

(defun open-candidate (candidate)
  (when (eq (candidate-font candidate) :unknown)
    (setf (candidate-font candidate)
	  (clim3-outline:open-font (candidate-pathname candidate)
				   :index (candidate-index candidate)
				   :weight (candidate-weight candidate))))
  (candidate-font candidate))

(defun blank-character-p (char)
  (not (null (or (member (sb-unicode:general-category char) '(:zs :cf))
		 (sb-unicode:default-ignorable-p char)))))

;;; Return a list of the font of CANDIDATE and the index of the glyph for CHAR,
;;; or NIL if it can not be used for CHAR.  Some fonts have an empty glyph for
;;; a character that they do not really have, or only a colored one.
(defun candidate-glyph (candidate char)
  (if (and (not (null (candidate-coverage candidate)))
	   (not (covers-p (candidate-coverage candidate) (char-code char))))
      nil
      (let* ((font (open-candidate candidate))
	     (index (if (null font)
			nil
			(clim3-outline:glyph-index font char)))
	     (outline (if (null index)
			  nil
			  (clim3-outline:glyph-outline font index))))
	(if (or (null outline)
		(and (null (clim3-outline:outline-contours outline))
		     (not (blank-character-p char))))
	    nil
	    (list font index)))))

;;; Return a list of a font and the index of the glyph for CHAR in it, or NIL
;;; if there is no such font.
(defun search-glyph (generic face char)
  (let ((key (list generic face char)))
    (multiple-value-bind (glyph found-p) (gethash key *found-glyphs*)
      (if found-p
	  glyph
	  (sb-thread:with-recursive-lock (*search-lock*)
	    (setf (gethash key *found-glyphs*)
		  (loop with key = (list generic face)
			for candidate
			  in (or (gethash key *candidates*)
				 (setf (gethash key *candidates*)
				       (with-fontconfig-time-limit
					 (find-candidates generic face))))
			thereis (candidate-glyph candidate char))))))))

(defun forget-found-glyphs ()
  (sb-thread:with-recursive-lock (*search-lock*)
    (clrhash *candidates*)
    (clrhash *found-glyphs*)
    (clrhash *letter-extents*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The size of glyphs from other fonts.
;;;
;;; A line has the ascent and the descent of its text style, whatever is
;;; written on it.  A font the letters of which would be higher than that is
;;; made smaller.  The factor is the same for all of its glyphs, and it does
;;; not depend on the size.  What still does not fit, such as a letter with
;;; two accents, is cut off.

;;; Letters of several scripts that reach far up and far down.
(defparameter *tall-letters*
  (map 'string #'code-char
       '(#x45 #x64 #x67 #x6a #x70 #x79 #x429 #x434 #x444 #x3a8 #x3be
	 #x6f22 #x9b31 #x3042 #xd7a3 #x5dc #x5e7 #xe01 #xe1f #xe0d)))

(defun letter-extent (font)
  (or (gethash font *letter-extents*)
      (setf (gethash font *letter-extents*)
	    (loop with top = 0
		  with bottom = 0
		  with unit = (clim3-outline:units/em font)
		  for char across *tall-letters*
		  for index = (clim3-outline:glyph-index font char)
		  for outline = (if (null index)
				    nil
				    (clim3-outline:glyph-outline font index))
		  for bounds = (if (null outline)
				   nil
				   (clim3-outline:outline-bounds outline))
		  do (unless (null bounds)
		       (setf top (max top (/ (fourth bounds) unit))
			     bottom (max bottom (- (/ (second bounds) unit)))))
		  finally (return (list top bottom))))))

;;; Return the factor for the size of FONT on a line that has the relative
;;; ascent ASCENT and the relative descent DESCENT.
(defun fitting-factor (font ascent descent)
  (destructuring-bind (top bottom) (letter-extent font)
    (min 1
	 (if (> top ascent) (/ ascent top) 1)
	 (if (> bottom descent) (/ descent bottom) 1))))
