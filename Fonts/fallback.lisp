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
;;; Fontconfig is asked once for each generic family and face, when the
;;; first character is missing.  While its answer is not there, a character
;;; can seem to be in no font.  This is the only thing that is not remembered.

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
  (declare (type (simple-array (unsigned-byte 32) (*)) coverage)
	   (type (unsigned-byte 32) code))
  (let ((low 0)
	(high (floor (length coverage) 2)))
    (declare (type fixnum low high))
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

;;; Only the filename can contain a vertical bar.
(defun candidate-fields (line)
  (let ((end (length line)) (fields '()))
    (loop repeat 5
	  for separator = (position #\| line :end end :from-end t)
	  do (when (null separator)
	       (return-from candidate-fields nil))
	     (push (subseq line (1+ separator) end) fields)
	     (setf end separator))
    (cons (subseq line 0 end) fields)))

;;; The upper half of an index is the number of a named instance of a
;;; variable font, or says that it is the variable font itself.
(defun parse-candidate (line face)
  (destructuring-bind (&optional file index format outline color coverage)
      (candidate-fields line)
    (if (and coverage
	     (member format '("TrueType" "CFF") :test #'string=)
	     (string= outline "True")
	     (string= color "False"))
	(make-candidate :pathname (uiop:parse-native-namestring file)
			:index (ldb (byte 16 0) (parse-integer index))
			:weight (if (bold-p face) 700 400)
			:coverage (parse-coverage coverage))
	nil)))

(defparameter *match-program* "fc-match")

(defun parse-candidates (lines face)
  (let ((known (make-hash-table :test #'equal))
	(result '()))
    (dolist (line lines)
      ;; mallet:suppress no-ignore-errors -- another program wrote the line
      (let ((candidate (ignore-errors (parse-candidate line face))))
	(unless (null candidate)
	  (let ((key (list (candidate-pathname candidate)
			   (candidate-index candidate))))
	    (unless (gethash key known)
	      (setf (gethash key known) t)
	      (push candidate result))))))
    (nreverse result)))

(defun fontconfig-candidates (generic face patient-p)
  (multiple-value-bind (lines late-p)
      (ask-fontconfig (list *match-program* "-a" "--format" *candidate-format*
			    (fontconfig-pattern generic face))
		      patient-p)
    (values (parse-candidates lines face) late-p)))

;;; A function of a generic family, a face, and whether to wait as long as it
;;; takes.  It returns a list of candidates, and as a second value true if the
;;; list is not known yet.
(defvar *candidate-source* 'fontconfig-candidates)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The search.

;;; The registered families in the order of registration.
(defvar *font-families* '())

(defvar *search-lock* (sb-thread:make-mutex :name "missing characters"))

;;; Keys are lists of a generic family, a face, and the name of one of the
;;; three parts of the search.  Values are lists of candidates.
(defvar *candidates* (make-hash-table :test #'equal))

;;; Keys are lists of a generic family, a face, and a character.  A value is a
;;; list of a font and the index of a glyph, or NIL if no font has the
;;; character.
(defvar *found-glyphs* (make-hash-table :test #'equal :synchronized t))

;;; Keys are fonts, and values are lists of how far the letters of the font
;;; reach above and below the baseline, as fractions of its size.
(defvar *letter-extents* (make-hash-table :test #'eq :synchronized t))

(defun family-candidate (family face patient-p)
  (loop for candidate in (list face (similar-face face) :roman)
	for source = (second (assoc candidate (sources family) :test #'equal))
	do (when (stringp source)
	     (multiple-value-bind (pathname late-p)
		 (find-font-file source patient-p)
	       (cond (late-p
		      (return (values nil t)))
		     ((not (null pathname))
		      (return (make-candidate
			       :pathname pathname
			       :weight (if (bold-p face) 700 400)))))))))

(defun family-candidates (families face patient-p)
  (loop with some-late-p = nil
	for family in families
	for (candidate late-p)
	  = (multiple-value-list (family-candidate family face patient-p))
	unless (null candidate)
	  collect candidate into candidates
	when late-p
	  do (setf some-late-p t)
	finally (return (values candidates some-late-p))))

(defun find-candidates (part generic face patient-p)
  (flet ((same-generic-p (family) (eq (generic family) generic)))
    (ecase part
      (:same-family
       (family-candidates (remove-if-not #'same-generic-p *font-families*)
			  face patient-p))
      (:fontconfig
       (funcall *candidate-source* generic face patient-p))
      (:other-families
       (family-candidates (remove-if #'same-generic-p *font-families*)
			  face patient-p)))))

;;; Return a list of candidates, or true as the second value if they are not
;;; known yet.  Nobody else has to wait while this function does.
(defun ensure-candidates (part generic face patient-p)
  (let ((key (list generic face part))
	(table *candidates*))
    (flet ((known ()
	     (sb-thread:with-recursive-lock (*search-lock*)
	       (gethash key table))))
      (multiple-value-bind (candidates found-p) (known)
	(if found-p
	    candidates
	    (multiple-value-bind (candidates late-p)
		(find-candidates part generic face patient-p)
	      (if late-p
		  (values '() t)
		  (sb-thread:with-recursive-lock (*search-lock*)
		    ;; Another thread can have been faster.
		    (multiple-value-bind (others found-p)
			(gethash key table)
		      (if found-p
			  others
			  (setf (gethash key table) candidates)))))))))))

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
;;; and as a second value its outline, or NIL if it can not be used for CHAR.
;;; Some fonts have an empty glyph for a character that they do not really
;;; have, or only a colored one.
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
	    (values (list font index) outline)))))

;;; Return a list of a font and the index of the glyph for CHAR in it, or NIL
;;; if there is no such font.  If PATIENT-P is false, NIL can also mean that it
;;; is not known yet.  The second value is the outline of the glyph if it had to
;;; be read.
(defun search-glyph (generic face char patient-p)
  (let ((key (list generic face char))
	(table *found-glyphs*))
    (multiple-value-bind (glyph found-p) (gethash key table)
      (if found-p
	  glyph
	  (loop for part in '(:same-family :fontconfig :other-families)
		do (multiple-value-bind (candidates late-p)
		       (ensure-candidates part generic face patient-p)
		     (when late-p
		       (return nil))
		     (multiple-value-bind (glyph outline)
			 (sb-thread:with-recursive-lock (*search-lock*)
			   (loop for candidate in candidates
				 do (multiple-value-bind (found outline)
					(candidate-glyph candidate char)
				      (unless (null found)
					(return (values found outline))))))
		       (unless (null glyph)
			 (return (values (setf (gethash key table) glyph)
					 outline)))))
		finally (return (setf (gethash key table) nil)))))))

(defun forget-found-glyphs ()
  (sb-thread:with-recursive-lock (*search-lock*)
    ;; An outstanding search publishes into the tables it started with.
    (setf *candidates* (make-hash-table :test #'equal)
	  *found-glyphs* (make-hash-table :test #'equal :synchronized t))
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

(defun compute-letter-extent (font)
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
	finally (return (list top bottom))))

(defun letter-extent (font)
  (or (gethash font *letter-extents*)
      (setf (gethash font *letter-extents*)
	    (or (clim3-outline:call-with-open-font
		 (lambda () (compute-letter-extent font)) font)
		(list 0 0)))))

;;; Return the factor for the size of FONT on a line that has the relative
;;; ascent ASCENT and the relative descent DESCENT.
(defun fitting-factor (font ascent descent)
  (destructuring-bind (top bottom) (letter-extent font)
    (min 1
	 (if (> top ascent) (/ ascent top) 1)
	 (if (> bottom descent) (/ descent bottom) 1))))
