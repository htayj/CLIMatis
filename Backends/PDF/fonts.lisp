(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; TrueType fonts.
;;;
;;; The file of a font is a part of the document.  A string in the
;;; document consists of the indices of glyphs in that file.

(defclass font ()
  ((%loader :initarg :loader :reader loader)
   ;; The number of the object that the pages refer to.
   (%object :initarg :object :reader object)
   ;; Maps the index of each glyph that is used to its character.
   (%characters :initform (make-hash-table) :reader characters)))

(defun font-pathname (loader)
  (pathname (zpb-ttf::input-stream loader)))

(defun ensure-font (port loader)
  (ensure-resource (fonts port) (namestring (font-pathname loader))
		   (lambda ()
		     (make-instance 'font
		       :loader loader
		       :object (allocate-object (objects port))))))

;;; Compressing a file takes much longer than anything else.  Keys are the
;;; name of a file and the time when it was written, and a value is a list
;;; of the size and the compressed contents.
(defvar *compressed-files* (make-hash-table :test #'equal :synchronized t))

(defun compressed-file (pathname)
  (let ((key (list (namestring pathname) (file-write-date pathname))))
    (or (gethash key *compressed-files*)
	(setf (gethash key *compressed-files*)
	      (with-open-file (stream pathname
				      :element-type '(unsigned-byte 8))
		(let ((octets (make-array (file-length stream)
					  :element-type '(unsigned-byte 8))))
		  (read-sequence octets stream)
		  (list (length octets) (compress octets))))))))

;;; Return the width of a glyph in thousandths of the size of the font.
(defun glyph-width (loader glyph)
  (/ (* 1000 (zpb-ttf:advance-width glyph)) (zpb-ttf:units/em loader)))

(defun font-name (loader)
  (let ((name (remove-if-not (lambda (character)
			       (and (< (char-code character) 127)
				    (or (alphanumericp character)
					(char= character #\-))))
			     (or (zpb-ttf:postscript-name loader) ""))))
    (if (string= name "") "Unnamed" name)))

;;; Return the data of a stream that maps the indices of glyphs, which have
;;; DIGITS hexadecimal digits, to characters, so that a reader can search and
;;; copy text.
(defun character-map (indices characters &optional (digits 4))
  (with-output-to-string (stream)
    (format stream "/CIDInit /ProcSet findresource begin~%~
		    12 dict begin~%begincmap~%~
		    /CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) ~
		    /Supplement 0 >> def~%~
		    /CMapName /Adobe-Identity-UCS def~%/CMapType 2 def~%~
		    1 begincodespacerange~%<~v,'0x> <~x>~%~
		    endcodespacerange~%"
	    digits 0 (1- (expt 16 digits)))
    ;; A section can not have more than 100 lines.
    (loop while indices
	  do (let ((section (loop repeat 100
				  while indices collect (pop indices))))
	       (format stream "~d beginbfchar~%~
			       ~:{<~v,'0x> <~{~4,'0x~}>~%~}endbfchar~%"
		       (length section)
		       (loop for index in section
			     collect (list digits index
					   (utf-16 (string
						    (gethash index
							     characters))))))))
    (format stream "endcmap~%CMapName currentdict /CMap defineresource pop~%~
		    end~%end")))

;;; Add the objects that describe FONT.  The glyphs that are used must be
;;; known.
(defun define-font (port font)
  (let* ((objects (objects port))
	 (loader (loader font))
	 (name (font-name loader))
	 (indices (sort (loop for index being the hash-keys
				of (characters font)
			      collect index)
			#'<)))
    (flet ((scaled (value)
	     (decimal (/ (* 1000 value) (zpb-ttf:units/em loader)))))
      (destructuring-bind (size compressed)
	  (compressed-file (font-pathname loader))
	(let* ((file (add-compressed-stream objects compressed
					    "/Length1 ~d" size))
	       (descriptor
		 (add-object objects
			     "<< /Type /FontDescriptor /FontName /~a /Flags 4 ~
			      /FontBBox [~{~a~^ ~}] /ItalicAngle ~a ~
			      /Ascent ~a /Descent ~a /CapHeight ~3:*~a~2* ~
			      /StemV 80 /FontFile2 ~d 0 R >>"
			     name
			     (map 'list #'scaled (zpb-ttf:bounding-box loader))
			     (decimal (zpb-ttf:italic-angle loader))
			     (scaled (zpb-ttf:ascender loader))
			     (scaled (zpb-ttf:descender loader))
			     file))
	       (descendant
		 (add-object objects
			     "<< /Type /Font /Subtype /CIDFontType2 ~
			      /BaseFont /~a /CIDSystemInfo << ~
			      /Registry (Adobe) /Ordering (Identity) ~
			      /Supplement 0 >> /FontDescriptor ~d 0 R ~
			      /CIDToGIDMap /Identity ~
			      /W [~:{~d [~a]~:^ ~}] >>"
			     name descriptor
			     (loop for index in indices
				   collect
				   (list index
					 (decimal
					  (glyph-width
					   loader
					   (zpb-ttf:index-glyph
					    index loader)))))))
	       (characters
		 (add-stream objects
			     (string-octets
			      (character-map indices (characters font)))
			     "")))
	  (define-object objects (object font)
	    "<< /Type /Font /Subtype /Type0 /BaseFont /~a ~
	     /Encoding /Identity-H /DescendantFonts [~d 0 R] ~
	     /ToUnicode ~d 0 R >>"
	    name descendant characters))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Painting text.

;;; A string consists of runs.  The glyphs of a run are from the same font,
;;; have the same size, and are on the same line.
(defstruct (glyph-run (:copier nil) (:conc-name run-))
  ;; An instance of FONT or of DRAWN-FONT.
  font size
  ;; Where the first glyph is, relative to the text.
  hpos vpos
  ;; Where the next glyph would be if nothing moved it.
  pen
  ;; In reverse, the elements of an array for the operator TJ, which shows
  ;; glyphs and moves between them.
  (elements '()))

;;; Return the font, the code as a string, and the width in thousandths of
;;; the size, of the glyph that shows CHAR.
(defun glyph-code (port instance glyph char)
  (let ((own (clim3-truetype:glyph glyph)))
    (if (or (null own) (zerop (zpb-ttf:font-index own)))
	(multiple-value-bind (font code width)
	    (drawn-glyph port instance glyph char)
	  (values font (format nil "<~2,'0x>" code) width))
	(let* ((loader (clim3-truetype:font-loader instance))
	       (font (ensure-font port loader))
	       (index (zpb-ttf:font-index own)))
	  (unless (gethash index (characters font))
	    (setf (gethash index (characters font)) char))
	  (values font (format nil "<~4,'0x>" index)
		  (glyph-width loader own))))))

;;; A character that is shown by the glyph before it has a glyph without
;;; anything in it.
(defun hidden-glyph-p (glyph)
  (and (null (clim3-truetype:glyph glyph))
       (not (clim3-fonts:foreign-p glyph))))

;;; Return a list of runs.  The glyphs are where a port that paints pixels has
;;; them, although the width of a glyph is then rounded.
(defun glyph-runs (port instance text)
  (let ((runs '())
	(i 0))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph origin next-pen)
       (declare (ignore next-pen))
       (let ((char (char text i))
	     (hpos (+ origin (clim3-truetype:hshift glyph)))
	     (vpos (clim3-truetype:vshift glyph))
	     (size (if (clim3-fonts:foreign-p glyph)
		       (clim3-truetype:pixel-size glyph)
		       (clim3-truetype:pixel-size instance)))
	     (run (first runs)))
	 (incf i)
	 (unless (hidden-glyph-p glyph)
	   (multiple-value-bind (font code width)
	       (glyph-code port instance glyph
			   (or (clim3-truetype:composed glyph) char))
	     (unless (and (not (null run))
			  (eq font (run-font run))
			  (= size (run-size run))
			  (= vpos (run-vpos run)))
	       (setf run (make-glyph-run :font font :size size
					 :hpos hpos :vpos vpos :pen hpos))
	       (push run runs))
	     (let ((distance (decimal (/ (* 1000 (- (run-pen run) hpos)) size))))
	       (unless (string= distance "0")
		 (push distance (run-elements run))))
	     (push code (run-elements run))
	     (setf (run-pen run) (+ hpos (/ (* size width) 1000)))))))
     instance text)
    (reverse runs)))

;;; Text that is clipped entirely, such as a line that is on another page,
;;; would still be found by a reader that searches the page.
(defun text-visible-p (instance baseline)
  (and (< (- baseline (clim3-fonts:ascent instance)) *vend*)
       (> (+ baseline (clim3-fonts:descent instance) 1) *vstart*)))

(defmethod clim3-ext:paint-text ((port pdf-port) text text-style ink)
  (let* ((instance (clim3-ext:text-style-font port text-style))
	 (baseline (+ *vpos* (* clim3-ext:*scale*
				(clim3:text-style-ascent port text-style)))))
    (cond ((not (typep instance 'clim3-truetype:font-instance))
	   ;; The glyphs only exist as masks.
	   (call-next-method))
	  ((and (plusp (length text)) (text-visible-p instance baseline))
	   (let ((runs (glyph-runs port instance text)))
	     (use-clip port)
	     (use-ink port ink)
	     (dolist (run runs)
	       (emit port "BT /F~d ~a Tf ~a Tm [~{~a~}] TJ ET"
		     (object (run-font run)) (decimal (run-size run))
		     (decimals (list 1 0 0 -1
				     (+ *hpos* (run-hpos run))
				     (+ baseline (run-vpos run))))
		     (loop for (glyph . rest) on (reverse (run-elements run))
			   collect glyph
			   ;; Two adjacent numbers can not occur.
			   when rest collect " "))))))))
