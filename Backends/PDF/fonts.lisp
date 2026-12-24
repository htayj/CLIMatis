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

;;; Return the data of a stream that maps the indices of glyphs to
;;; characters, so that a reader can search and copy text.
(defun character-map (indices characters)
  (with-output-to-string (stream)
    (format stream "/CIDInit /ProcSet findresource begin~%~
		    12 dict begin~%begincmap~%~
		    /CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) ~
		    /Supplement 0 >> def~%~
		    /CMapName /Adobe-Identity-UCS def~%/CMapType 2 def~%~
		    1 begincodespacerange~%<0000> <FFFF>~%~
		    endcodespacerange~%")
    ;; A section can not have more than 100 lines.
    (loop while indices
	  do (let ((section (loop repeat 100
				  while indices collect (pop indices))))
	       (format stream "~d beginbfchar~%~
			       ~:{<~4,'0x> <~{~4,'0x~}>~%~}endbfchar~%"
		       (length section)
		       (loop for index in section
			     collect (list index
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

;;; Return the elements of an array for the operator TJ, which shows
;;; glyphs and moves between them.  The glyphs are where a port that paints
;;; pixels has them, although the width of a glyph is then rounded.
(defun positioned-glyphs (font instance size text)
  (let ((loader (loader font))
	(pen 0)
	(i 0)
	(result '()))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph-instance origin next-pen)
       (declare (ignore glyph-instance next-pen))
       (let* ((character (char text i))
	      (glyph (zpb-ttf:find-glyph character loader))
	      (index (zpb-ttf:font-index glyph))
	      (distance (/ (* 1000 (- pen origin)) size)))
	 (incf i)
	 (unless (gethash index (characters font))
	   (setf (gethash index (characters font)) character))
	 (unless (string= (decimal distance) "0")
	   (push (decimal distance) result))
	 (push (format nil "<~4,'0x>" index) result)
	 (setf pen (+ origin (/ (* size (glyph-width loader glyph)) 1000)))))
     instance text)
    (nreverse result)))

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
	   (let* ((font (ensure-font port (clim3-truetype:font-loader instance)))
		  (size (clim3-truetype:pixel-size instance))
		  (glyphs (positioned-glyphs font instance size text)))
	     (use-clip port)
	     (use-ink port ink)
	     (emit port "BT /F~d ~a Tf ~a Tm [~{~a~}] TJ ET"
		   (object font) (decimal size)
		   (decimals (list 1 0 0 -1 *hpos* baseline))
		   (loop for (glyph . rest) on glyphs
			 collect glyph
			 ;; Two adjacent numbers can not occur.
			 when rest collect " ")))))))
