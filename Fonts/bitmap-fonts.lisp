(cl:in-package #:clim3-fonts)

;;; A strike is the immutable contents of one horizontal Unicode BDF file.
;;; Keep the bits packed.  Only glyphs actually used by a font get expanded
;;; masks, in the same cache as those of outline fonts.
(defstruct strike ascent depth characters replacement)
(defstruct raster advance left top bits)

(defun bdf-line (stream)
  (string-trim '(#\Space #\Tab #\Return) (read-line stream)))

(defun bdf-fields (stream &optional expected)
  (loop for line = (bdf-line stream)
        for fields = (remove "" (uiop:split-string line :separator '(#\Space #\Tab))
                             :test #'string=)
        when (and fields (not (string= (first fields) "COMMENT")))
          do (when (and expected (not (string= expected (first fields))))
               (error "Expected ~A in ~A, got ~S." expected stream line))
             (return (if expected (rest fields) fields))))

(defun bdf-bits (stream width height)
  (unless (and (<= 0 width 4096) (<= 0 height 4096))
    (error "Invalid BDF glyph size ~Dx~D in ~A." width height stream))
  (let ((bits (make-array (list height width) :element-type 'bit))
        (padded (* 8 (ceiling width 8))))
    (dotimes (row height bits)
      (let ((line (bdf-line stream)))
        (unless (and (= (* 4 (length line)) padded)
                     (every (lambda (c) (digit-char-p c 16)) line))
          (error "Invalid BDF bitmap row ~S in ~A." line stream))
        ;; Rows are padded on the right to a whole number of bytes.
        (dotimes (column width)
          (setf (sbit bits row column)
                (ldb (byte 1 (- 3 (mod column 4)))
                     (digit-char-p (char line (floor column 4)) 16))))))))

(defun read-bdf-character (stream characters)
  (bdf-fields stream "STARTCHAR")
  (let ((code (parse-integer (first (bdf-fields stream "ENCODING")))))
    (bdf-fields stream "SWIDTH")
    (destructuring-bind (advance vertical)
        (mapcar #'parse-integer (bdf-fields stream "DWIDTH"))
      (unless (and (zerop vertical) (not (minusp advance)))
        (error "Not a left-to-right BDF advance in ~A." stream))
      (destructuring-bind (width height left bottom)
          (mapcar #'parse-integer (bdf-fields stream "BBX"))
        (let ((fields (bdf-fields stream)))
          (when (string= (first fields) "ATTRIBUTES")
            (setf fields (bdf-fields stream)))
          (unless (equal fields '("BITMAP"))
            (error "Expected BITMAP in ~A, got ~S." stream fields)))
        (let ((bits (bdf-bits stream width height)))
          (bdf-fields stream "ENDCHAR")
          ;; -1 denotes an unencoded glyph.  Positive BDF y points up;
          ;; the port wants the top edge, measured down from the baseline.
          (when (and (<= 0 code) (< code char-code-limit) (code-char code))
            (setf (gethash (code-char code) characters)
                  (make-raster :advance advance :left left
                               :top (- (+ bottom height)) :bits bits))))))))

(defun read-bdf (pathname)
  (with-open-file (stream pathname :external-format :utf-8)
    (unless (equal (bdf-fields stream "STARTFONT") '("2.1"))
      (error "Expected a BDF 2.1 file: ~A." pathname))
    (let ((characters (make-hash-table)) ascent depth default)
      (loop for (key value) = (bdf-fields stream)
            do (cond ((string= key "FONT_ASCENT") (setf ascent (parse-integer value)))
                     ((string= key "FONT_DESCENT") (setf depth (parse-integer value)))
                     ((string= key "DEFAULT_CHAR") (setf default (parse-integer value)))
                     ((and (string= key "CHARSET_REGISTRY")
                           (not (string-equal value "\"ISO10646\"")))
                      (error "Not a Unicode BDF: ~A." pathname))
                     ((string= key "CHARS")
                      (loop repeat (parse-integer value)
                            do (read-bdf-character stream characters))
                      (bdf-fields stream "ENDFONT")
                      (return))))
      (unless (and ascent depth (<= 0 ascent) (<= 0 depth) (plusp (+ ascent depth)))
        (error "Missing or invalid BDF ascent/descent in ~A." pathname))
      ;; Some strikes specify the line height for unaccented text.  Extend
      ;; it once for the whole strike so that adding an accent to a menu
      ;; label neither clips the ink nor moves the baseline of its peers.
      ;; BBX may include blank margins; only set bits require extra rows.
      (loop for raster being the hash-values of characters
            for bits = (raster-bits raster)
            do (dotimes (row (array-dimension bits 0))
                 (let ((y (+ (raster-top raster) row)))
                   (when (and (or (< y (- ascent)) (>= y depth))
                              (loop for x below (array-dimension bits 1)
                                    thereis (plusp (sbit bits row x))))
                     (setf ascent (max ascent (- y))
                           depth (max depth (1+ y)))))))
      (make-strike :ascent ascent :depth depth :characters characters
                   :replacement (or (and default (<= 0 default) (< default char-code-limit)
                                         (gethash (code-char default) characters))
                                    (gethash (code-char #xfffd) characters)
                                    (gethash #\? characters)
                                    (error "No replacement glyph in ~A." pathname))))))

(defclass bitmap-font ()
  ((%strike :initarg :strike :reader font-strike)
   (%factor :initarg :factor :reader bitmap-factor)
   (%leading :initarg :leading :initform 0 :reader bitmap-leading)
   (%slant-p :initarg :slant-p :initform nil :reader bitmap-slant-p)
   (%known-characters :accessor known-characters)))

(defmethod ascent ((font bitmap-font))
  (* (bitmap-factor font) (strike-ascent (font-strike font))))

(defmethod descent ((font bitmap-font))
  ;; CLIM counts the baseline row separately; BDF counts it in FONT_DESCENT.
  (1- (* (bitmap-factor font)
         (+ (strike-depth (font-strike font)) (bitmap-leading font)))))

(defmethod kerned-p ((font bitmap-font)) nil)

(defmethod glyphs-string ((font bitmap-font))
  (coerce (sort (loop for char being the hash-keys of (strike-characters (font-strike font))
                      collect char)
                #'char<)
          'string))

(defmethod has-character-p ((font bitmap-font) char)
  (nth-value 1 (gethash char (strike-characters (font-strike font)))))

;;; Use the existing mask/advance/shift representation, including support
;;; for composed clusters.  Unlike a rasterized outline, a BDF bounding box
;;; can include empty margins (and the entire cell for a space).
(defclass bitmap-glyph (clim3-truetype:glyph-instance) ())

(defmethod glyph-ink-bounds ((glyph bitmap-glyph))
  (clim3-truetype:ink-bounds (glyph-mask glyph)))

(defun magnified-mask (bits factor)
  (destructuring-bind (height width) (array-dimensions bits)
    (let ((mask (make-array (list (* height factor) (* width factor))
                            :element-type 'double-float)))
      (dotimes (row (* height factor) mask)
        (dotimes (column (* width factor))
          (setf (aref mask row column)
                (if (zerop (sbit bits (floor row factor) (floor column factor)))
                    0d0 1d0)))))))

;;; Shear the native rows before magnification. Keep the baseline fixed
;;; and allow the top of a letter to overhang the next cell.
(defun slanted-bits (raster)
  (let ((bits (raster-bits raster))
        (baseline (- (raster-top raster))))
    (destructuring-bind (height width) (array-dimensions bits)
      (let* ((left (round (- baseline (1- height)) 5))
             (right (round baseline 5))
             (result (make-array (list height (+ width (- right left)))
                                 :element-type 'bit :initial-element 0)))
        (dotimes (row height)
          (let ((shift (- (round (- baseline row) 5) left)))
            (dotimes (column width)
              (setf (sbit result row (+ shift column)) (sbit bits row column)))))
        (values result (+ left (raster-left raster)))))))

(defmethod make-glyph ((font bitmap-font) char)
  (let* ((strike (font-strike font))
         (factor (bitmap-factor font))
         (raster (or (gethash char (strike-characters strike))
                     (when (clim3-characters:default-ignorable-p char)
                       (return-from make-glyph (empty-glyph)))
                     (strike-replacement strike))))
    (multiple-value-bind (bits left)
        (if (bitmap-slant-p font)
            (slanted-bits raster)
            (values (raster-bits raster) (raster-left raster)))
      (make-instance 'bitmap-glyph
        :advance-width (* factor (raster-advance raster))
        :x-offset (* factor left)
        :y-offset (* factor (raster-top raster))
        :mask (magnified-mask bits factor)))))

(defun bitmap-source (strike size &key (leading 0) slant-p)
  (lambda (requested-size)
    (make-instance 'bitmap-font :strike strike :leading leading :slant-p slant-p
                   :factor (max 1 (floor (+ 1/2 (/ requested-size size)))))))

(defun register-bitmap-font-family (name &key generic files (size 12))
  "Register (FACE PATHNAME) pairs for Unicode BDF 2.1 strikes at SIZE points.
The nearest positive integer magnification includes the port scale. Missing
characters use DEFAULT_CHAR, then U+FFFD or ?, never an antialiased outline."
  (check-type size (real (0)))
  (check-type files cons)
  ;; Read all the strikes before publishing the family.  A running image
  ;; need not keep any files open or find them again after a restart.
  (let ((strikes (make-hash-table :test #'equal)))
    (register-font-family name :generic generic
      :files (loop for (face pathname) in files
                   for strike = (or (gethash pathname strikes)
                                    (setf (gethash pathname strikes) (read-bdf pathname)))
                   collect (list face (bitmap-source strike size))))))

(defun bundled-strike-path (file)
  (asdf:system-relative-pathname "clim3-fonts" (concatenate 'string "Bitmap/" file)))

(defun register-bundled-strikes (name generic roman bold slanted bold-slanted)
  (register-bitmap-font-family name :generic generic
    :files (loop for face in '(:roman :bold :italic (:bold :italic))
                 for file in (list roman bold slanted bold-slanted)
                 collect (list face (bundled-strike-path file)))))

;;; Share the three immutable Misc Fixed strikes. Only Screen synthesizes
;;; the missing combined face; Fixed continues to use upright bold.
(let ((roman (read-bdf (bundled-strike-path "8x13.bdf")))
      (bold (read-bdf (bundled-strike-path "8x13B.bdf")))
      (oblique (read-bdf (bundled-strike-path "8x13O.bdf"))))
  (flet ((register (name leading slant-p)
           (register-font-family name :generic :fixed
             :files (list (list :roman (bitmap-source roman 12 :leading leading))
                          (list :bold (bitmap-source bold 12 :leading leading))
                          (list :italic (bitmap-source oblique 12 :leading leading))
                          (list '(:bold :italic)
                                (bitmap-source bold 12 :leading leading :slant-p slant-p))))))
    (register "CLIM3 Fixed" 0 nil)
    (register "CLIM3 Screen" 1 t)))
(register-bundled-strikes "CLIM3 Sans" :sans
                          "helvR14.bdf" "helvB14.bdf" "helvO14.bdf" "helvBO14.bdf")
(register-bundled-strikes "CLIM3 Serif" :serif
                          "timR14.bdf" "timB14.bdf" "timI14.bdf" "timBI14.bdf")
