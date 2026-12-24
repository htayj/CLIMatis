(cl:in-package #:clim3-properties)

;;; Text with characters that the font of its style does not have. All fonts are
;;; those of WITH-TEST-FONTS. What a character looks like is known, and it must not
;;; matter what else has been shown.

(defparameter *mixed-characters*
  (concatenate 'string "a gÉf.jW" "漢字かカ。「한"
               (map 'string #'code-char
                    ;; Letters that are too high, an emoji, characters that nobody
                    ;; has, and combining characters.
                    '(#x9b31 #xe000 #x1f600 #xe123 #x4e8c #x301 #x323 #x302 #x327 #xfe0f))))

(define-generator gen-mixed-text () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *mixed-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *mixed-characters*))) :max-length 12)))

(defun combined-p (char)
  (and (find (char-code char) '(#x301 #x323 #x302 #x327 #xfe0f)) t))

(defun mixed-text-pixels (text style scale)
  "What a text with some space around it looks like."
  (clim3:zone-pixels
   (clim3:pile* (clim3:bboard* (clim3:at 10 10 (clim3-text:text text style clim3:+black+)))
                (white-background))
   :width 420 :height 60 :scale scale))

(defun mixed-look (text style)
  (let ((port (make-instance 'test-port)))
    (list (clim3:text-positions port style text)
          (multiple-value-list (clim3:text-ink-extents port style text))
          (mixed-text-pixels text style 1))))

(defun ink-box (pixels)
  "The left, right, top and bottom edge of what is not white, or NIL."
  (let ((rows '()) (columns '()))
    (dotimes (row (array-dimension pixels 0))
      (dotimes (column (array-dimension pixels 1))
        (unless (= #xffffff (ldb (byte 24 0) (aref pixels row column)))
          (push row rows)
          (push column columns))))
    (if (null rows)
        nil
        (list (reduce #'min columns) (1+ (reduce #'max columns))
              (reduce #'min rows) (1+ (reduce #'max rows))))))

(defproperty fallback.measured-like-painted
    ((style (gen-text-style)) (text (gen-mixed-text)))
    (:suite :clim3.properties.fallback)
  (with-test-fonts ()
    (let* ((style (aref *text-styles* style))
           (port (make-instance 'test-port))
           (positions (clim3:text-positions port style text))
           (ascent (clim3:text-style-ascent port style))
           (descent (clim3:text-style-descent port style)))
      (dotimes (i (length positions))
        (holds (= (aref positions i) (clim3:text-width port style (subseq text 0 i)))))
      (holds (apply #'<= 0 (coerce positions 'list)))
      (loop for char across text
            for i from 0
            do (when (combined-p char)
                 (holds (= (aref positions i) (aref positions (1+ i))))))
      (multiple-value-bind (left right top bottom)
          (clim3:text-ink-extents port style text)
        (let ((box (ink-box (mixed-text-pixels text style 1)))
              (hpos (- 10 (min 0 left)))
              (vpos (+ 10 ascent)))
          (holds (equal box (if (= left right)
                                nil
                                (list (+ hpos left) (+ hpos right)
                                      (+ vpos (max top (- ascent)))
                                      (+ vpos (min bottom (1+ descent)))))))
          ;; Some letters of FreeFont are higher than its ascent.
          (clim3-fonts:map-over-glyphs
           (lambda (glyph origin pen)
             (declare (ignore origin pen))
             (when (and (typep glyph 'clim3-truetype:glyph-instance)
                        (or (clim3-fonts:foreign-p glyph)
                            (/= 0 (clim3-truetype:vshift glyph))))
               (let ((edges (clim3-fonts::ink-edges glyph)))
                 (when edges
                   (holds (<= (- ascent) (third edges)))
                   (holds (<= (fourth edges) (1+ descent)))))))
           (clim3-fonts:text-style-to-font style) text))))))

(defproperty fallback.order-of-use-does-not-matter
    ((style (gen-text-style)) (first (gen-mixed-text)) (second (gen-mixed-text)))
    (:suite :clim3.properties.fallback)
  (let ((style (aref *text-styles* style)))
    (holds (equalp (with-test-fonts () (mixed-look first style) (mixed-look second style))
                   (with-test-fonts () (mixed-look second style))))))

(defproperty fallback.widths-are-those-of-the-font
    ((indices (list (gen-integer-in 0 (1- (length *foreign-glyphs*))) :max-length 8))
     (style (gen-integer-in 0 3)))
    (:suite :clim3.properties.fallback)
  "There is no kerning, and the glyphs have the size of the style."
  (with-test-fonts ()
    (let* ((style (aref *text-styles* style))
           (glyphs (loop for index in indices collect (nth index *foreign-glyphs*)))
           (pixel-size (* 100/72 (clim3:size style))))
      (holds (= (clim3:text-width (make-instance 'test-port) style
                                  (map 'string (lambda (glyph) (code-char (first glyph)))
                                       glyphs))
                (loop for (nil width) in glyphs
                      sum (round (* width pixel-size) 1000)))))))

(defproperty fallback.a-font-has-one-size
    ((style (gen-text-style)))
    (:suite :clim3.properties.fallback)
  "A font with letters that are too high is made smaller, with all of its glyphs."
  (with-test-fonts ()
    (let ((font (text-font style)))
      (flet ((size (code)
               (clim3-truetype:pixel-size (clim3-fonts:find-glyph font (code-char code)))))
        (holds (= (size #x9b31) (size #x9f8d) (size #xe000) (size #x1f600)))
        (holds (< (size #x9b31) (size #x6f22)))
        (when (< style 4)
          (holds (= (size #x6f22) (size #x304b)
                    (* 100/72 (clim3:size (aref *text-styles* style))))))))))

(defproperty fallback.the-first-font-is-used
    ((swapped (gen-boolean)) (family (gen-member :sans :serif :fixed)))
    (:suite :clim3.properties.fallback)
  "The families that are registered for the generic family come first, and then the
fonts in the order of the list. The other registered families are the last resort."
  (flet ((font (width) (font-file-octets :cff (list (list #x4e00 width 0 '(:box 0 0 600 600))
                                                    (list 65 width 0 '(:box 0 0 600 600))))))
    (let ((fonts (list (font 500) (font 900))))
      (when swapped (setf fonts (reverse fonts)))
      (with-fonts ((first fonts) (second fonts))
        (let* ((port (make-instance 'test-port))
               (style (clim3:make-text-style family :roman 72))
               (known (clim3:text-width port style "A")))
          (holds (= (if swapped 90 50)
                    (clim3:text-width port style (string (code-char #x4e00)))))
          (holds (not (member known '(50 90))))
          ;; Only FreeSerif has this one.
          (holds (null (clim3-truetype:glyph
                        (clim3-fonts:find-glyph (clim3-fonts:text-style-to-font style)
                                                (code-char #x4e00)))))
          (holds (plusp (clim3:text-width port style (string (code-char #x1d49c))))))))))

;;; Characters that nobody has

(defmacro counting-calls ((count function) &body body)
  "Bind the function COUNT to one that returns how often FUNCTION has been called."
  (alexandria:with-gensyms (calls)
    `(let ((,calls 0))
       (flet ((,count () ,calls))
         (sb-int:encapsulate ',function 'counting-calls
                             (lambda (function &rest arguments)
                               (incf ,calls)
                               (apply function arguments)))
         (unwind-protect (progn ,@body)
           (sb-int:unencapsulate ',function 'counting-calls))))))

(defproperty fallback.looked-for-once
    ((text (gen-mixed-text)) (sizes (list (gen-integer-in 6 9) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.fallback)
  "The list of fonts is only made when a character is missing, and a character is not
looked for again, at whatever size."
  (with-test-fonts ()
    (let ((port (make-instance 'test-port))
          (lists 0))
      (let ((clim3-fonts::*candidate-source*
              (let ((source clim3-fonts::*candidate-source*))
                (lambda (&rest arguments)
                  (incf lists)
                  (apply source arguments)))))
        (flet ((measure (text size)
                 (clim3:text-width port (clim3:make-text-style :sans :roman size) text)))
          (measure "The quick brown fox" 6)
          (holds (zerop lists))
          (measure text 6)
          (counting-calls (calls-so-far clim3-fonts::candidate-glyph)
            (dolist (size sizes) (measure text size))
            (holds (zerop (calls-so-far))))
          (holds (<= lists 1)))))))

(defun missing-glyph-p (style code)
  "True if the glyph for CODE is the box with which the font of STYLE begins."
  (let* ((font (clim3-fonts:text-style-to-font style))
         (glyph (clim3-truetype:glyph (clim3-fonts:find-glyph font (code-char code)))))
    (and glyph (zerop (zpb-ttf:font-index glyph)))))

(defproperty fallback.nobody-has-it
    ((style (gen-integer-in 0 3)) (code (gen-member #x4e8c #x3042 #x1f600 #x10fffd)))
    (:suite :clim3.properties.fallback)
  (with-fonts ()
    (let ((style (aref *text-styles* style)))
      (holds (missing-glyph-p style code))
      (holds (ink-box (mixed-text-pixels (string (code-char code)) style 1)))
      (holds (= (clim3:text-width (make-instance 'test-port) style
                                  (string (code-char code)))
                (clim3:text-width (make-instance 'test-port) style
                                  (string (code-char #x4e8d))))))))

(defun call-with-program (function commands)
  "Call FUNCTION with the name of a program that executes COMMANDS."
  (uiop:with-temporary-file (:pathname pathname :stream stream)
    (format stream "#!/bin/sh~%~A~%" commands)
    :close-stream
    (sb-posix:chmod (namestring pathname) #o700)
    (funcall function (namestring pathname))))

(defproperty fallback.fontconfig-can-fail
    ((commands (gen-member "sleep 20" "exec sleep 20" "exit 1" "kill -9 $$" "yes x"
                           "echo '||||'" "echo 'a|b|TrueType|True|False|zz-'"
                           "trap '' TERM; echo a; sleep 20" "exec >&-; sleep 20"
                           "cat /dev/zero" "head -c 300000 /dev/urandom"
                           nil)))
    (:suite :clim3.properties.fallback :cost :window)
  "Nothing waits much longer than a second, and never twice, and a box is shown."
  (flet ((check (program)
           (with-fonts ()
             (let ((clim3-fonts::*fontconfig-works-p* t)
                   (clim3-fonts::*candidate-source*
                     (lambda (generic face)
                       (declare (ignore generic))
                       (loop for line in (clim3-fonts::fontconfig-lines program)
                             for candidate = (ignore-errors
                                              (clim3-fonts::parse-candidate line face))
                             when candidate collect candidate)))
                   (start (get-internal-real-time)))
               (holds (missing-glyph-p (aref *text-styles* 0) #x4e8c))
               (holds (missing-glyph-p (aref *text-styles* 1) #x4e8c))
               (holds (missing-glyph-p (aref *text-styles* 2) #x4e8c))
               (let ((seconds (/ (- (get-internal-real-time) start)
                                 internal-time-units-per-second)))
                 (holds (< seconds 3) "~D seconds" seconds))))))
    (if (null commands)
        (check "/no/such/program")
        (call-with-program #'check commands))))

(defproperty fallback.found-again-after-a-restart
    ((codes (list (gen-member #x6f22 #x304b #x4e8c) :min-length 1 :max-length 3)))
    (:suite :clim3.properties.fallback)
  "When a saved image starts, the fonts can be in other places."
  (with-test-fonts ()
    (let* ((clim3-fonts::*font-loaders* (make-hash-table :test #'equal))
           (clim3-fonts::*fontconfig-files* clim3-fonts::*fontconfig-files*)
           (clim3-fonts::*fontconfig-works-p* nil)
           (text (map 'string #'code-char codes))
           (style (aref *text-styles* 0))
           (look (mixed-look text style)))
      (let ((clim3-fonts::*candidate-source* (constantly '())))
        (clim3-fonts::forget-installed-fonts)
        (holds clim3-fonts::*fontconfig-works-p*)
        (dolist (code codes)
          (holds (missing-glyph-p style code))))
      (clim3-fonts::forget-installed-fonts)
      (holds (equalp look (mixed-look text style))))
    (holds (member 'clim3-fonts::forget-installed-fonts sb-ext:*init-hooks*))))

;;; Combining characters

(defproperty fallback.accents-are-where-they-belong
    ((style (gen-integer-in 0 3)) (base (gen-member #\a #\W #\g #\É #\x #\漢 #\j))
     (mark (gen-member #x301 #x302 #x323)))
    (:suite :clim3.properties.fallback)
  "An accent does not touch the ink of a letter, unless there is no room for it, and
is close to the middle of it."
  (with-test-fonts ()
    (let* ((style (aref *text-styles* style))
           (font (clim3-fonts:text-style-to-font style))
           (string (coerce (list base (code-char mark)) 'string)))
      (destructuring-bind (glyph accent) (clim3-fonts::cluster-glyphs font string)
        (classify (if (clim3-truetype:composed glyph) :composed :placed))
        (if (clim3-truetype:composed glyph)
            (holds (null (clim3-fonts::ink-edges accent)))
            (destructuring-bind ((left right top bottom)
                                 (accent-left accent-right accent-top accent-bottom))
                (list (clim3-fonts::ink-edges glyph) (clim3-fonts::ink-edges accent))
              (holds (<= (abs (- (+ left right) accent-left accent-right)) 1))
              (if (= mark #x323)
                  (holds (or (> accent-top bottom)
                             (= accent-bottom (1+ (clim3-fonts:descent font)))))
                  (holds (or (< accent-bottom top)
                             (= accent-top (- (clim3-fonts:ascent font))))))))))))

(defproperty fallback.a-letter-with-an-accent-is-one-character
    ((style (gen-integer-in 0 3)))
    (:suite :clim3.properties.fallback)
  "Both ways to write it look the same if the font has the letter."
  (with-test-fonts ()
    (let ((style (aref *text-styles* style)))
      (loop for (composed base mark) in '((#xe9 #\e #x301) (#xca #\E #x302) (#xf1 #\n #x303))
            do (holds (equalp (mixed-text-pixels (string (code-char composed)) style 1)
                              (mixed-text-pixels
                               (coerce (list base (code-char mark)) 'string) style 1)))))))
