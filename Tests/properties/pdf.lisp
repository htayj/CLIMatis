(cl:in-package #:clim3-properties)

;;; What a PDF file shows and says is found out by the programs of Poppler.

(defun pdf-program (name &rest arguments)
  (uiop:run-program (cons name arguments) :output :string :error-output :output))

(defmacro with-pdf ((pathname port &rest arguments) print &body body)
  "Bind PATHNAME to a file with a document that PRINT makes with PORT."
  `(uiop:with-temporary-file (:pathname ,pathname :type "pdf")
     (clim3-pdf:with-document (,port ,pathname ,@arguments) ,print)
     ,@body))

(defun pdf-rendering (pathname page &optional (program "pdftocairo"))
  "The pixels of PAGE, 16 for each square point. The program pdftoppm would
move the glyphs of small text."
  (uiop:with-temporary-file (:pathname output :type "png")
    (pdf-program program "-r" "288" "-png" "-singlefile"
                 "-f" (princ-to-string page) "-l" (princ-to-string page)
                 (namestring pathname)
                 (namestring (make-pathname :type nil :defaults output)))
    (clim3:read-image output)))

(defun reduced-rendering (rendering function)
  "Call FUNCTION with the first row and the first column of each square point,
and return an array of the results."
  (destructuring-bind (height width) (array-dimensions rendering)
    (let ((result (make-array (list (floor height 4) (floor width 4))
                              :element-type '(unsigned-byte 32))))
      (dotimes (row (array-dimension result 0) result)
        (dotimes (column (array-dimension result 1))
          (setf (aref result row column)
                (funcall function (* 4 row) (* 4 column))))))))

(defun pdf-pixels (pathname page)
  "The color inside each square point of PAGE."
  (let ((rendering (pdf-rendering pathname page)))
    (reduced-rendering rendering
                       (lambda (row column)
                         (ldb (byte 24 0) (aref rendering (+ row 2) (+ column 2)))))))

(defun pdf-mean-pixels (pathname page)
  "The mean color of each square point of PAGE."
  (let ((rendering (pdf-rendering pathname page)))
    (reduced-rendering
     rendering
     (lambda (row column)
       (loop with result = 0
             for shift in '(0 8 16)
             do (setf (ldb (byte 8 shift) result)
                      (round (loop for i below 16
                                   sum (ldb (byte 8 shift)
                                            (aref rendering (+ row (floor i 4))
                                                  (+ column (mod i 4)))))
                             16))
             finally (return result))))))

(5am:def-test pdf.characters-sharing-a-glyph (:suite :clim3.properties.pdf)
  (let* ((port (make-instance 'clim3-pdf:pdf-port))
         (style (clim3:make-text-style "FreeSans" :roman 12))
         (font (clim3-fonts:text-style-to-font style))
         (glyph (clim3-fonts::find-glyph font #\A)))
    (loop for char in (list #\A (code-char #x391) #\A)
          do (multiple-value-bind (resource code)
                 (clim3-pdf::glyph-code port font glyph char)
               (let ((index (parse-integer code :start 1 :end (1- (length code)) :radix 16)))
                 (5am:is (eql char (gethash index (clim3-pdf::characters resource)))))))))

(defun pdf-text (pathname)
  (uiop:run-program (list "pdftotext" "-layout" (namestring pathname) "-")
                    :output :string :external-format :utf-8))

(defun text-lines (text)
  "The lines of TEXT without spaces around them. Empty lines are left out."
  (remove "" (mapcar (lambda (line) (string-trim " " (remove #\Page line)))
                     (uiop:split-string text :separator '(#\Newline #\Page)))
          :test #'string=))

(5am:def-test pdf.clipped-lines-do-not-add-pages (:suite :clim3.properties.pdf)
  (let ((zone (clim3:brick 80 20 (clim3:paragraph (format nil "one~%two~%three~%four")))))
    (flexi-streams:with-output-to-sequence (stream)
      (clim3-pdf:with-document (port stream :paper '(100 40) :margin 5 :scale 1)
        (clim3-pdf:print-pages zone port)
        (5am:is (= 1 (length (clim3-pdf::pages port))))))))

(defproperty pdf.pages-show-what-the-screen-shows
    ((descriptor (gen-zone)) (width (gen-integer-in 1 60)) (height (gen-integer-in 1 60)))
    (:suite :clim3.properties.pdf :cost :window)
  (with-connected-zone (zone port entry descriptor width height)
    (with-pdf (pathname pdf :paper (list width height) :margin 0 :scale 1)
        (clim3-pdf:print-page zone pdf)
      (holds (all-close-p (shown-pixels entry) (pdf-pixels pathname 1)
                          (+ 1 (descriptor-layers descriptor)))
             "at ~S" (first-difference (shown-pixels entry) (pdf-pixels pathname 1)))
      (holds (eq port (clim3-ext:parent zone))))))

(defun mean-difference (a b &optional (c a))
  "The mean difference between the components of the pixels that differ from
white in A, B or C. Everything between A and C is as good as A. Less than 8
pixels count as 8, because a figure that covers a small part of a pixel has only
a few samples."
  (let ((sum 0) (count 0))
    (dotimes (i (array-total-size a) (/ sum (max 8 count)))
      (let ((x (row-major-aref a i)) (y (row-major-aref b i)) (z (row-major-aref c i)))
        (unless (= x y z #xffffff)
          (incf count)
          (loop for shift in '(0 8 16)
                do (flet ((component (pixel) (ldb (byte 8 shift) pixel)))
                     (let ((low (min (component x) (component z)))
                           (high (max (component x) (component z))))
                       (incf sum (/ (max 0 (- low (component y)) (- (component y) high))
                                    3))))))))))

(defun pixels-on-white (zone)
  "What ZONE looks like on white. It is 60 pixels wide and high."
  (let ((screen (clim3:zone-pixels (clim3:pile* zone (white-background))
                                   :width 60 :height 60)))
    (dotimes (i (array-total-size screen) screen)
      (setf (row-major-aref screen i) (ldb (byte 24 0) (row-major-aref screen i))))))

(defun check-same-on-paper (make-zone tolerance
                            &optional (pixels #'pdf-mean-pixels) other)
  "MAKE-ZONE returns a new zone, which is 60 pixels wide and high. If there are the
pixels OTHER, everything between it and them is right."
  (let ((screen (pixels-on-white (funcall make-zone))))
    (with-pdf (pathname pdf :paper '(60 60) :margin 0 :scale 1)
        (clim3-pdf:print-page (funcall make-zone) pdf)
      (holds (<= (mean-difference screen (funcall pixels pathname 1) (or other screen)) tolerance)))))

(defun comparable-style (style descriptor)
  "A style like STYLE for which what a figure looks like does not depend on the
reader. A curve is thinner than its radius, and no dash begins where a line turns
back."
  (destructuring-bind (thickness dashes &rest rest) style
    (destructuring-bind (kind first &rest others) descriptor
      (declare (ignore others))
      (list* (if (member kind '(:line :polyline :polygon :arrow))
                 thickness
                 (min thickness 4))
             (if (and (eq kind :polygon) (< (length first) 3)) nil dashes)
             rest))))

(5am:def-test pdf.fitting-a-wide-page (:suite :clim3.properties.pdf)
  (with-pdf (pathname port :paper '(100 100) :margin 5 :scale 1)
      (clim3-pdf:print-page (clim3:rectangle 0 0 1000000 100000) port)
    (let ((pixels (pdf-pixels pathname 1)))
      (5am:is (= #x000000 (aref pixels 8 94)))
      (5am:is (= #xffffff (aref pixels 8 96))))))

(defproperty pdf.figures-look-the-same
    ((descriptor (gen-figure)) (style (gen-style)) (filled (gen-boolean)))
    (:suite :clim3.properties.pdf :cost :window)
  (check-same-on-paper
   (lambda ()
     (clim3:brick 60 60 (clim3:bboard* (descriptor-figure descriptor (comparable-style style descriptor) filled))))
   8))

;;; Gadgets with shaded edges are paths and gradients on paper.

(defparameter *shaded-zones*
  '(clim3-gadgets:raise clim3-gadgets:sink
    clim3-gadgets-default::vbar clim3-gadgets-default::hbar
    clim3-gadgets-default::vditch clim3-gadgets-default::hditch))

(defun shaded-zone (class width height)
  (clim3:brick width height (make-instance class)))

(defproperty pdf.shaded-zones-look-the-same
    ((class (apply #'gen-member *shaded-zones*))
     (width (gen-integer-in 0 60)) (height (gen-integer-in 0 60))
     (color (gen-integer-in 0 5)))
    (:suite :clim3.properties.pdf :cost :window)
  (check-same-on-paper
   (lambda ()
     (let ((background (clim3:opaque (zone-color color))))
       (setf (clim3:depth background) 100)
       (clim3:brick 60 60 (clim3:pile*
                           (clim3:bboard* (shaded-zone class width height))
                           background))))
   4))

(defproperty pdf.shaded-zones-are-short
    ((class (apply #'gen-member *shaded-zones*))
     (width (gen-integer-in 0 200)) (height (gen-integer-in 0 200))
     (factor (gen-member 1/2 1 3)))
    (:suite :clim3.properties.pdf)
  "The size of a document does not depend on how large they are."
  (let ((octets (flexi-streams:with-output-to-sequence (stream)
                  (clim3-pdf:with-document (port stream)
                    (clim3-pdf:print-page
                     (clim3:scaled factor
                                   (clim3:vbox (loop repeat 10
                                                     collect (shaded-zone class width height))))
                     port)))))
    (holds (< (length octets) 5000))))

;;; A scaled zone is printed as large as the zone itself is when the document has
;;; that scale, and the scale of a window makes no difference. That is only exact
;;; for shapes: the sizes of text are rounded to units, and hatches and bars are
;;; finer when there are more pixels.

(defun shapes-to-print ()
  (clim3:brick 110 90 (clim3:bboard*
                       (clim3:circle 25 35 9 :filled nil)
                       (clim3:line 2 50 40 47)
                       (clim3:rectangle 2 53 30 70
                                        :line-style (clim3:line-style :dashes '(3 2))
                                        :filled nil)
                       (clim3:at 50 3 (clim3:image (colorful-image 7 5)))
                       (clim3:at 57 55 (clim3:brick 20 15 (clim3:opaque clim3:+red+)))
                       (clim3:at 80 55 (clim3:brick 20 15 (clim3-gadgets::framed
                                                           (clim3:sponge)))))))

(defun printed-pixels (zone &optional (scale 1))
  (with-pdf (pathname pdf :paper '(240 200) :margin 0 :scale scale)
      (clim3-pdf:print-page zone pdf)
    (pdf-mean-pixels pathname 1)))

(defproperty pdf.scaled-zones-have-the-scale-of-a-document
    ((factor (gen-member 1/2 3/4 5/4 3/2 2)))
    (:suite :clim3.properties.pdf :cost :window)
  (holds (<= (mean-difference
              (printed-pixels (clim3:scaled factor (shapes-to-print)))
              (printed-pixels (shapes-to-print) factor))
             2)))

(defproperty pdf.scaled-zones-look-the-same ((factor (gen-integer-in 1 2)))
    (:suite :clim3.properties.pdf :cost :window)
  (flet ((zone ()
           (clim3:brick 240 200 (clim3:pile* (clim3:bboard* (clim3:scaled factor (sampler-zone)))
                                             (white-background)))))
    (let ((screen (window-pixels (zone) 240 200)))
      (holds (<= (mean-difference screen (printed-pixels (zone))) 12)))))

(defproperty pdf.the-scale-of-the-window-is-not-printed ((scale (gen-scale-factor)))
    (:suite :clim3.properties.pdf :cost :window)
  (flet ((printed (scale)
           (let ((zone (shapes-to-print))
                 (port (make-instance 'test-port :scale scale)))
             (clim3:connect zone port)
             (prog1 (printed-pixels zone)
               (holds (= scale (clim3-ext:scale zone)))
               (clim3:disconnect zone port)))))
    (holds (<= (mean-difference (printed scale) (printed 1)) 2))))

(defproperty pdf.readers-agree-on-dashes
    ((dashes (list (gen-integer-in 1 9) :min-length 1 :max-length 5))
     (phase (gen-integer-in 0 60)))
    (:suite :clim3.properties.pdf :cost :window)
  "The programs of Poppler do not share the code that paints lines."
  (with-pdf (pathname port :paper '(60 20) :margin 0 :scale 1)
      (clim3-pdf:print-page
       (clim3:brick 60 20 (clim3:bboard*
                           (clim3:line 0 10 60 10
                                       :line-style (clim3:line-style
                                                    :thickness 6 :dashes dashes
                                                    :dash-phase phase))))
       port)
    (let ((a (pdf-rendering pathname 1 "pdftocairo"))
          (b (pdf-rendering pathname 1 "pdftoppm")))
      (loop for column from 2 below 240 by 4
            do (holds (close-pixels-p (aref a 40 column) (aref b 40 column) 2))))))

(defproperty pdf.tiles-look-the-same
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9))
     (left (gen-integer-in 0 20)) (top (gen-integer-in 0 20))
     (hpos (gen-integer-in 0 9)) (vpos (gen-integer-in 0 9)) (masked (gen-boolean)))
    (:suite :clim3.properties.pdf :cost :window)
  (let ((tile (clim3:tile (random-image width height) :hpos hpos :vpos vpos))
        (mask (make-array '(30 35) :element-type 'double-float :initial-element 1d0)))
    (check-same-on-paper
     (lambda ()
       (let ((zone (clim3:brick 35 30 (if masked
                                          (clim3:masked tile mask)
                                          (clim3:opaque tile)))))
         (setf (clim3:hpos zone) left (clim3:vpos zone) top)
         (clim3:brick 60 60 (clim3:bboard* zone))))
     1 #'pdf-pixels)))

(defparameter *printed-words*
  '("Wave" "fjord" "Tavern" "(a)" "b\\c" "1,234.5" "äöü" "λx" "<<end>>" "50%" "in"))

(define-generator gen-printed-line () #'listp
  (list (apply #'gen-member *printed-words*) :min-length 1 :max-length 5))

(defun printed-line (words)
  (format nil "~{~A~^ ~}" words))

(defun printed-text (words size)
  (clim3-text:text (printed-line words)
                   (clim3:make-text-style (if (evenp size) :sans :serif) :roman size)
                   clim3:+black+))

(5am:def-test pdf.bitmap-text-uses-the-mask-path (:suite :clim3.properties.pdf)
  ;; Bitmap instances have no TrueType loader.  Exercise the generic mask
  ;; painter with fixed and proportional advances, overhangs and accents.
  (labels ((label-at (y family face text)
             (clim3:at 3 y (clim3-text:text text (clim3:text-style :bitmap family face 12)
                                            clim3:+black+)))
           (zone ()
             (clim3:brick 60 60
               (clim3:bboard* (label-at 0 :fixed :bold "Menu")
                              (label-at 14 :sans :oblique "jW")
                              (label-at 36 :serif :roman "ÉǺỵ")))))
    (let ((screen (pixels-on-white (zone))))
      (with-pdf (pathname port :paper '(60 60) :margin 0 :scale 1)
          (clim3-pdf:print-page (zone) port)
        ;; Compare coverage at pixel centers, allowing the reader to filter
        ;; images when rasterizing the page at four samples per axis.
        (let ((paper (pdf-pixels pathname 1)))
          (5am:is (not (null (ink-box screen))))
          (5am:is (equal (array-dimensions screen) (array-dimensions paper)))
          (5am:is (zerop (loop for i below (array-total-size screen)
                               count (not (eq (zerop (row-major-aref screen i))
                                              (< (row-major-aref paper i) #x808080)))))))))))

(defproperty pdf.text-looks-the-same
    ((words (gen-printed-line)) (size (gen-integer-in 6 20)))
    (:suite :clim3.properties.pdf :cost :window)
  (check-same-on-paper
   (lambda ()
     (clim3:brick 60 60 (clim3:top-left
                         (clim3:brick 55 40 (clim3:bboard* (printed-text words size))))))
   8))

(defproperty pdf.text-can-be-extracted
    ((lines (list (gen-printed-line) :min-length 1 :max-length 12))
     (size (gen-integer-in 6 20)) (height (gen-integer-in 28 200)))
    (:suite :clim3.properties.pdf :cost :window)
  "The lines are in order, and none of them is lost between two pages. No word
has only one character, because Poppler would join several of these."
  (with-pdf (pathname port :paper (list 595 height) :margin 10)
      (clim3-pdf:print-pages
       (clim3:vbox (loop for words in lines collect (printed-text words size))) port)
    (holds (equal (mapcar #'printed-line lines)
                  (loop for line in (text-lines (pdf-text pathname))
                        collect (printed-line (remove "" (uiop:split-string line)
                                                      :test #'string=)))))))

;;; Glyphs from other fonts are drawn by the document itself.

(defun mixed-printed-text (text size)
  (clim3-text:text text (clim3:make-text-style (if (evenp size) :sans :serif) :roman size)
                   clim3:+black+))

(defun mixed-text-zone (text size)
  (clim3:brick 60 60 (clim3:top-left
                      (clim3:brick 55 40 (clim3:bboard* (mixed-printed-text text size))))))

(defun text-with-one-mark (text index)
  "TEXT without combining characters, except for number INDEX of each letter."
  (let ((count 0))
    (remove-if (lambda (char)
                 (cond ((combined-p char)
                        (incf count)
                        (/= count (1+ index)))
                       (t
                        (setf count 0)
                        nil)))
               text)))

(defun pixels-with-single-marks (text size)
  "The darkest pixels of all pictures of TEXT with a single mark for each letter."
  (let ((result (pixels-on-white (mixed-text-zone (text-with-one-mark text 0) size))))
    (loop for index from 1 below (count-if #'combined-p text)
          for pixels = (pixels-on-white (mixed-text-zone (text-with-one-mark text index) size))
          do (dotimes (i (array-total-size result))
               (loop for shift in '(0 8 16)
                     for byte = (byte 8 shift)
                     do (setf (ldb byte (row-major-aref result i))
                              (min (ldb byte (row-major-aref result i))
                                   (ldb byte (row-major-aref pixels i)))))))
    result))

(defproperty pdf.mixed-text-looks-the-same
    ((text (gen-mixed-text)) (size (gen-integer-in 6 20)))
    (:suite :clim3.properties.pdf :cost :window)
  "Where a letter has several marks on top of each other, their edges are painted
several times. That is darker with the pixels of the screen than with the finer ones of
the paper, where it is almost as if the darkest mark were alone."
  (with-test-fonts ()
    (check-same-on-paper (lambda () (mixed-text-zone text size))
                         8 #'pdf-mean-pixels (pixels-with-single-marks text size))))

(defparameter *mixed-words*
  (list* "Wave" "漢字" "かな" "語text" "fj한" "「カ」" "end。"
         (map 'list (lambda (code) (format nil "a~Cb" (code-char code)))
              ;; Nobody has the last one.
              '(#x1f600 #xe000 #x9b31 #x4e8c))))

(defproperty pdf.mixed-text-can-be-extracted
    ((lines (list (list (apply #'gen-member *mixed-words*) :min-length 1 :max-length 5)
                  :min-length 1 :max-length 8))
     (accent (gen-boolean)))
    (:suite :clim3.properties.pdf :cost :window)
  "Also the characters that are shown as a box. An accent that has been composed with
its letter comes back as a single character."
  (with-test-fonts ()
    (let ((lines (if accent (cons (list "cafe" (format nil "e~Ca" (code-char #x301))) lines)
                     lines)))
      (with-pdf (pathname port :paper '(595 400) :margin 10)
          (clim3-pdf:print-pages
           (clim3:vbox (loop for words in lines
                             collect (mixed-printed-text (printed-line words) 12)))
           port)
        (holds (equal (loop for words in lines
                            collect (remove #\Space
                                            (sb-unicode:normalize-string
                                             (printed-line words) :nfc)))
                      (loop for line in (text-lines (pdf-text pathname))
                            collect (remove #\Space line))))))))

(defproperty pdf.late-fonts-are-waited-for
    ((window-p (gen-boolean)) (answer (gen-member 3/10 1/2)))
    (:suite :clim3.properties.pdf :cost :window)
  "ANSWER is when the program answers. The display waits for a tenth of a second. The
zone can already be in a window with boxes."
  (flet ((make-zone ()
           (clim3:wrap (clim3:brick 180 80 (clim3:top-left
                                            (mixed-printed-text "a漢字b" 20))))))
    (call-with-late-font
     (lambda (processes)
       (let ((zone (make-zone)) (port (make-instance 'test-port)))
         (when window-p
           (clim3:connect zone port))
         (with-pdf (pathname pdf :paper '(200 100) :margin 10 :scale 1)
             (clim3-pdf:print-page zone pdf)
           (holds (string= "a漢字b" (remove #\Space (first (text-lines (pdf-text pathname))))))
           (holds (= 1 (length (funcall processes))))
           (let ((late (pdf-pixels pathname 1)))
             (holds (wait-for-all-answers 5))
             (clim3-fonts:font-generation)
             (with-pdf (pathname pdf :paper '(200 100) :margin 10 :scale 1)
                 (clim3-pdf:print-page (make-zone) pdf)
               (holds (equalp late (pdf-pixels pathname 1))))))))
     answer :short-wait 1/10)))

(defproperty pdf.many-drawn-glyphs-are-extracted ((count (gen-integer-in 1 600)))
    (:suite :clim3.properties.pdf :cost :window)
  "A font of this kind has at most 256 glyphs, so there are several."
  (let ((codes (loop for i from 0 below count collect (+ #x4e00 i))))
    (with-fonts ((cff-font (loop for code in codes
                                 collect (list code 1000 0
                                               (list :box 60 0 (+ 60 (* 6 (mod code 100))) 600)))))
      (with-pdf (pathname port :paper '(595 800) :margin 10)
          (clim3-pdf:print-page
           (clim3:paragraph (map 'string #'code-char codes)) port)
        (holds (string= (remove-if (lambda (char) (< (char-code char) 128))
                                   (pdf-text pathname))
                        (map 'string #'code-char codes)))))))

;;; The syntax

(defun file-octets (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun search-octets (string octets &rest arguments)
  (apply #'search (map 'vector #'char-code string) octets arguments))

(defun octets-string (octets start end)
  (map 'string #'code-char (subseq octets start (min end (length octets)))))

(defproperty pdf.the-table-of-positions-is-right
    ((descriptor (gen-zone)) (pages (gen-integer-in 1 4)))
    (:suite :clim3.properties.pdf)
  (let* ((zone (with-zone-registry () (clim3:wrap (build-zone descriptor))))
         (octets (flexi-streams:with-output-to-sequence (stream)
                   (clim3-pdf:with-document (port stream :title "(ü")
                     (loop repeat pages do (clim3-pdf:print-page zone port)))))
         (start (search-octets "startxref" octets :from-end t))
         (table (parse-integer (octets-string octets (+ start 10) (+ start 30))
                               :junk-allowed t))
         (count-start (+ table (length (format nil "xref~%0 ")))))
    (holds (null (clim3-ext:parent zone)))
    (holds (string= "xref" (octets-string octets table (+ table 4))))
    (multiple-value-bind (count end)
        (parse-integer (octets-string octets count-start (+ count-start 10))
                       :junk-allowed t)
      (loop for number from 1 below count
            for line = (+ count-start end 1 (* 20 number))
            for position = (parse-integer (octets-string octets line (+ line 10)))
            for header = (format nil "~D 0 obj" number)
            do (holds (string= header
                               (octets-string octets position
                                              (+ position (length header)))))
               (holds (string= (format nil " 00000 n ~%")
                               (octets-string octets (+ line 10) (+ line 20))))))))

(defproperty pdf.decimals-are-close ((value (gen-rational)) (scale (gen-integer-in 1 100000)))
    (:suite :clim3.properties.pdf)
  (let* ((number (/ value scale))
         (string (clim3-pdf::decimal number))
         (point (position #\. string)))
    (holds (every (lambda (character) (find character "-.0123456789")) string))
    (holds (not (string= string "-0")))
    (holds (<= (abs (- (abs number)
                       (/ (parse-integer (remove #\- (remove #\. string)))
                          (expt 10 (if point (- (length string) point 1) 0)))))
               1/20000))))

;;; Pages

(defproperty pdf.pages-end-between-rows
    ((heights (list (gen-integer-in 0 50) :max-length 20)) (height (gen-integer-in 1 60))
     (nested (gen-boolean)))
    (:suite :clim3.properties.pdf)
  (let* ((rows (loop for row in heights collect (clim3:brick 5 row)))
         (zone (if nested
                   (clim3:border 3 (clim3:vbox*
                                    (clim3:vbox (subseq rows 0 (floor (length rows) 2)))
                                    (clim3:vbox (subseq rows (floor (length rows) 2)))))
                   (clim3:vbox rows)))
         (parts nil)
         (start (if nested 3 0)))
    (clim3:zone-pixels zone)
    (setf parts (clim3-pdf:paginate zone height))
    (loop for (top bottom) in parts
          do (holds (<= 0 (- bottom top) height)))
    (holds (= 0 (first (first parts))))
    (holds (= (clim3:height zone) (second (first (last parts)))))
    (loop for ((nil bottom) (top nil)) on parts
          while top
          do (holds (= bottom top)))
    (loop for row in heights
          do (let ((end (+ start row)))
               (when (plusp row)
                 (holds (if (<= row height)
                            (some (lambda (part) (<= (first part) start end (second part)))
                                  parts)
                            (= row (loop for (top bottom) in parts
                                         sum (max 0 (- (min bottom end) (max top start))))))))
               (setf start end)))))

(defproperty pdf.large-zones-are-reduced
    ((width (gen-integer-in 1 200)) (height (gen-integer-in 1 200)))
    (:suite :clim3.properties.pdf :cost :window)
  (with-pdf (pathname port :paper '(100 80) :margin 10 :scale 1)
      (clim3-pdf:print-page (clim3:brick width height (clim3:opaque clim3:+red+)) port)
    (let ((factor (min 1 (/ 80 width) (/ 60 height)))
          (pixels (pdf-pixels pathname 1)))
      (dotimes (row 80)
        (dotimes (column 100)
          (when (or (< row 10) (< column 10)
                    (> row (+ 10 (* factor height))) (> column (+ 10 (* factor width))))
            (holds (= #xffffff (aref pixels row column))))
          (when (and (<= 10 row (+ 8 (* factor height)))
                     (<= 10 column (+ 8 (* factor width))))
            (holds (= #xff0000 (aref pixels row column)))))))))

(defproperty pdf.nothing-is-written-without-pages ((exit (gen-boolean)))
    (:suite :clim3.properties.pdf)
  (let ((pathname (merge-pathnames (format nil "clim3-no-pages-~D.pdf" (random (expt 2 60)))
                                   (uiop:temporary-directory))))
    (if exit
        (catch 'exit
          (clim3-pdf:with-document (port pathname)
            (clim3-pdf:print-page (clim3:sponge) port)
            (throw 'exit nil)))
        (holds (typep (nth-value 1 (ignore-errors
                                    (clim3-pdf:with-document (port pathname) port)))
                      'error)))
    (holds (not (probe-file pathname)))))

;;; Paragraphs

(defproperty pdf.lines-of-text-are-not-divided
    ((texts (list (tuple (gen-member :text :line :paragraph) (gen-printed-line)
                         (gen-integer-in 6 20))
                  :min-length 1 :max-length 8))
     (space (gen-integer-in 0 40)) (height (gen-integer-in 1 100)))
    (:suite :clim3.properties.pdf)
  "Each line is on one page. A page is only too high if it has nothing but one
line."
  (let* ((top 0)
         (lines '())
         (zones (loop for (kind words size) in texts
                      for style = (clim3:make-text-style :sans :roman size)
                      for string = (printed-line words)
                      collect (ecase kind
                                (:text (clim3-text:text string style clim3:+black+))
                                (:line (let ((line (make-instance 'clim3-text:line
                                                                  :style style)))
                                         (clim3-text::append-chars line string 0
                                                                   (length string) style
                                                                   clim3:+black+)
                                         line))
                                (:paragraph (clim3:paragraph string :style style
                                                                    :preferred-width 0)))))
         (zone (clim3:vbox (loop for zone in zones
                                 collect (clim3:brick 5 space) collect zone)))
         (port (make-instance 'clim3-pdf::pdf-port :paper-width 130 :paper-height 1
                                                   :margin 0 :scale 1)))
    (clim3-pdf::call-with-layout
     (lambda (page-width page-height)
       (declare (ignore page-width))
       (loop for zone in zones
             for (nil nil size) in texts
             for style = (clim3:make-text-style :sans :roman size)
             for line-height = (+ (clim3:text-style-ascent port style)
                                  (clim3:text-style-descent port style) 1)
             do (incf top space)
                (loop repeat (/ (clim3:height zone) line-height)
                      do (push (list top (incf top line-height)) lines)))
       (let ((parts (clim3-pdf:paginate zone height)))
         (classify (if (some (lambda (line) (> (- (second line) (first line)) height)) lines)
                       :too-high :fits))
         (loop for (top bottom) in lines
               do (holds (= 1 (count-if (lambda (part)
                                          (<= (first part) top bottom (second part)))
                                        parts))))
         (loop for part in parts
               do (holds (or (<= (- (second part) (first part)) height)
                             (member part lines :test #'equal))))
         (holds (= 0 (first (first parts))))
         (holds (= page-height (second (first (last parts)))))
         (loop for ((nil bottom) (next-top nil)) on parts
               while next-top
               do (holds (= bottom next-top)))))
     zone port)))

(defun paragraph-of-words (words size align)
  "Its natural width is that of its widest word, which is less than 130."
  (clim3:paragraph (printed-line words)
                   :style (clim3:make-text-style (if (evenp size) :sans :serif) :roman size)
                   :align align :preferred-width 0))

(defun lines-on-screen (paragraph text width)
  "The lines of PARAGRAPH, which shows TEXT, when it is WIDTH pixels wide on a
port with pixels."
  (let ((port (make-instance 'test-port)) (root (clim3:wrap paragraph)))
    (clim3:connect root port)
    (prog1 (loop for (start end) in (clim3-ext:paragraph-lines paragraph width)
                 collect (subseq text start end))
      (clim3:disconnect root port)
      (setf (clim3:children root) nil))))

(defun words-of-lines (lines)
  (loop for line in lines
        collect (remove "" (uiop:split-string line) :test #'string=)))

(defproperty pdf.paragraphs-have-the-lines-of-the-screen
    ((words (list (apply #'gen-member *printed-words*) :min-length 1 :max-length 40))
     (size (gen-integer-in 6 20)) (align (gen-member :left :center :right))
     (width (gen-integer-in 130 400)) (height (gen-integer-in 8 200)))
    (:suite :clim3.properties.pdf :cost :window)
  "No line is lost or divided between two pages, and none is on both of them. A
paragraph that a hierarchy of the screen contains has the same lines."
  (let* ((text (printed-line words))
         (paragraph (paragraph-of-words words size align))
         (lines (words-of-lines (lines-on-screen paragraph text width))))
    (classify (if (rest lines) :several-lines :one-line))
    (flet ((check (zone)
             (with-pdf (pathname port :paper (list (+ width 80) (+ height 80))
                                      :margin 40 :scale 1)
                 (clim3-pdf:print-pages zone port)
               (holds (equal lines (words-of-lines (text-lines (pdf-text pathname))))))))
      (check paragraph)
      (let ((port (make-instance 'test-port)) (root (clim3:wrap paragraph)))
        (clim3:connect root port)
        (let ((entry (clim3-framebuffer:find-zone-entry port root)))
          (set-test-entry-size entry width 1000)
          (clim3-framebuffer:update-entry entry))
        (check root)
        (clim3:disconnect root port)))))

(defproperty pdf.pages-are-as-high-as-their-paragraphs
    ((words (list (apply #'gen-member *printed-words*) :min-length 1 :max-length 40))
     (size (gen-integer-in 6 20)) (width (gen-integer-in 130 400)))
    (:suite :clim3.properties.pdf)
  "The height is the one for the width of the page, not for the natural width."
  (let ((paragraph (paragraph-of-words words size :left))
        (port (make-instance 'clim3-pdf::pdf-port :paper-width width :paper-height 1
                                                  :margin 0 :scale 1)))
    (clim3-pdf::call-with-layout
     (lambda (page-width page-height)
       (holds (= page-width width))
       (holds (= page-height
                 (clim3-sprawl:size (clim3-ext:vsprawl-for-width paragraph width)))))
     paragraph port)))

(defclass large-print-port (clim3-pdf::pdf-port) ()
  (:default-initargs :paper-width 600 :paper-height 800 :margin 0 :scale 1))

(defmethod clim3-ext:text-style-font ((port large-print-port) text-style)
  (let ((style (clim3:merge-text-styles text-style)))
    (call-next-method port (clim3:make-text-style :serif (clim3:face style)
                                                  (* 2 (clim3:size style))))))

(defproperty pdf.words-are-measured-with-the-fonts-of-the-port
    ((items (gen-paragraph-items)) (width (gen-integer-in 0 300))
     (large (list (gen-boolean) :min-length 1 :max-length 5)))
    (:suite :clim3.properties.pdf)
  "A paragraph goes from port to port. Some have other fonts and sizes."
  (let ((screen (make-instance 'test-port))
        (printer (make-instance 'large-print-port))
        (paragraph (build-paragraph items))
        (cells (paragraph-cells items)))
    (dolist (large-p large)
      (let* ((port (if large-p printer screen))
             (clim3:*port* port))
        (setf (clim3-ext:parent paragraph) port)
        (clim3-ext:set-clients paragraph port)
        (holds (equal (clim3-ext:paragraph-lines paragraph width)
                      (reference-lines port cells width)))
        (holds (= (clim3-sprawl:size (clim3-ext:vsprawl-for-width paragraph width))
                  (reference-height port cells width)))
        (setf (clim3-ext:parent paragraph) nil)))))

;;; Gadgets on paper. One that is disabled is dimmed there, too.

(defun gadget-to-print (kind enabled-p)
  "A gadget, and a text in it."
  (ecase kind
    (:button (values (clim3-gadgets:button (clim3-gadgets:text "Print me") nil
                                           :enabled-p enabled-p)
                     "Print me"))
    (:toggle (values (clim3-gadgets:toggle "Print me" :value t :enabled-p enabled-p)
                     "Print me"))
    (:radio-box (values (clim3-gadgets:radio-box '("one" "two") :value "two" :test #'equal
                                                 :enabled-p enabled-p)
                        "two"))
    (:check-box (values (clim3-gadgets:check-box '("one" "two") :value '("two")
                                                 :test #'equal :enabled-p enabled-p)
                        "one"))
    (:list-box (values (clim3-gadgets:list-box
                        (loop for i below 100 collect i)
                        :mode :some :value '(1 2) :enabled-p enabled-p
                        :label (lambda (number) (format nil "row ~D" number)))
                       "row 3"))
    (:option-pane (values (clim3-gadgets:option-pane '("one" "two") :value "two"
                                                     :test #'equal :enabled-p enabled-p)
                          "two"))
    (:slider (values (clim3-gadgets:slider :label "Print me" :value 1/2
                                           :enabled-p enabled-p)
                     "Print me"))))

(defproperty pdf.gadgets-can-be-printed
    ((kind (gen-member :button :toggle :radio-box :check-box :list-box :option-pane
                      :slider))
     (width (gen-integer-in 150 250))
     (height (gen-integer-in 120 200)))
    (:suite :clim3.properties.pdf :cost :window)
  (flet ((print-gadget (enabled-p)
           (multiple-value-bind (gadget text) (gadget-to-print kind enabled-p)
             (with-pdf (pathname pdf :paper (list width height) :margin 0 :scale 1)
                 (clim3-pdf:print-page (clim3:brick width height gadget) pdf)
               (holds (search text (pdf-text pathname)))
               (holds (null (clim3-ext:parent
                             (clim3-ext:root-zone gadget))))
               (pdf-pixels pathname 1)))))
    (holds (not (equalp (print-gadget t) (print-gadget nil))))))

;;; Only the glyphs that are used are in the document. With the whole file of the font
;;; instead, every page looks the same and contains the same text.

(defun call-with-whole-fonts (function)
  (sb-int:encapsulate 'clim3-pdf::subset-font 'whole-font
                      (lambda (function octets indices &optional number)
                        (declare (ignore function indices number))
                        octets))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'clim3-pdf::subset-font 'whole-font)))

(define-generator gen-latin-text () #'stringp
  (map (lambda (codes) (map 'string #'code-char codes))
       (list (frequency (2 (gen-integer-in 33 126))
                        ;; Many of these are composed of other glyphs.
                        (3 (gen-integer-in 192 382)))
             :min-length 1 :max-length 20)))

(defproperty pdf.subsets-of-fonts-look-like-the-fonts
    ((text (gen-latin-text))
     (family (gen-member :sans :serif :fixed)) (face (gen-member :roman :bold :italic)))
    (:suite :clim3.properties.pdf :cost :window)
  (flet ((result ()
           (with-pdf (pathname port :paper '(300 40) :margin 0 :scale 1)
               (clim3-pdf:print-page
                (clim3-text:text text (clim3:make-text-style family face 14) clim3:+black+) port)
             (list (pdf-rendering pathname 1) (pdf-text pathname)
                   (pdf-program "pdffonts" (namestring pathname))))))
    (destructuring-bind (rendering words fonts) (result)
      (destructuring-bind (whole-rendering whole-words whole-fonts)
          (call-with-whole-fonts #'result)
        (declare (ignore whole-fonts))
        (holds (equalp rendering whole-rendering))
        (holds (string= words whole-words))
        ;; The columns after the encoding say that the font is embedded, that it is a
        ;; subset, and that its characters are known.
        (loop for line in (cddr (text-lines fonts))
              do (when (search "TrueType" line)
                   (holds (char= #\+ (char line 6)))
                   (holds (search " yes yes yes " line) "~A" line)))))))

(5am:test (pdf.documents-with-text-are-small :suite :clim3.properties.pdf)
  (flet ((octets ()
           (with-pdf (pathname port :paper '(300 40) :margin 0)
               (clim3-pdf:print-page
                (clim3-text:text "Some text" (clim3:make-text-style :sans :roman 14)
                                 clim3:+black+)
                port)
             (clim3-pdf::file-octets pathname))))
    (5am:is (< (length (octets)) 40000))
    (5am:is (equalp (octets) (octets)))))

;;; The tag before the name tells the subsets apart.
(5am:test (pdf.subsets-have-different-tags :suite :clim3.properties.pdf)
  (flet ((names (text)
           (with-pdf (pathname port :paper '(300 80) :margin 0)
               (clim3-pdf:print-page
                (clim3:vbox (loop for face in '(:roman :bold)
                                  collect (clim3-text:text
                                           text (clim3:make-text-style :sans face 14)
                                           clim3:+black+)))
                port)
             (loop for line in (cddr (text-lines (pdf-program "pdffonts"
                                                              (namestring pathname))))
                   collect (subseq line 0 6)))))
    (let ((tags (append (names "ab") (names "ac"))))
      (5am:is (= 4 (length tags)))
      (5am:is (equal tags (remove-duplicates tags :test #'string=)))
      (5am:is (equal (names "ab") (names "ab"))))))

(defproperty pdf.clipped-and-scaled-zones-are-single-rows
    ((kind (gen-member :scroll :vscroll :hscroll :fitting-scroll :window :scaled))
     (before (gen-integer-in 0 30))
     (middle (gen-integer-in 10 50))
     (after (gen-integer-in 0 30))
     (page-height (gen-integer-in 15 80))
     (offset (gen-integer-in 0 40))
     (factor (gen-member 1/2 2/3 3/2 5/4)))
    (:suite :clim3.properties.pdf)
  (let* ((inner (clim3:vbox (loop repeat 5 collect (clim3:brick 40 25))))
         (port (when (eq kind :window) (make-instance 'test-port)))
         (special
           (ecase kind
             (:scroll (clim3:brick 40 middle (clim3:scroll inner)))
             (:vscroll (clim3:brick 40 middle (clim3:vscroll inner)))
             (:hscroll (clim3:brick 40 middle (clim3:hscroll inner)))
             (:fitting-scroll
              (clim3:brick 40 middle (clim3-ext:fitting-scroll inner)))
             (:window (clim3:window inner))
             (:scaled (clim3:scaled factor (clim3:vbox* (clim3:brick 20 11)
                                                        (clim3:brick 20 13))))))
         (zone (if (eq kind :window)
                   special
                   (clim3:vbox* (clim3:brick 40 before)
                                special
                                (clim3:brick 40 after)))))
    (unwind-protect
         (progn
           (cond ((eq kind :window)
                  (clim3:connect zone port)
                  (let ((layer (make-instance 'clim3-ext:layer)))
                    (clim3-ext:add-layer zone layer)
                    (clim3-ext:float-zone layer (clim3:brick 20 20)
                                          :anchor '(0 5 10 10) :side :below))
                  (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
                    (set-test-entry-size entry 60 (+ before middle after))
                    (clim3-framebuffer:update-entry entry)))
                 (t
                  (clim3:zone-pixels zone)
                  (when (member kind '(:scroll :vscroll :fitting-scroll))
                    (clim3:scroll-to (clim3:child special) 0 offset))))
           (let ((total (clim3:height zone))
                 (rows '())
                 (parts (clim3-pdf:paginate zone page-height)))
             (clim3-pdf::map-over-rows
              (lambda (top bottom &optional line-p)
                (declare (ignore line-p))
                (push (list top bottom) rows))
              zone)
             (setf rows (nreverse rows))
             (loop with prev = 0
                   for (top bottom) in rows
                   do (holds (integerp top))
                      (holds (integerp bottom))
                      (holds (<= prev top bottom total))
                      (setf prev bottom))
             (when (eq kind :window)
               (holds (equal rows (list (list 0 total)))))
             (unless (eq kind :window)
               (let ((row-top before)
                     (row-bottom (+ before (clim3:height special))))
                 (holds (member (list row-top row-bottom) rows :test #'equal))
                 (when (<= (- row-bottom row-top) page-height)
                   (holds (some (lambda (part)
                                  (<= (first part) row-top row-bottom (second part)))
                                parts)))))
             (holds (= 0 (first (first parts))))
             (holds (= total (second (first (last parts)))))
             (loop for (top bottom) in parts
                   do (holds (integerp top))
                      (holds (integerp bottom))
                      (holds (<= 0 (- bottom top) page-height)))
             (loop for ((nil bottom) (top nil)) on parts
                   while top
                   do (holds (= bottom top)))))
      (when (and port (clim3-ext:parent zone))
        (clim3:disconnect zone port)))))
