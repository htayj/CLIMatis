(cl:in-package #:clim3-properties)

;;; What fonts and ports remember to measure a text quickly, against the plain way:
;;; one character after the other, and always with the functions on glyphs.

(defun plain-glyphs (font text)
  "A list with the glyph, its origin and the pen position for each character."
  (let ((pen 0) (previous nil) (result '()) (start 0))
    (loop while (< start (length text))
          do (let* ((end (clim3-characters:next-boundary text start))
                    (char (char text start))
                    (glyph (clim3-fonts:find-glyph font char))
                    (advance (clim3-fonts::advance font glyph char))
                    (kerning (if (null previous)
                                 0
                                 (clim3-fonts::glyph-kerning font previous glyph)))
                    (origin (max (+ pen kerning) (- pen advance))))
               (setf pen (+ origin advance)
                     previous glyph)
               (dolist (glyph (if (and (= end (1+ start))
                                       (not (clim3-characters:combining-p char)))
                                  (list glyph)
                                  (clim3-fonts::cluster-glyphs
                                   font (subseq text start end))))
                 (push (list glyph origin pen) result))
               (setf start end)))
    (nreverse result)))

(defun plain-positions (glyphs)
  (cons 0 (mapcar #'third glyphs)))

(defun plain-extents (glyphs)
  "The left, right, top and bottom edge of the ink."
  (let ((edges (loop for (glyph origin) in glyphs
                     for ink = (clim3-fonts::ink-edges glyph)
                     unless (null ink)
                       collect (list (+ origin (first ink)) (+ origin (second ink))
                                     (third ink) (fourth ink)))))
    (if (null edges)
        (list 0 0 0 0)
        (list (reduce #'min edges :key #'first) (reduce #'max edges :key #'second)
              (reduce #'min edges :key #'third) (reduce #'max edges :key #'fourth)))))

(defun plain-character-metrics (font cluster)
  (let* ((glyphs (plain-glyphs font cluster))
         (extents (plain-extents glyphs))
         (width (third (first (last glyphs)))))
    (list width (max 0 (- (first extents))) (max 0 (- (second extents) width)))))

;;; FreeFont has no kerning, so it is added here. The numbers are far greater than those
;;; of real fonts.

(define-generator gen-kerning-pairs () #'listp
  (list (tuple (gen-integer-in 0 (1- (length *text-characters*)))
               (gen-integer-in 0 (1- (length *text-characters*)))
               (gen-integer-in -2000 2000))
        :max-length 40))

(defun call-with-kerned-font (function style pairs)
  "Call FUNCTION with a font for STYLE that nobody has used before."
  (let ((clim3-fonts::*font-loaders* (make-hash-table :test #'equal)))
    (with-test-fonts ()
      (let ((font (clim3-fonts:text-style-to-font style)))
        (when (typep font 'clim3-truetype:font-instance)
          (let ((loader (clim3-truetype:font-loader font)))
            (flet ((index (i)
                     (zpb-ttf:font-index
                      (zpb-ttf:find-glyph (char *text-characters* i) loader))))
              (loop for (i j offset) in pairs
                    do (setf (gethash (logior (ash (index i) 16) (index j))
                                      (zpb-ttf::kerning-table loader))
                             offset)))))
        (funcall function font)))))

(define-generator gen-measured-text () #'stringp
  (map (lambda (parts) (apply #'concatenate 'string parts))
       (list (frequency (2 (gen-text)) (1 (gen-mixed-text))) :max-length 3)))

(defun with-fill-pointer (string)
  (make-array (length string) :element-type 'character :initial-contents string
                              :adjustable t :fill-pointer t))

(defproperty measuring.texts-equal-the-plain-way
    ((text (gen-measured-text)) (style (gen-text-style)) (pairs (gen-kerning-pairs))
     (width (gen-integer-in -5 200)) (simple-p (gen-boolean)))
    (:suite :clim3.properties.measuring)
  (call-with-kerned-font
   (lambda (font)
     (let* ((plain (plain-glyphs font text))
            (positions (plain-positions plain))
            (with-ink (remove-if (lambda (glyph)
                                   (zerop (array-total-size (clim3-fonts:glyph-mask glyph))))
                                 plain :key #'first))
            (argument (if simple-p text (with-fill-pointer text)))
            (glyphs '()))
       (clim3-fonts:map-over-glyphs (lambda (glyph origin pen)
                                      (push (list glyph origin pen) glyphs))
                                    font argument)
       (holds (equal (reverse glyphs) plain))
       (loop for char across text
             for glyph = (clim3-fonts:find-glyph font char)
             for new = (clim3-fonts::make-glyph font char)
             do (holds (equalp (clim3-fonts:glyph-mask glyph) (clim3-fonts:glyph-mask new))
                       "~S" char))
       (holds (equalp (clim3-fonts:text-positions font argument)
                      (coerce positions 'vector)))
       (holds (= (clim3-fonts:text-prefix-length font argument width)
                 (max 0 (1- (or (position-if (lambda (pen) (> pen width)) positions)
                                (length positions))))))
       ;; The second time, it is remembered.
       (loop repeat 2
             for run = (clim3-fonts:glyph-run font argument)
             do (holds (= (clim3-fonts:run-width run) (first (last positions))))
                (holds (equalp (clim3-fonts:run-masks run)
                               (map 'vector (lambda (entry)
                                              (clamped-mask
                                               (clim3-fonts:glyph-mask (first entry))))
                                    with-ink)))
                (holds (equalp (clim3-fonts:run-lefts run)
                               (map 'vector (lambda (entry)
                                              (+ (second entry)
                                                 (clim3-fonts:glyph-x-offset (first entry))))
                                    with-ink)))
                (holds (equalp (clim3-fonts:run-tops run)
                               (map 'vector (lambda (entry)
                                              (clim3-fonts:glyph-y-offset (first entry)))
                                    with-ink)))
                (holds (equal (multiple-value-list
                               (clim3-fonts:text-ink-extents font argument))
                              (plain-extents plain))))))
   (aref *text-styles* style) pairs))

(defun word-numbers (word)
  (list (clim3-fonts:word-lead word) (clim3-fonts:word-width word)
        (clim3-fonts:word-trail word) (clim3-fonts:word-left-overhang word)
        (clim3-fonts:word-right-overhang word)))

(defun plain-word-numbers (font word)
  (let* ((positions (plain-positions
                     (plain-glyphs font (concatenate 'string " " word " "))))
         (first (plain-character-metrics
                 font (subseq word 0 (clim3-characters:next-boundary word 0))))
         (last (plain-character-metrics
                font (subseq word (clim3-characters:previous-boundary word (length word)))))
         (left (- (third positions) (first first)))
         (right (nth (1+ (length word)) positions)))
    (list (- left (second positions)) (- right left)
          (- (first (last positions)) right) (second first) (third last))))

(defproperty measuring.words-equal-the-plain-way
    ((words (list (gen-measured-text) :min-length 1 :max-length 5))
     (style (gen-text-style)) (pairs (gen-kerning-pairs)) (size (gen-integer-in 0 6)))
    (:suite :clim3.properties.measuring)
  (call-with-kerned-font
   (lambda (font)
     (let ((metrics (clim3-fonts:font-metrics (make-instance 'test-port)
                                              (aref *text-styles* style)))
           (buffer (make-array size :element-type 'character :fill-pointer 0))
           (words (remove "" (mapcar (lambda (word) (remove #\Space word)) words)
                          :test #'string=)))
       ;; The second time, everything is remembered.
       (dolist (word (append words words))
         (let ((expected (plain-word-numbers font word)))
           (holds (equal (word-numbers (clim3-fonts:word-metrics-between
                                        metrics (concatenate 'string "ab" word "cd")
                                        2 (+ 2 (length word)) buffer))
                         expected)
                  "~S" word)
           (holds (equal (word-numbers (clim3-fonts:word-metrics metrics word)) expected)))
         (loop for i from 0 below (length word)
               for char = (char word i)
               do (holds (equal (clim3-fonts:character-metrics metrics char)
                                (plain-character-metrics font (string char))))
                  (holds (equal (clim3-fonts:character-metrics-at metrics word i)
                                (if (clim3-characters:boundary-p word i)
                                    (plain-character-metrics
                                     font (subseq word i (clim3-characters:next-boundary
                                                          word i)))
                                    (list 0 0 0)))))
         (loop for i from 1 below (length word)
               for pair = (subseq word (1- i) (1+ i))
               for positions = (plain-positions (plain-glyphs font pair))
               do (holds (= (clim3-fonts:space-between metrics (char pair 0) (char pair 1))
                            (- (third positions) (second positions)
                               (first (plain-character-metrics
                                       font (string (char pair 1)))))))))))
   (aref *text-styles* style) pairs))

;;; A port can measure texts in its own way.

(defclass wide-port (test-port) ())

(defmethod clim3:text-width :around ((port wide-port) text-style string)
  (declare (ignore text-style))
  (+ 100 (length string) (call-next-method)))

(defmethod clim3:text-ink-extents :around ((port wide-port) text-style string)
  (declare (ignore text-style string))
  (multiple-value-bind (left right top bottom) (call-next-method)
    (values (- left 7) (+ right 3) top bottom)))

(defmethod clim3:text-style-ascent :around ((port wide-port) text-style)
  (declare (ignore text-style))
  (+ 40 (call-next-method)))

(defmethod clim3:text-style-descent :around ((port wide-port) text-style)
  (declare (ignore text-style))
  (+ 20 (call-next-method)))

(defproperty measuring.methods-of-other-ports-are-called
    ((text (gen-measured-text)) (style (gen-text-style)) (line-p (gen-boolean))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.measuring)
  (with-test-fonts ()
    (let* ((port (make-instance 'wide-port :scale scale))
           (clim3:*port* port)
           (text (if (string= text "") "a" text))
           (style (aref *text-styles* style)))
      (let* ((zone (if line-p
                       (let ((line (make-instance 'clim3-text:line :style style)))
                         (clim3-text::append-chars line text 0 (length text) style
                                                   clim3:+black+)
                         line)
                       (clim3-text:text text style clim3:+black+)))
             (root (clim3:wrap (clim3:bboard* (placed-zone 0 0 zone)))))
        (clim3:connect root port)
        (unwind-protect
             (let ((clim3-ext:*scale* scale))
               (clim3-ext:ensure-hsprawl-valid zone)
               (clim3-ext:ensure-vsprawl-valid zone)
               (multiple-value-bind (width height) (clim3:natural-size zone)
                 (multiple-value-bind (left right)
                     (clim3:text-ink-extents port style text)
                   (holds (= width (- (max right (clim3:text-width port style text))
                                      (min 0 left)))))
                 (holds (= height (+ 1 (clim3:text-style-ascent port style)
                                     (clim3:text-style-descent port style))))))
          (clim3:disconnect root port))))))

;;; The edges of a glyph. The reference makes a list of points first.

(defun plain-distance (p q)
  (let ((dx (- (car p) (car q))) (dy (- (cdr p) (cdr q))))
    (sqrt (+ (* dx dx) (* dy dy)))))

(defun plain-curve-points (a b c)
  "The points of a quadratic curve except for the last one. The lines between them are at
most 0.02 pixels away from the curve, with as few equal parts as that takes."
  (labels ((bend (part)
             (+ (funcall part a) (* -2 (funcall part b)) (funcall part c)))
           (at (u)
             (flet ((sum (part)
                      (+ (* (- 1 u) (- 1 u) (funcall part a))
                         (* 2 u (- 1 u) (funcall part b))
                         (* u u (funcall part c)))))
               (cons (sum #'car) (sum #'cdr))))
           (distance (count)
             ;; It is the same for all parts, and largest in the middle of a part.
             (let ((p (at 0d0)) (q (at (/ 1d0 count))))
               (plain-distance (at (/ 0.5d0 count))
                               (cons (* 0.5d0 (+ (car p) (car q)))
                                     (* 0.5d0 (+ (cdr p) (cdr q))))))))
    (let ((count (max 1 (ceiling (sqrt (/ (plain-distance (cons (bend #'car) (bend #'cdr))
                                                          '(0 . 0))
                                          (* 4 0.02d0)))))))
      (holds (<= (distance count) (+ 0.02d0 1d-9)))
      (holds (or (= count 1) (>= (distance (1- count)) (- 0.02d0 1d-9))))
      (loop for i from 0 below count
            collect (at (/ (float i 1d0) count))))))

(defun plain-truetype-points (contour factor)
  (flet ((point (point)
           (cons (* factor (zpb-ttf:x point)) (* factor (- (zpb-ttf:y point))))))
    (let ((points '()))
      (zpb-ttf:do-contour-segments (start control end) contour
        (setf points (append points
                             (if (null control)
                                 (list (point start))
                                 (plain-curve-points (point start) (point control)
                                                     (point end))))))
      points)))

(defun plain-outline-points (contour factor)
  (destructuring-bind (x y . segments) contour
    (let ((points (list (cons (* factor x) (* factor (- y))))))
      (dolist (segment segments (reverse points))
        (destructuring-bind (p0 p1 &optional p2 p3)
            (cons (first points)
                  (loop for (x y) on segment by #'cddr
                        collect (cons (* factor x) (* factor (- y)))))
          (if (null p2)
              (push p1 points)
              (let* ((bends (loop for part in (list #'car #'cdr)
                                  for (a b c d) = (mapcar part (list p0 p1 p2 p3))
                                  collect (abs (+ a (* -2 b) c))
                                  collect (abs (+ b (* -2 c) d))))
                     (count (max 1 (min 32 (ceiling (sqrt (* 16 (reduce #'max bends))))))))
                (loop for i from 1 to count
                      for u = (/ (float i 1d0) count)
                      for v = (- 1 u)
                      do (flet ((sum (part)
                                  (+ (* v v v (funcall part p0))
                                     (* 3 u v v (funcall part p1))
                                     (* 3 u u v (funcall part p2))
                                     (* u u u (funcall part p3)))))
                           (push (cons (sum #'car) (sum #'cdr)) points))))))))))

(defun close-masks-p (mask1 mask2)
  (and (equal (array-dimensions mask1) (array-dimensions mask2))
       (loop for i from 0 below (array-total-size mask1)
             always (< (abs (- (row-major-aref mask1 i) (row-major-aref mask2 i)))
                       1d-6))))

(defun check-edges-of-contours (outline points rule)
  "OUTLINE must have the same mask as the polygons with POINTS."
  (multiple-value-bind (mask left top)
      (clim3-rendering:render-outline outline :rule rule)
    (multiple-value-bind (expected expected-left expected-top)
        (clim3-rendering:render-outline (clim3-rendering:polygons-outline points)
                                        :rule rule)
      (holds (close-masks-p mask expected))
      (holds (equal (list left top) (list expected-left expected-top))))))

(define-generator gen-contour-points () #'listp
  (list (tuple (gen-integer-in -900 900) (gen-integer-in -900 900) (gen-boolean))
        :min-length 1 :max-length 8))

(defproperty measuring.truetype-edges-equal-the-points
    ((contours (list (gen-contour-points) :min-length 1 :max-length 3))
     (size (gen-integer-in 5 60)))
    (:suite :clim3.properties.measuring)
  (let ((factor (/ size 1000d0))
        (outline (clim3-rendering:make-outline))
        (contours (loop for points in contours
                        collect (map 'vector (lambda (point)
                                               (apply #'zpb-ttf::make-control-point point))
                                     points))))
    (dolist (contour contours)
      (clim3-truetype::add-contour outline contour factor))
    (check-edges-of-contours outline
                             (loop for contour in contours
                                   collect (plain-truetype-points contour factor))
                             :even-odd)))

(defproperty measuring.foreign-edges-equal-the-points
    ((start (tuple (gen-integer-in -900 900) (gen-integer-in -900 900)))
     (segments (list (tuple (gen-integer-in -900 900) (gen-integer-in -900 900)
                            (gen-integer-in -900 900) (gen-integer-in -900 900)
                            (gen-integer-in -900 900) (gen-integer-in -900 900))
                     :min-length 1 :max-length 6))
     (lines (list (gen-boolean) :max-length 6)) (size (gen-integer-in 5 60)))
    (:suite :clim3.properties.measuring)
  (let ((factor (/ size 1000d0))
        (outline (clim3-rendering:make-outline))
        (contour (append (mapcar #'float-double start)
                         (loop for segment in segments
                               for line-p = (pop lines)
                               collect (mapcar #'float-double
                                               (if line-p (subseq segment 0 2) segment))))))
    (clim3-truetype::add-foreign-contour outline contour factor)
    (check-edges-of-contours outline (list (plain-outline-points contour factor))
                             :nonzero)))

(defun float-double (number)
  (float number 1d0))

;;; A file that is open is used again, but not for another font.

(defun outlines-of (font)
  (loop for index from 0 to 4
        collect (let ((outline (clim3-outline:glyph-outline font index)))
                  (if (null outline)
                      nil
                      (list (clim3-outline:outline-advance outline)
                            (clim3-outline:outline-contours outline))))))

(defproperty measuring.the-open-file-is-that-of-the-font
    ((glyphs1 (gen-font-glyphs)) (glyphs2 (gen-font-glyphs))
     (formats (tuple (apply #'gen-member *font-formats*)
                     (apply #'gen-member *font-formats*))))
    (:suite :clim3.properties.measuring)
  (let ((removed nil))
    (with-font-octets (pathname1 (font-file-octets (first formats) glyphs1))
      (with-font-octets (pathname2 (font-file-octets (second formats) glyphs2))
        (let* ((font1 (clim3-outline:open-font pathname1))
               (font2 (clim3-outline:open-font pathname2))
               (expected1 (outlines-of font1))
               (expected2 (outlines-of font2)))
          (holds (equal (clim3-outline:call-with-open-font
                         (lambda ()
                           (list (outlines-of font1) (outlines-of font2)
                                 (outlines-of font1)))
                         font1)
                        (list expected1 expected2 expected1)))
          (holds (equal (outlines-of font1) expected1))
          (setf removed font1))))
    ;; The file has been deleted.
    (holds (null (clim3-outline:call-with-open-font (constantly t) removed)))
    (let ((clim3-fonts::*letter-extents* (make-hash-table :test #'eq)))
      (holds (equal (clim3-fonts::letter-extent removed) '(0 0))))))

;;; Fontconfig knows many files, and some of their names are not Lisp pathnames.

(defproperty measuring.font-files-are-found-by-their-names
    ((others (list (gen-member "Other.ttf" "xSearched.ttf" "Searched.ttfx" "Searched.otf"
                               "Other[wght].ttf" "Ot*her?.ttf" "Oth[er.ttf")
                   :max-length 6))
     (place (gen-integer-in 0 6)) (missing-p (gen-boolean)))
    (:suite :clim3.properties.measuring :cost :window)
  (let* ((variable "CLIM3_FONT_PATH")
         (path (uiop:getenv variable))
         (directory (uiop:ensure-directory-pathname
                     (uiop:with-temporary-file (:pathname pathname) (namestring pathname))))
         (file (merge-pathnames "Searched.ttf" directory))
         (names (mapcar (lambda (name)
                          (concatenate 'string (namestring directory) name))
                        others)))
    (ensure-directories-exist file)
    (unwind-protect
         (progn
           (setf (uiop:getenv variable) "")
           (dolist (name (list* "xSearched.ttf" "Searched.ttfx"
                                (if missing-p '() '("Searched.ttf"))))
             (with-open-file (stream (merge-pathnames name directory) :direction :output)
               (terpri stream)))
           (let ((place (min place (length names))))
             (setf names (append (subseq names 0 place)
                                 (list "/no/such/directory/Searched.ttf" (namestring file))
                                 (nthcdr place names))))
           (call-with-program
            (lambda (program processes)
              (declare (ignore processes))
              (call-with-font-programs
               (lambda ()
                 (let ((clim3-fonts::*font-directories* '()))
                   (holds (equal (clim3-fonts::find-font-file "Searched.ttf" t)
                                 (if missing-p nil file)))))
               "/no/such/program" :list-program program :short-wait 20))
            (format nil "cat <<'END'~%~{~A~%~}END" names)))
      (setf (uiop:getenv variable) (or path ""))
      (uiop:delete-directory-tree directory :validate t))))

(defproperty measuring.remembered-words-are-limited
    ((words (list (gen-measured-text) :min-length 1 :max-length 12))
     (growing (gen-integer-in 0 12))
     (length-limit (gen-integer-in 1 12)) (size-limit (gen-integer-in 20 80)))
    (:suite :clim3.properties.measuring)
  (with-test-fonts ()
    (let* ((clim3-fonts::*maximum-known-length* length-limit)
           (clim3-fonts::*maximum-known-size* size-limit)
           (style (aref *text-styles* 0))
           (metrics (clim3-fonts:font-metrics (make-instance 'test-port) style))
           (font (clim3-fonts::font metrics))
           (table (clim3-fonts::known-words metrics))
           (buffer (make-array 20 :element-type 'character :fill-pointer 0)))
      (dolist (word (append (remove "" (mapcar (lambda (word) (remove #\Space word)) words)
                                    :test #'string=)
                            ;; A word that arrives in pieces.
                            (loop for length from 1 to growing
                                  collect (make-string length :initial-element #\a))))
        (let ((known-p (nth-value 1 (gethash word table))))
          (holds (equal (word-numbers (clim3-fonts:word-metrics-between
                                       metrics word 0 (length word) buffer))
                        (plain-word-numbers font word))
                 "~S" word)
          (classify (cond (known-p :known)
                          ((> (length word) length-limit) :too-long)
                          ((= (hash-table-count table) 1) :first-or-all-forgotten)
                          (t :new))))
        (holds (eq (<= (length word) length-limit)
                   (nth-value 1 (gethash word table)))
               "~S is remembered, or not, against the limit." word)
        (holds (<= (loop for known being the hash-keys in table
                         sum (+ (length known) clim3-fonts::+word-overhead+))
                   size-limit)
               "The words that are remembered are larger than the limit.")))))

;;; The expected rows are from the strikes, not a second use of the loader.
(5am:def-test measuring.bitmap-bearings-and-bits (:suite :clim3.properties.measuring)
  (dolist (example '((:fixed :roman "A" 11 2 8 (1 7 -9 0)
                      (#x00 #x00 #x18 #x24 #x42 #x42 #x42 #x7e #x42 #x42 #x42 #x00 #x00))
                     (:sans :oblique "j" 17 5 3 (-3 4 -11 3)
                      (#x02 #x02 #x00 #x04 #x04 #x08 #x08 #x08 #x10 #x10 #x10 #x10 #x20 #xc0))))
    (destructuring-bind (family face text ascent depth width edges rows) example
      (let* ((style (clim3:text-style :bitmap family face 12))
             (font (clim3-fonts:text-style-to-font style))
             (glyph (clim3-fonts:find-glyph font (char text 0)))
             (mask (clim3-fonts:glyph-mask glyph))
             (pixels (mixed-text-pixels text style 1)))
        (5am:is (typep font 'clim3-fonts:bitmap-font))
        (5am:is (= ascent (clim3-fonts:ascent font)))
        (5am:is (= depth (1+ (clim3-fonts:descent font))))
        (5am:is (= width (clim3-fonts:text-width font text)))
        (5am:is (equal edges (multiple-value-list (clim3-fonts:text-ink-extents font text))))
        (5am:is (= (length rows) (array-dimension mask 0)))
        (5am:is (equal rows
                       (loop for y below (array-dimension mask 0)
                             collect (loop for x below (array-dimension mask 1)
                                           when (= 1d0 (aref mask y x)) sum (ash 128 (- x))))))
        (destructuring-bind (left right top bottom) edges
          (let ((pen (- 10 (min 0 left))) (baseline (+ 10 ascent)))
            (5am:is (equal (list (+ pen left) (+ pen right) (+ baseline top) (+ baseline bottom))
                           (ink-box pixels)))))
        (5am:is-true (loop for i below (array-total-size pixels)
                           always (member (row-major-aref pixels i) '(#xff000000 #xffffffff))))
        (5am:is (equalp (magnify pixels 2) (mixed-text-pixels text style 2)))))))

(5am:def-test measuring.bitmap-screen-pitch-and-slant (:suite :clim3.properties.measuring)
  (flet ((font (face factor)
           (clim3-fonts:text-style-to-font
            (clim3:make-text-style "CLIM3 Screen" face (* 12 factor)))))
    (dolist (factor '(1 2))
      (dolist (face '(:roman :bold :italic (:bold :italic)))
        (let ((font (font face factor)))
          (5am:is (= (* 11 factor) (clim3-fonts:ascent font)))
          (5am:is (= (* 3 factor) (1+ (clim3-fonts:descent font))))
          (5am:is (= (* 8 factor) (clim3-fonts:text-width font "i")))
          (5am:is (= (* 8 factor) (clim3-fonts:text-width font "W")))))
      ;; In 8x13B the top and bottom bars of I both occupy columns 2..5.
      ;; The top bar moves two pixels right; the foot stays in place.
      (let* ((glyph (clim3-fonts:find-glyph (font '(:bold :italic) factor) #\I))
             (mask (clim3-fonts:glyph-mask glyph)))
        (flet ((bar (row)
                 (loop for x below (array-dimension mask 1)
                       when (plusp (aref mask (* factor row) x))
                         collect (+ x (clim3-fonts:glyph-x-offset glyph)))))
          (5am:is (equal (loop for x from (* 4 factor) below (* 8 factor) collect x)
                         (bar 1)))
          (5am:is (equal (loop for x from (* 2 factor) below (* 6 factor) collect x)
                         (bar 10))))))))

(5am:def-test measuring.bitmap-accented-menu-labels (:suite :clim3.properties.measuring)
  ;; timR14 declares only 12 rows above and 3 below the baseline.  É
  ;; needs 14 above; Ǻ and ỵ reach the actual limits of this strike.
  (let* ((style (clim3:text-style :bitmap :serif :roman 12))
         (font (clim3-fonts:text-style-to-font style)))
    (5am:is (= 18 (clim3-fonts:ascent font)))
    (5am:is (= 6 (1+ (clim3-fonts:descent font))))
    (dolist (example '(("É" -14 0) ("Ǻỵ" -18 6)))
      (destructuring-bind (text top bottom) example
        (multiple-value-bind (left right measured-top measured-bottom)
            (clim3-fonts:text-ink-extents font text)
          (5am:is (= top measured-top))
          (5am:is (= bottom measured-bottom))
          (5am:is (equal (list (+ 10 left) (+ 10 right) (+ 28 top) (+ 28 bottom))
                         (ink-box (mixed-text-pixels text style 1)))))))))

(5am:def-test measuring.bitmap-faces-and-replacement (:suite :clim3.properties.measuring)
  (dolist (family '(:fixed :sans :serif))
    (flet ((font (face &optional (size 12))
             (clim3-fonts:text-style-to-font (clim3:text-style :bitmap family face size)))
           (mask (font char)
             (clim3-fonts:glyph-mask (clim3-fonts:find-glyph font char))))
      (let ((roman (font :roman)) (missing (code-char #x10fffd)))
        (5am:is (eq (eq family :fixed)
                     (= (clim3-fonts:text-width roman "i") (clim3-fonts:text-width roman "W"))))
        (5am:is (equal '(0 0 0 0) (multiple-value-list (clim3-fonts:text-ink-extents roman " "))))
        (5am:is (not (clim3-fonts:has-character-p roman missing)))
        (5am:is (equalp (mask roman (code-char 0)) (mask roman missing)))
        (5am:is (plusp (clim3-fonts:glyph-advance roman missing)))
        (5am:is (zerop (clim3-fonts:glyph-advance roman (code-char #xfe0f))))
        (dolist (face '(:bold :italic (:bold :oblique)))
          (5am:is (typep (font face) 'clim3-fonts:bitmap-font))
          (5am:is (not (equalp (mask roman #\A) (mask (font face) #\A)))))
        (dolist (size '(6 12 17 18 24 36))
          (let ((factor (cond ((< size 18) 1) ((< size 36) 2) (t 3))))
            (5am:is (= (* factor (clim3-fonts:text-width roman "Wi"))
                       (clim3-fonts:text-width (font :roman size) "Wi")))))))))
