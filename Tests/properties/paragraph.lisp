(cl:in-package #:clim3-properties)

;;; The contents of a paragraph are a list of items: (:text string style color),
;;; where style and color are indices, and (:zone width height).
;;;
;;; Between two characters without a space, a line can only end if one of them is
;;; Chinese or Japanese.
;;;
;;; The reference works on cells, one for each character or zone. It measures a
;;; line by measuring its cells again each time.

(defparameter *paragraph-characters*
  (format nil "abfjWAVo.  ~%i Tyg"))

(defun paragraph-item-p (item)
  (and (consp item)
       (destructuring-bind (kind a b &optional c) item
         (case kind
           (:text (and (stringp a) (typep b '(integer 0 3)) (typep c '(integer 0 1))))
           (:zone (and (typep a '(integer 0 60)) (typep b '(integer 0 60))))))
       t))

(defparameter *east-asian-characters* (format nil "aW. ~%漢字かカ。、「한"))

(define-generator gen-paragraph-item (&optional (characters *paragraph-characters*))
    #'paragraph-item-p
  (frequency
   (5 (tuple :text
             (map (lambda (indices)
                    (map 'string (lambda (index) (char characters index))
                         indices))
                  (list (gen-integer-in 0 (1- (length characters)))
                        :max-length 40))
             (gen-integer-in 0 3) (gen-integer-in 0 1)))
   (1 (tuple :zone (gen-integer-in 0 60) (gen-integer-in 0 60)))))

(defun gen-paragraph-items (&optional (characters *paragraph-characters*))
  (generator (list (gen-paragraph-item characters) :max-length 5)))

(defun paragraph-contents (items)
  (loop for (kind a b c) in items
        collect (ecase kind
                  (:text (list a :style (aref *text-styles* b)
                                 :color (aref *zone-colors* c)))
                  (:zone (clim3:brick a b (clim3:opaque (aref *zone-colors* 5)))))))

(defun build-paragraph (items &rest options)
  (apply #'clim3:paragraph (paragraph-contents items)
         :style (aref *text-styles* 0) options))

(defun paragraph-cells (items)
  (loop for (kind a b c) in items
        append (ecase kind
                 (:text (loop for char across a
                              collect (list char (aref *text-styles* b)
                                            (aref *zone-colors* c))))
                 (:zone (list (list :zone a b))))))

(defun space-cell-p (cell)
  (eql (first cell) #\Space))

(defun cell-groups (cells)
  "CELLS as a list of zones, and of lists of a string, a style and a color."
  (loop while cells
        collect (if (eq (first (first cells)) :zone)
                    (pop cells)
                    (let* ((attributes (rest (first cells)))
                           (end (or (position-if-not
                                     (lambda (cell)
                                       (and (characterp (first cell))
                                            (equal (rest cell) attributes)))
                                     cells)
                                    (length cells))))
                      (prog1 (cons (map 'string #'first (subseq cells 0 end))
                                   attributes)
                        (setf cells (nthcdr end cells)))))))

(defun cells-width (port cells)
  (loop for group in (cell-groups cells)
        sum (if (eq (first group) :zone)
                (second group)
                (clim3:text-width port (second group) (first group)))))

(defun cell-overhangs (port cell)
  "The numbers of pixels that a character sticks out to the left and the right."
  (destructuring-bind (char style &rest rest) cell
    (declare (ignore rest))
    (if (or (eq char :zone) (char= char #\Space))
        (values 0 0)
        (multiple-value-bind (left right)
            (clim3:text-ink-extents port style (string char))
          (values (max 0 (- left))
                  (max 0 (- right (clim3:text-width port style (string char)))))))))

(defun cells-ink-extent (port cells)
  "The left and the right edge of CELLS with all of their ink, relative to where
the first one starts."
  (let ((pen 0) (left 0) (right 0))
    (dolist (group (cell-groups cells) (values left right))
      (if (eq (first group) :zone)
          (setf pen (+ pen (second group))
                right (max right pen))
          (destructuring-bind (string style color) group
            (loop with positions = (clim3:text-positions port style string)
                  for char across string
                  for end from 1
                  for char-right = (+ pen (aref positions end))
                  do (multiple-value-bind (left-overhang right-overhang)
                         (cell-overhangs port (list char style color))
                       (setf left (min left (- char-right left-overhang
                                               (clim3:text-width port style (string char))))
                             right (max right (+ char-right right-overhang)))))
            (incf pen (clim3:text-width port style string)))))))

(defun cells-ink-width (port cells)
  (multiple-value-bind (left right) (cells-ink-extent port cells)
    (- right left)))

(defun east-asian-break-p (before after)
  "True if a line can end between two cells of *EAST-ASIAN-CHARACTERS*."
  (let ((before (first before)) (after (first after)))
    (and (characterp before) (characterp after)
         (not (find after "。、. ")) (not (find before "「 "))
         (or (find before "漢字かカ。、") (find after "漢字かカ「"))
         t)))

(defun naive-breaks (port cells width)
  "The lines of CELLS, which have no newline, as lists of a start and an end."
  (let* ((count (length cells))
         (words-end (or (position-if-not #'space-cell-p cells :from-end t) -1))
         (words-end (if (minusp words-end) count (1+ words-end)))
         (start 0)
         (lines '()))
    (flet ((fits-p (end)
             (<= (cells-ink-width port (subseq cells start end)) width))
           (word-end-p (index)
             (or (= index words-end)
                 (east-asian-break-p (nth (1- index) cells) (nth index cells))
                 (and (space-cell-p (nth index cells))
                      (not (every #'space-cell-p (subseq cells 0 index)))
                      (not (space-cell-p (nth (1- index) cells)))))))
      (loop
        (let* ((ends (loop for index from (1+ start) to words-end
                           when (word-end-p index) collect index))
               (end (cond ((null ends)
                           start)
                          ((fits-p (first ends))
                           (find-if #'fits-p ends :from-end t))
                          (t
                           (loop for index from (1+ start)
                                 while (and (< index (first ends))
                                            (fits-p (1+ index)))
                                 finally (return index))))))
          (push (list start end) lines)
          (setf start (position-if-not #'space-cell-p cells :start end))
          (when (null start)
            (return (reverse lines))))))))

(defun reference-lines (port cells width)
  "The lines of a paragraph of WIDTH pixels, as lists of a start and an end."
  (loop with start = 0
        for newline = (position #\Newline cells :key #'first :start start)
        append (loop for (from to) in (naive-breaks port (subseq cells start newline)
                                                    width)
                     collect (list (+ start from) (+ start to)))
        until (null newline)
        do (setf start (1+ newline))))

(defun reference-line-dimensions (port cells start end)
  "The ascent and the depth of the line from START to END."
  (let ((ascent 0) (depth 0))
    (flet ((note-style (style)
             (setf ascent (max ascent (clim3:text-style-ascent port style))
                   depth (max depth (1+ (clim3:text-style-descent port style))))))
      (loop with line = (subseq cells start end)
            ;; Spaces only count when there is nothing before them.
            with blank = (position-if-not #'space-cell-p line)
            for cell in line
            for i from 0
            do (cond ((eq (first cell) :zone)
                      (setf ascent (max ascent (third cell))))
                     ((or (not (space-cell-p cell)) (null blank) (< i blank))
                      (note-style (second cell)))))
      (when (= start end)
        ;; An empty line is as high as the newline that ends it, and the last
        ;; line is as high as the characters before it.
        (note-style (second (or (nth end cells)
                                (find :zone cells :key #'first :test-not #'eq
                                                  :from-end t)
                                (list nil (aref *text-styles* 0)))))))
    (values ascent depth)))

(defun reference-height (port cells width)
  (loop for (start end) in (reference-lines port cells width)
        sum (multiple-value-call #'+
              (reference-line-dimensions port cells start end))))

(defmacro with-paragraph ((paragraph port items &rest options) &body body)
  `(let* ((,port (make-instance 'test-port))
          (clim3:*port* ,port)
          (,paragraph (build-paragraph ,items ,@options)))
     (clim3:connect (clim3:wrap ,paragraph) ,port)
     ,@body))

(defun check-paragraph-lines (items width)
  (with-paragraph (paragraph port items)
    (let* ((cells (paragraph-cells items))
           (lines (reference-lines port cells width)))
      (classify (if (rest lines) :several-lines :one-line))
      (holds (equal (clim3-ext:paragraph-lines paragraph width) lines))
      (holds (= (clim3-sprawl:size (clim3-ext:vsprawl-for-width paragraph width))
                (reference-height port cells width))))))

(5am:def-test paragraph.a-mark-does-not-hide-a-kana-break (:suite :clim3.properties.paragraph)
  (dolist (codes '((#x304c 65) (#x304b #x3099 65)))
    (let ((p (clim3:paragraph (map 'string #'code-char codes))))
      (clim3-pdf::call-with-layout
       (lambda (width height)
         (declare (ignore width height))
         (5am:is (equalp #(2) (clim3-text::words-breaks (clim3-text::paragraph-words p)))))
       p (make-instance 'clim3-pdf:pdf-port :paper-width 500 :paper-height 500
                                            :margin 10 :scale 1)))))

(defproperty paragraph.lines-equal-those-of-a-naive-breaker
    ((items (gen-paragraph-items)) (width (gen-integer-in 0 300)))
    (:suite :clim3.properties.paragraph)
  (check-paragraph-lines items width))

(defproperty paragraph.lines-of-chinese-and-japanese
    ((items (gen-paragraph-items *east-asian-characters*))
     (width (gen-integer-in 0 300)))
    (:suite :clim3.properties.paragraph)
  (with-test-fonts ()
    (check-paragraph-lines items width)))

;;; The height for a width is remembered for other widths, and it must be
;;; forgotten when something is added.

(defproperty paragraph.height-does-not-depend-on-history
    ((items (gen-paragraph-items))
     (steps (list (frequency (4 (gen-integer-in 0 300)) (1 (gen-paragraph-item)))
                  :max-length 12)))
    (:suite :clim3.properties.paragraph)
  (with-paragraph (paragraph port items)
    (dolist (step steps)
      (when (consp step)
        (setf items (append items (list step)))
        (if (eq (first step) :zone)
            (clim3-text::append-child paragraph
                                      (first (paragraph-contents (list step))))
            (clim3-text::append-chars paragraph (second step) 0
                                      (length (second step))
                                      (aref *text-styles* (third step))
                                      (aref *zone-colors* (fourth step)))))
      (loop for width in (if (integerp step) (list step (1+ step)) (list 100))
            do (holds (= (clim3-sprawl:size
                          (clim3-ext:vsprawl-for-width paragraph width))
                         (reference-height port (paragraph-cells items) width)))))))

(defun reference-line-position (port cells start end align width)
  (let* ((line (subseq cells start end))
         (space (max 0 (- width (cells-ink-width port line)))))
    (- (ecase align
         (:left 0) (:center (floor space 2)) (:right space))
       (cells-ink-extent port line))))

(defun paint-reference-line (pixels port cells hpos baseline)
  "Paint the characters, and then the zones."
  (loop with height = (array-dimension pixels 0)
        with width = (array-dimension pixels 1)
        for zones-p in '(nil t)
        do (loop with pen = hpos
                 for group in (cell-groups cells)
                 do (cond ((not (eq (first group) :zone))
                           (destructuring-bind (text style color) group
                             (unless zones-p
                               (reference-text
                                pixels text (clim3-ext:text-style-font port style)
                                color pen
                                (- baseline (clim3:text-style-ascent port style))))
                             (incf pen (clim3:text-width port style text))))
                          (t
                           (destructuring-bind (zone-width zone-height) (rest group)
                             (when zones-p
                               (loop for row from (max 0 (- baseline zone-height))
                                       below (min height baseline)
                                     do (loop for column from pen
                                                below (min width (+ pen zone-width))
                                              do (setf (aref pixels row column)
                                                       (reference-pixel
                                                        (aref *zone-colors* 5))))))
                             (incf pen zone-width)))))))

(defun check-paragraph-pixels (items width align)
  (with-paragraph (paragraph port items :align align)
    (let* ((cells (paragraph-cells items))
           (height (reference-height port cells width))
           (root (clim3-ext:parent paragraph))
           (pixels (white-pixels width height))
           (vpos 0))
      (loop for (start end) in (reference-lines port cells width)
            do (multiple-value-bind (ascent depth)
                   (reference-line-dimensions port cells start end)
                 (paint-reference-line
                  pixels port (subseq cells start end)
                  (reference-line-position port cells start end align width)
                  (+ vpos ascent))
                 (incf vpos (+ ascent depth))))
      (holds (null (first-difference
                    (clim3-framebuffer:render-zone
                     (clim3-framebuffer:find-zone-entry port root) width height)
                    pixels))))))

(defproperty paragraph.pixels-match-the-reference
    ((items (gen-paragraph-items)) (width (gen-integer-in 70 300))
     (align (gen-member :left :center :right)))
    (:suite :clim3.properties.paragraph :cost :heavy)
  (check-paragraph-pixels items width align))

(defproperty paragraph.pixels-of-chinese-and-japanese
    ((items (gen-paragraph-items *east-asian-characters*))
     (width (gen-integer-in 70 300)) (align (gen-member :left :center :right)))
    (:suite :clim3.properties.paragraph :cost :heavy)
  (with-test-fonts ()
    (check-paragraph-pixels items width align)))

(defproperty paragraph.accents-stay-with-their-letters
    ((text (gen-mixed-text)) (width (gen-integer-in 0 60)) (scale (gen-member 1 3/2 4/3 2))
     (positions (list (tuple (gen-integer-in -5 70) (gen-integer-in -5 90)) :max-length 9)))
    (:suite :clim3.properties.paragraph)
  "No line begins with a combining character, no place between it and its letter is
found, and several of them are at the same place."
  (with-test-fonts ()
    (let* ((paragraph (clim3:paragraph text :style (aref *text-styles* 0)))
           (root (clim3:wrap (clim3:brick width 90 paragraph)))
           (port (make-instance 'test-port :scale scale)))
      (flet ((inside-p (index)
               ;; After a space, an accent is by itself.
               (and (< 0 index (length text)) (combined-p (char text index))
                    (let ((letter (position-if-not #'combined-p text
                                                   :end index :from-end t)))
                      (and letter (char/= #\Space (char text letter)))))))
        (clim3:connect root port)
        (clim3-framebuffer:update-entry
         (clim3-framebuffer:find-zone-entry port root))
        (loop for (start) in (clim3-ext:paragraph-lines paragraph width)
              do (holds (not (inside-p start))))
        (loop for (hpos vpos) in positions
              do (holds (not (inside-p (clim3-ext:paragraph-index-at paragraph
                                                                     hpos vpos)))))
        (loop for index from 1 below (length text)
              do (when (and (inside-p index) (inside-p (1+ index)))
                   (holds (equal (multiple-value-list
                                  (clim3-ext:paragraph-index-position paragraph index))
                                 (multiple-value-list
                                  (clim3-ext:paragraph-index-position
                                   paragraph (1+ index)))))))))))

;;; A zone that is not visible still decides where the words next to it are.  The
;;; window is often so low that it cuts a line above the zones in it.

(defun build-row-of-items (kind items)
  (ecase kind
    (:paragraph (build-paragraph items))
    (:line
     (let ((line (make-instance 'clim3-text::line :style (aref *text-styles* 0))))
       (loop for (item-kind a b c) in items
             do (if (eq item-kind :zone)
                    (clim3-text::append-child
                     line (first (paragraph-contents (list (list :zone a b)))))
                    (clim3-text::append-chars line a 0 (length a)
                                              (aref *text-styles* b)
                                              (aref *zone-colors* c))))
       line))))

(define-generator gen-items-with-a-zone ()
    (lambda (items) (find :zone items :key #'first))
  (map (lambda (before width height after)
         (append before (list (list :zone width height)) after))
       (list (gen-paragraph-item) :max-length 2)
       (gen-integer-in 0 60) (gen-integer-in 0 60)
       (list (gen-paragraph-item) :max-length 2)))

(defproperty paragraph.words-move-when-a-zone-changes
    ((kind (gen-member :paragraph :line))
     (items (gen-items-with-a-zone))
     (width (gen-integer-in 20 200)) (height (gen-integer-in 4 30))
     (changes (list (tuple (gen-natural) (gen-member 0 7 30) (gen-member 0 2 12))
                    :min-length 1 :max-length 5)))
    (:suite :clim3.properties.paragraph)
  (let* ((row (build-row-of-items kind items))
         (zones (clim3:children row)))
    (with-window (entry (clim3:wrap row) width height)
      (loop for (number zone-width zone-height) in changes
            for zone = (nth (mod number (length zones)) zones)
            do (setf (clim3:hsprawl zone)
                     (clim3-sprawl:sprawl zone-width zone-width zone-width)
                     (clim3:vsprawl zone)
                     (clim3-sprawl:sprawl zone-height zone-height zone-height))
               (clim3-framebuffer:update-entry entry)
               (holds (null (first-difference
                             (shown-pixels entry)
                             (clim3-framebuffer:render-zone entry width height))))))))

(defproperty paragraph.characters-are-found
    ((items (gen-paragraph-items)) (width (gen-integer-in 0 300))
     (align (gen-member :left :center :right)) (index (gen-natural)))
    (:suite :clim3.properties.paragraph)
  (with-paragraph (paragraph port items :align align)
    (let* ((cells (paragraph-cells items))
           (index (mod index (1+ (length cells))))
           (vpos 0))
      (clim3-ext:impose-size paragraph width (reference-height port cells width))
      (multiple-value-bind (found-hpos found-vpos found-height)
          (clim3-ext:paragraph-index-position paragraph index)
        (loop for ((start end) next) on (reference-lines port cells width)
              for height = (multiple-value-call #'+
                             (reference-line-dimensions port cells start end))
              until (or (null next) (< index (first next)))
              do (incf vpos height)
              finally
                 (holds (= found-vpos vpos))
                 (holds (= found-height height))
                 (holds (= found-hpos
                           (+ (reference-line-position port cells start end align
                                                       width)
                              (cells-width port (subseq cells start
                                                        (min index end)))))))
        ;; Different places can have the same position.
        (let ((found (clim3-ext:paragraph-index-at
                      paragraph found-hpos (+ found-vpos (floor found-height 2)))))
          (holds (<= 0 found (length cells)))
          (multiple-value-bind (hpos vpos)
              (clim3-ext:paragraph-index-position paragraph found)
            ;; The end of a line in the middle of a word is also the beginning
            ;; of the next one, and there can be spaces that are not shown.
            (holds (or (and (= hpos found-hpos) (= vpos found-vpos))
                       (= vpos (+ found-vpos found-height))))))))))

;;; A transcript that wraps has the same contents as one that does not.

(defproperty paragraph.transcript-has-the-same-lines
    ((operations (list (gen-output-operation 0) :max-length 12))
     (width (gen-integer-in 0 300)))
    (:suite :clim3.properties.paragraph)
  "The reference for the height does not know stops."
  (with-transcript (transcript stream)
    (let* ((operations (remove :tab operations :key #'first))
           (wrapping (clim3:transcript :style (aref *text-styles* 0) :wrap t
                                       :color (aref *zone-colors* 0)))
           (wrapping-stream (clim3:make-text-output-stream wrapping))
           (port (make-instance 'test-port))
           (clim3:*port* port)
           (root (clim3:vscroll wrapping)))
      (dolist (operation operations)
        (run-output-operation stream operation)
        (run-output-operation wrapping-stream operation))
      (holds (equal (transcript-cells wrapping) (transcript-cells transcript)))
      (clim3:connect root port)
      (lay-out-visible root width *all-of-it*)
      (holds (= (clim3:height wrapping)
                (loop for cells in (transcript-cells wrapping)
                      sum (if (eq (first (first cells)) :block)
                              (third (first cells))
                              (reference-height port cells width))))))))

;;; A paragraph can take the output of a stream as well, with a newline for each
;;; new line.

(defproperty paragraph.is-a-sink
    ((operations (list (gen-output-operation 0) :max-length 12)))
    (:suite :clim3.properties.paragraph)
  (with-transcript (transcript stream)
    (let* ((operations (remove :block operations :key #'first))
           (paragraph (clim3:paragraph "" :style (aref *text-styles* 0)
                                          :color (aref *zone-colors* 0)))
           (paragraph-stream (clim3:make-text-output-stream paragraph)))
      (dolist (operation operations)
        (run-output-operation stream operation)
        (run-output-operation paragraph-stream operation)
        (holds (= (sb-gray:stream-line-column paragraph-stream)
                  (sb-gray:stream-line-column stream))))
      (let ((lines (list '())))
        (dolist (cell (line-cells paragraph))
          (if (eql (first cell) #\Newline)
              (push '() lines)
              (push cell (first lines))))
        (setf lines (reverse (mapcar #'reverse lines)))
        ;; The transcript has no line after the last newline.
        (when (null (clim3-text::open-line transcript))
          (setf lines (butlast lines)))
        (holds (equal lines (transcript-cells transcript))))
      (clim3-ext:clear-sink paragraph)
      (holds (null (line-cells paragraph)))
      (holds (= 0 (sb-gray:stream-line-column paragraph-stream))))))
