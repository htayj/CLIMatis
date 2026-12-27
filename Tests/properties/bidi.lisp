(cl:in-package #:clim3-properties)

(defun bidi-chars (&rest codes)
  (map 'string #'code-char codes))

(defparameter *bidi-characters*
  (concatenate 'string "abcאבج3٣ +$,.!?()<[]>"
               (bidi-chars 9 #xad #x300 #x5b0 #x200d #x202a #x202b #x202c
                           #x202d #x202e #x2066 #x2067 #x2068 #x2069)))

(define-generator gen-bidi-string (&optional (characters *bidi-characters*)) #'stringp
  (map (lambda (indices) (map 'string (lambda (i) (char characters i)) indices))
       (list (gen-integer-in 0 (1- (length characters))) :max-length 80)))

(defun check-bidi-line (string line)
  (let ((x 0) (start (clim3-bidi:line-start line)) (end (clim3-bidi:line-end line)))
    (clim3-bidi:map-runs
     (lambda (from to level position)
       (holds (= position x))
       (holds (<= start from (1- to) (1- end)))
       (loop for j below (- to from)
             for i = (if (evenp level) (+ from j) (- to j 1))
             do (holds (= level (clim3-bidi:level-at line i)))
                (holds (= i (clim3-bidi:logical-index line x)))
                (incf x)))
     line)
    (holds (= x (clim3-bidi:visual-length line)))
    (loop for i from start below end
          for level = (clim3-bidi:level-at line i)
          for position = (clim3-bidi:visual-position line i)
          for class = (sb-unicode:bidi-class (char string i))
          do (if (member class '(:lro :rlo :lre :rle :pdf :bn))
                 (holds (and (null level) (null position)))
                 (let ((left (if (oddp level) (1+ i) i))
                       (right (if (oddp level) i (1+ i))))
                   (holds (<= 0 level 126))
                   (holds (= i (clim3-bidi:logical-index line position)))
                   (holds (= left (nth-value 1 (clim3-bidi:logical-edges line position))))
                   (holds (= right (clim3-bidi:logical-edges line (1+ position))))
                   (holds (= position (nth-value (if (oddp level) 0 1)
                                                 (clim3-bidi:caret-edges line left))))
                   (holds (= (1+ position) (nth-value (if (oddp level) 1 0)
                                                      (clim3-bidi:caret-edges line right)))))))
    (loop for i below x for index = (clim3-bidi:logical-index line i)
          do (holds (= i (clim3-bidi:visual-position line index))))))

(defproperty bidi.runs-and-edges
    ((string (gen-bidi-string)) (direction (gen-member :auto :ltr :rtl))
     (a (gen-natural)) (b (gen-natural)))
    (:suite :clim3.properties.bidi)
  (let* ((original (copy-seq string))
         (paragraph (clim3-bidi:resolve-paragraph string :direction direction))
         (length (length string))
         (a (mod a (1+ length))) (b (mod b (1+ length))))
    (check-bidi-line string (clim3-bidi:resolve-line paragraph :start (min a b) :end (max a b)))
    (check-bidi-line string (clim3-bidi:resolve-line paragraph))
    (holds (string= string original))))

(defproperty bidi.left-to-right-is-free-of-maps
    ((string (gen-bidi-string "abC123.$(!) é漢カᄒ́")) (direction (gen-member :auto :ltr)))
    (:suite :clim3.properties.bidi)
  (let* ((paragraph (clim3-bidi:resolve-paragraph string :direction direction))
         (line (clim3-bidi:resolve-line paragraph)))
    (holds (clim3-bidi:simple-ltr-p string))
    (holds (null (clim3-bidi::paragraph-levels paragraph)))
    (holds (null (clim3-bidi::line-order line)))
    (holds (string= string (clim3-bidi:visual-string string line)))
    (loop for i below (length string)
          do (holds (zerop (clim3-bidi:level-at line i)))
             (holds (= i (clim3-bidi:visual-position line i))))))

(defproperty bidi.letters-and-digits
    ((string (gen-bidi-string "aאج3٣")) (direction (gen-member :ltr :rtl)))
    (:suite :clim3.properties.bidi)
  (let ((paragraph (clim3-bidi:resolve-paragraph string :direction direction))
        (left (if (eq direction :ltr) 0 2))
        (strong direction))
    (loop for char across string for i from 0
          for expected = (ecase char
                           (#\a (setf strong :ltr) left)
                           ((#\א #\ج) (setf strong :rtl) 1)
                           (#\3 (if (eq strong :ltr) left 2))
                           (#\٣ 2))
          do (holds (= expected (clim3-bidi:level-at paragraph i))))))

(defproperty bidi.brackets-follow-their-contents
    ((pair (gen-member "()" "[]" "⟨⟩" "〈〉" "〈〉" "⦍⦐"))
     (word (gen-member "א" "اب" "אב")) (joiner (gen-boolean)))
    (:suite :clim3.properties.bidi)
  (let* ((mark (bidi-chars #x331))
         (string (concatenate 'string "א" (subseq pair 0 1) mark word (subseq pair 1)
                              (if joiner (bidi-chars #x200d) "") mark))
         (line (clim3-bidi:resolve-line (clim3-bidi:resolve-paragraph string :direction :ltr))))
    (loop for char across string for i from 0
          do (holds (eql (unless (= (char-code char) #x200d) 1) (clim3-bidi:level-at line i))))))

(define-planted-defect bidi.brackets-are-ordinary-neutrals
    (:suite :clim3.properties.bidi :function clim3-bidi::resolve-brackets)
  (lambda (string classes indices types embedding sos)
    (declare (ignore string classes indices types embedding sos))
    nil))

(define-regression bidi.brackets-follow-their-contents.mark-after-a-joiner
  bidi.brackets-follow-their-contents "()" "אב" t)

(defproperty bidi.isolates-hide-the-first-strong-character
    ((inner (gen-member "א" "a" "ج")) (outer (gen-member "א" "a"))
     (depth (gen-integer-in 1 12)))
    (:suite :clim3.properties.bidi)
  (let* ((string (concatenate 'string (make-string depth :initial-element (code-char #x2068))
                              inner (make-string depth :initial-element (code-char #x2069)) outer))
         (paragraph (clim3-bidi:resolve-paragraph string))
         (base (if (string= outer "a") 0 1))
         ;; Only the innermost FSI sees INNER. The others default to LRI.
         (inside (if (= depth 1) base (* 2 (1- depth)))))
    (holds (= base (clim3-bidi:paragraph-level paragraph)))
    (holds (= base (clim3-bidi:level-at paragraph (* 2 depth))))
    (holds (= (if (string= inner "a") (* 2 depth) (1+ (* 2 (ceiling inside 2))))
              (clim3-bidi:level-at paragraph depth)))))

(5am:def-test bidi.breaks-and-mirroring (:suite :clim3.properties.bidi)
  (let* ((text "aאב ג")
         (paragraph (clim3-bidi:resolve-paragraph text))
         (first (clim3-bidi:resolve-line paragraph :end 4))
         (second (clim3-bidi:resolve-line paragraph :start 4)))
    (5am:is (= 0 (clim3-bidi:level-at first 3)))
    (5am:is (= 1 (clim3-bidi:level-at paragraph 3)))
    (5am:is (= 4 (clim3-bidi:logical-index second 0)))
    (5am:is (equal '(1 3) (multiple-value-list (clim3-bidi:caret-edges first 1))))
    (5am:is (equal '(1 3) (multiple-value-list (clim3-bidi:logical-edges first 1)))))
  (let* ((text "(אָב)")
         (line (clim3-bidi:resolve-line (clim3-bidi:resolve-paragraph text))))
    (5am:is (string= "(באָ)" (clim3-bidi:visual-string text line :combine-marks t))))
  (5am:signals error (clim3-bidi:resolve-paragraph (format nil "a~%b"))))
