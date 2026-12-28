(cl:in-package #:clim3-properties)

;;; Set CLIM3_BIDI_UCD to the share/unicode directory of nixpkgs'
;;; unicode-character-database to include both complete UAX #9 test files.

(defun bidi-tokens (field)
  (remove "" (uiop:split-string field :separator '(#\Space #\Tab)) :test #'string=))

(defun bidi-numbers (field)
  (loop for token in (bidi-tokens field)
        collect (unless (string= token "x") (parse-integer token))))

(defun bidi-representatives ()
  (loop for char across (concatenate 'string "aאج3٣ +$,!"
                                     (bidi-chars 9 10 #xad #x300 #x202a #x202b #x202c
                                                 #x202d #x202e #x2066 #x2067 #x2068 #x2069))
        collect (cons (symbol-name (clim3-characters:bidi-class char)) char)))

(defun check-bidi-file (path character-test-p)
  (let ((representatives (bidi-representatives))
        (levels nil) (order nil) (number 0) (cases 0) (failures 0))
    (labels ((check (string direction &optional base)
               (incf cases)
               (let* ((paragraph (clim3-bidi:resolve-paragraph string :direction direction))
                      (line (clim3-bidi:resolve-line paragraph))
                      (actual-levels (loop for i below (length string)
                                           collect (clim3-bidi:level-at line i)))
                      (actual-order (loop for i below (clim3-bidi:visual-length line)
                                          collect (clim3-bidi:logical-index line i))))
                 (unless (and (or (not base) (= base (clim3-bidi:paragraph-level paragraph)))
                              (equal levels actual-levels) (equal order actual-order))
                   (when (<= (incf failures) 5)
                     (format t "~&~A:~D ~S: expected ~S / ~S / ~S, got ~S / ~S / ~S~%"
                             (file-namestring path) number direction base levels order
                             (clim3-bidi:paragraph-level paragraph) actual-levels actual-order)))))
             (by-character (data)
               (destructuring-bind (codes direction base expected indices)
                   (uiop:split-string data :separator ";")
                 (setf levels (bidi-numbers expected) order (bidi-numbers indices))
                 (check (map 'string (lambda (s) (code-char (parse-integer s :radix 16)))
                             (bidi-tokens codes))
                        (nth (parse-integer direction) '(:ltr :rtl :auto)) (parse-integer base))))
             (by-class (data)
               (destructuring-bind (classes bits) (uiop:split-string data :separator ";")
                 (let ((string (map 'string (lambda (s) (cdr (assoc s representatives :test #'string=)))
                                    (bidi-tokens classes)))
                       (mask (parse-integer bits :radix 16)))
                   (loop for direction in '(:auto :ltr :rtl) for bit from 0
                         when (logbitp bit mask) do (check string direction))))))
      (with-open-file (stream path :external-format :utf-8)
        (loop for data = (read-line stream nil) while data
              do (incf number)
                 (cond ((or (zerop (length data)) (char= (char data 0) #\#)))
                       ((uiop:string-prefix-p "@Levels:" data)
                        (setf levels (bidi-numbers (subseq data 8))))
                       ((uiop:string-prefix-p "@Reorder:" data)
                        (setf order (bidi-numbers (subseq data 9))))
                       ((char= (char data 0) #\@))
                       (character-test-p (by-character data))
                       (t (by-class data))))))
    (format t "~&~A: ~D cases, ~D failures~%" (file-namestring path) cases failures)
    (5am:is (plusp cases))
    (5am:is (zerop failures))))

(when (environment-value "CLIM3_BIDI_UCD")
  (5am:def-test bidi.unicode-conformance (:suite :clim3.properties.bidi)
    (let ((directory (uiop:ensure-directory-pathname (environment-value "CLIM3_BIDI_UCD"))))
      (check-bidi-file (merge-pathnames "BidiCharacterTest.txt" directory) t)
      (check-bidi-file (merge-pathnames "BidiTest.txt" directory) nil))))
