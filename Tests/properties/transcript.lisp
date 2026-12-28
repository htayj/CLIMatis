(cl:in-package #:clim3-properties)

;;; Output operations
;;;
;;;   (:string string)    WRITE-STRING; may contain newlines and tabs
;;;   (:chars string)     WRITE-CHAR of each character
;;;   (:terpri) (:fresh-line)
;;;   (:column n)         advance to a column
;;;   (:tab n)             a stop at N units
;;;   (:zone width height)
;;;   (:style i operations) (:color i operations)
;;;   (:inside operations)  the output becomes the child of a wrap zone
;;;   (:block width height)  a zone that is a line of its own
;;;   (:inside-block operations)  the same for the output of the operations
;;;   (:margins left right operations)
;;;   (:fill width operations)  the width can be NIL
;;;   (:present gem operations)
;;;   (:collect operations)  the output is collected in a zone, and then inserted

(defparameter *transcript-characters* (format nil "ab f~%.~C" #\Tab))

(defparameter *partial-styles*
  (vector (clim3:make-text-style nil :bold nil)
          (clim3:make-text-style :serif :italic nil)
          (clim3:make-text-style nil nil :larger)
          (clim3:make-text-style "Camfer" :roman 9)))

(defun output-operation-p (operation)
  (and (consp operation)
       (destructuring-bind (kind &rest arguments) operation
         (case kind
           ((:string :chars) (stringp (first arguments)))
           ((:terpri :fresh-line) (null arguments))
           (:tab (typep (first arguments) '(integer 0 80)))
           (:column (typep (first arguments) '(integer 0 20)))
           ((:zone :block)
            (every (lambda (size) (typep size '(integer 0 30))) arguments))
           ((:style :color) (and (typep (first arguments) '(integer 0 3))
                                 (every #'output-operation-p (second arguments))))
           (:margins (and (typep (first arguments) '(integer 0 20))
                          (typep (second arguments) '(integer 0 20))
                          (every #'output-operation-p (third arguments))))
           (:fill (and (typep (first arguments) '(or null (integer 0 200)))
                       (every #'output-operation-p (second arguments))))
           (:present (and (integerp (first arguments))
                          (every #'output-operation-p (second arguments))))
           ((:inside :inside-block :collect)
            (every #'output-operation-p (first arguments)))))
       t))

(define-generator gen-output-string () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *transcript-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *transcript-characters*))) :max-length 8)))

(defun gen-output-leaf ()
  (generator (frequency (6 (tuple :string (gen-output-string)))
                        (1 (tuple :chars (gen-output-string)))
                        (2 (tuple :terpri))
                        (2 (tuple :fresh-line))
                        (1 (tuple :column (gen-integer-in 0 20)))
                        (1 (tuple :tab (gen-integer-in 0 80)))
                        (1 (tuple :zone (gen-integer-in 0 30) (gen-integer-in 0 30)))
                        (1 (tuple :block (gen-integer-in 0 30) (gen-integer-in 0 30))))))

(define-generator gen-output-operation (&optional (depth 2)) #'output-operation-p
  (if (zerop depth)
      (gen-output-leaf)
      (flet ((inner ()
               (generator
                (chain () (generator (list (gen-output-operation (1- depth))
                                           :max-length 4))))))
        (generator
         (frequency (4 (gen-output-leaf))
                    (1 (tuple :style (gen-integer-in 0 3) (inner)))
                    (1 (tuple :color (gen-integer-in 0 3) (inner)))
                    (1 (tuple :margins (gen-integer-in 0 20) (gen-integer-in 0 20) (inner)))
                    (1 (tuple :fill (gen-member nil 0 60 200) (inner)))
                    (2 (tuple :present (gen-integer-in 0 9) (inner)))
                    (1 (tuple :inside (inner)))
                    (1 (tuple :inside-block (inner)))
                    (2 (tuple :collect (inner))))))))

(defun run-output-operation (stream operation)
  (destructuring-bind (kind &rest arguments) operation
    (flet ((run-all (operations)
             (dolist (operation operations)
               (run-output-operation stream operation))))
      (ecase kind
        (:string (write-string (first arguments) stream))
        (:chars (loop for char across (first arguments) do (write-char char stream)))
        (:terpri (terpri stream))
        (:fresh-line (fresh-line stream))
        (:column (sb-gray:stream-advance-to-column stream (first arguments)))
        (:tab (clim3:tab-to stream (first arguments)))
        (:zone (clim3:with-output-as-zone
                   (stream (clim3:brick (first arguments) (second arguments)
                                        (clim3:opaque (aref *zone-colors* 5))))))
        (:block (clim3:with-output-as-zone
                    (stream (clim3:brick (first arguments) (second arguments)
                                         (clim3:opaque (aref *zone-colors* 5)))
                     :block t)))
        (:collect (clim3:with-output-as-zone
                      (stream (clim3:with-output-to-zone (stream)
                                (run-all (first arguments))))))
        (:inside-block (clim3:with-output-as-zone (stream (clim3:wrap) :block t)
                         (run-all (first arguments))))
        (:margins (clim3:with-margins (stream :left (first arguments)
                                              :right (second arguments))
                    (run-all (third arguments))))
        (:fill (clim3:with-filled-output (stream :width (first arguments))
                 (run-all (second arguments))))
        (:present (clim3:with-output-as-presentation (stream (first arguments))
                    (run-all (second arguments))))
        (:style (clim3:with-text-style (stream (aref *partial-styles* (first arguments)))
                  (run-all (second arguments))))
        (:color (clim3:with-text-color (stream (aref *zone-colors* (first arguments)))
                  (run-all (second arguments))))
        (:inside (clim3:with-output-as-zone (stream (clim3:wrap))
                   (run-all (first arguments))))))))

;;; The model: the lines, newest first, each a list of cells, newest first. A
;;; cell is (char style color), (:zone width height), (:inside lines),
;;; (:row cells), (:tab n), (:presented gem cells), or (:framed gem cell). The only cell of a line that is a block begins with :BLOCK or
;;; :INSIDE-BLOCK instead. If a line or a block has margins, its first cell is
;;; (:margins left right). A line that is filled to a width of its own
;;; begins with (:fill width) after that.

(defvar *model-margins* '(0 0))

;;; NIL, or a list of the width.
(defvar *model-fill* nil)

(defun cell-columns (cell)
  "The number of characters that CELL counts as."
  (case (first cell)
    ((:margins :fill :tab) 0)
    (:presented (reduce #'+ (third cell) :key #'cell-columns))
    (t 1)))

(defun margin-cells (left right)
  (if (= 0 left right) '() (list (list :margins left right))))

(defstruct (output (:copier nil))
  (lines '())
  (open-p nil))

(defun output-start-line (output)
  (push (append (if *model-fill*
                    (list (list :fill (or (first *model-fill*)
                                          (max 0 (- 600 (reduce #'+ *model-margins*))))))
                    '())
                (apply #'margin-cells *model-margins*))
        (output-lines output)))

(defun output-add (output cell)
  (unless (output-open-p output)
    (output-start-line output)
    (setf (output-open-p output) t))
  (push cell (first (output-lines output))))

(defun output-newline (output)
  (unless (output-open-p output)
    (output-start-line output))
  (setf (output-open-p output) nil))

(defun output-block (output cell)
  (setf (output-open-p output) nil)
  (let ((*model-fill* nil))
    (output-start-line output))
  (push cell (first (output-lines output))))

(defun output-row-p (output)
  "Return true if no newline and no block has been written."
  (or (null (output-lines output))
      (and (output-open-p output) (null (rest (output-lines output))))))

(defun output-column (output)
  (if (output-open-p output)
      (reduce #'+ (first (output-lines output)) :key #'cell-columns)
      0))

(defun output-start-line-p (output)
  (not (output-open-p output)))

(defun model-output (output operation style color)
  (flet ((add-char (char)
           (case char
             (#\Newline (output-newline output))
             (#\Tab (loop do (output-add output (list #\Space style color))
                          until (zerop (mod (output-column output) 8))))
             (t (output-add output (list char style color)))))
         (run-all (operations style color output)
           (dolist (operation operations)
             (model-output output operation style color))))
    (destructuring-bind (kind &rest arguments) operation
      (ecase kind
        ((:string :chars) (map nil #'add-char (first arguments)))
        (:terpri (output-newline output))
        (:fresh-line (unless (output-start-line-p output) (output-newline output)))
        (:column (loop while (< (output-column output) (first arguments))
                       do (add-char #\Space)))
        ((:zone :tab) (output-add output operation))
        (:block (output-block output operation))
        (:fill (let ((*model-fill* (list (first arguments))))
                 (run-all (second arguments) style color output)))
        (:margins (let ((*model-margins* (mapcar #'+ *model-margins* arguments))
                        (*model-fill*
                          (if (first *model-fill*)
                              (list (max 0 (- (first *model-fill*)
                                              (first arguments) (second arguments))))
                              *model-fill*)))
                    (run-all (third arguments) style color output)))
        (:style (run-all (second arguments)
                         (clim3:merge-text-styles
                          (aref *partial-styles* (first arguments)) style)
                         color output))
        (:color (run-all (second arguments) style
                         (aref *zone-colors* (first arguments)) output))
        ((:inside :inside-block :collect :present)
         (let ((inner (make-output)))
           (let ((*model-margins* '(0 0))
                 (*model-fill* nil))
             (run-all (alexandria:lastcar arguments) style color inner))
           (let ((cells (output-cells inner)))
             (cond ((eq kind :present)
                    (output-add
                     output
                     (cond ((not (output-row-p inner))
                            (list :framed (first arguments) (list :inside cells)))
                           ((find :fill (first cells) :key #'first)
                            (list :framed (first arguments) (list :row (first cells))))
                           (t
                            (list :presented (first arguments) (first cells))))))
                   ((eq kind :inside-block)
                    (output-block output (list :inside-block cells)))
                   ((and (eq kind :collect) (output-row-p inner))
                    (output-add output (list :row (first cells))))
                   (t
                    (output-add output (list :inside cells)))))))))))

(defun output-cells (output)
  (mapcar #'reverse (reverse (output-lines output))))

(defun brick-size (zone)
  (list (clim3-sprawl:size (clim3:hsprawl zone))
        (clim3-sprawl:size (clim3:vsprawl zone))))

(defun cells-of-row (row)
  (append (let ((format (clim3-text::line-format row)))
            (margin-cells (clim3-text::left-margin format)
                          (clim3-text::right-margin format)))
          (let ((fill-width (clim3-text::wrap-width (clim3-text::line-format row))))
            (if fill-width (list (list :fill fill-width)) '()))
          (item-cells row)))

(defun zone-cells (zone)
  "A list of the cell for a zone in a line."
  (list (etypecase zone
          (clim3:standard-presentation
           (list :framed (clim3:gem zone)
                 (first (zone-cells (find-if-not (lambda (child) (typep child 'clim3:wrap))
                                                 (clim3:children zone))))))
          (clim3:wrap (list :inside (transcript-cells (clim3:child zone))))
          (clim3:transcript (list :inside (transcript-cells zone)))
          (clim3-ext:presented-line (list :presented (clim3:gem zone) (cells-of-row zone)))
          (clim3-text::row (list :row (cells-of-row zone)))
          (clim3:brick (list* :zone (brick-size zone))))))

(defun item-cells (row)
  (loop for item across (clim3-text::items row)
        append (etypecase item
                 (clim3-text::run
                  (loop for char across (clim3-text:chars item)
                        collect (list char (clim3-text:style item)
                                      (clim3-text::color item))))
                 (integer (list (list :tab item)))
                 (clim3:zone (zone-cells item)))))

(defun line-cells (line)
  (etypecase line
    (clim3-text::row (cells-of-row line))
    (clim3-text::indented (append (margin-cells (clim3-text::left line)
                                                (clim3-text::right line))
                                  (line-cells (clim3:child line))))
    (clim3:wrap (list (list :inside-block (transcript-cells (clim3:child line)))))
    (clim3:brick (list (list* :block (brick-size line))))))

(defun transcript-lines (transcript)
  (loop for i below (clim3:zone-count transcript)
        collect (clim3:find-zone transcript i)))

(defun transcript-cells (transcript)
  (mapcar #'line-cells (transcript-lines transcript)))

(defmacro with-transcript ((transcript stream) &body body)
  `(let* ((,transcript (clim3:transcript :style (aref *text-styles* 0)
                                         :color (aref *zone-colors* 0)))
          (,stream (clim3:make-text-output-stream ,transcript)))
     ,@body))

(defproperty transcript.lines-match-the-model
    ((operations (list (gen-output-operation) :max-length 12)))
    (:suite :clim3.properties.transcript)
  (with-transcript (transcript stream)
    (let ((model (make-output)))
      (dolist (operation operations)
        (run-output-operation stream operation)
        (model-output model operation (aref *text-styles* 0) (aref *zone-colors* 0))
        (holds (equal (transcript-cells transcript) (output-cells model)))
        (holds (= (sb-gray:stream-line-column stream) (output-column model)))
        (holds (eq (sb-gray:stream-start-line-p stream) (output-start-line-p model))))
      (clim3:clear-transcript transcript)
      (holds (= 0 (clim3:zone-count transcript)
                (sb-gray:stream-line-column stream))))))

(defproperty transcript.appending-leaves-other-lines-alone
    ((before (list (gen-output-operation 0) :max-length 20))
     (text (gen-text)))
    (:suite :clim3.properties.transcript)
  (with-transcript (transcript stream)
    (dolist (operation before)
      (run-output-operation stream operation))
    (flet ((versions ()
             (mapcar (lambda (line) (cons line (clim3-ext:appearance line)))
                     (transcript-lines transcript))))
      (let* ((versions (versions))
             (open-p (not (null (clim3-text::open-line transcript))))
             (finished (if open-p (butlast versions) versions)))
        (write-string text stream)
        (loop for (line . version) in finished
              for (new-line . new-version) in (versions)
              do (holds (eq line new-line))
                 (holds (equal version new-version)))
        (when (and open-p (string/= text ""))
          (holds (eq (car (alexandria:lastcar versions))
                     (car (alexandria:lastcar (versions)))))
          (holds (not (equal (cdr (alexandria:lastcar versions))
                             (cdr (alexandria:lastcar (versions)))))))
        (holds (= (clim3:zone-count transcript)
                  (+ (length finished)
                     (if (or open-p (string/= text "")) 1 0))))))))

;;; The reference for the pixels: the items of each line, one after the other on
;;; the baseline of the line. Characters come first, because zones are on top.

(defun reference-block (pixels width height hpos vpos)
  (loop for row from vpos below (+ vpos height)
        do (loop for column from hpos below (+ hpos width)
                 do (setf (aref pixels row column)
                          (reference-pixel (aref *zone-colors* 5)))))
  height)

(defun reference-line (pixels cells default-style port hpos vpos)
  "Paint a line and return its height."
  (let ((runs '()) (pen 0) (left 0) (ascent 0) (depth 0)
        ;; What the ink left of the line moves everything before the first stop by.
        (indentation nil))
    (flet ((note-style (style)
             (setf ascent (max ascent (clim3:text-style-ascent port style))
                   depth (max depth (1+ (clim3:text-style-descent port style))))))
      (when (every (lambda (cell) (eq (first cell) :tab)) cells)
        (note-style default-style))
      (loop while cells
            for first = (first cells)
            do (case (first first)
                 (:tab
                  (unless indentation
                    (setf indentation (- left)
                          left 0
                          runs (loop for (kind pen . rest) in runs
                                     collect (list* kind (+ pen indentation) rest)))
                    (incf pen indentation))
                  (setf pen (max pen (second (pop cells)))))
                 (:zone
                   (destructuring-bind (width height) (rest (pop cells))
                     (push (list :zone pen width height) runs)
                     (setf ascent (max ascent height))
                     (incf pen width)))
                 (t
                   (let* ((count (or (position-if-not
                                      (lambda (cell)
                                        (and (characterp (first cell))
                                             (equal (rest cell) (rest first))))
                                      cells)
                                     (length cells)))
                          (text (map 'string #'first (subseq cells 0 count)))
                          (style (second first)))
                     (push (list text pen style (third first)) runs)
                     (setf left (min left (+ pen (clim3:text-ink-extents port style text))))
                     (incf pen (clim3:text-width port style text))
                     (note-style style)
                     (setf cells (nthcdr count cells)))))))
    (setf runs (reverse runs))
    (loop for (text pen style color) in runs
          do (when (stringp text)
               (reference-text pixels text (clim3-ext:text-style-font port style) color
                               (+ hpos (- left) pen)
                               (+ vpos (- ascent (clim3:text-style-ascent port style))))))
    (loop for (kind pen width height) in runs
          do (when (eq kind :zone)
               (loop for row from (- ascent height) below ascent
                     do (loop for column from (- pen left) below (- (+ pen width) left)
                              do (setf (aref pixels (+ vpos row) (+ hpos column))
                                       (reference-pixel (aref *zone-colors* 5)))))))
    (+ ascent depth)))

(defproperty transcript.pixels-match-the-reference
    ((operations (list (gen-output-operation 0) :max-length 6))
     (style (gen-integer-in 0 3)) (more (list (gen-output-operation 0) :max-length 4)))
    (:suite :clim3.properties.transcript :cost :heavy)
  (with-transcript (transcript stream)
    (let* ((port (make-instance 'test-port))
           (clim3:*port* port)
           (root (clim3:bboard* transcript))
           (width 1200)
           (height 700))
      (clim3:connect root port)
      (let ((entry (clim3-framebuffer:find-zone-entry port root)))
        (setf (clim3:hpos transcript) 5 (clim3:vpos transcript) 3)
        (set-test-entry-size entry width height)
        (dolist (operations (list operations (list (list :style style more))))
          (dolist (operation operations)
            (run-output-operation stream operation))
          (clim3-framebuffer:update-entry entry)
          (let ((pixels (white-pixels width height))
                (vpos 3))
            (dolist (cells (transcript-cells transcript))
              (incf vpos
                    (if (eq (first (first cells)) :block)
                        (reference-block pixels (clim3:width transcript)
                                         (third (first cells)) 5 vpos)
                        (reference-line pixels cells (aref *text-styles* 0)
                                        port 5 vpos))))
            (holds (= (+ 3 (clim3:height transcript)) vpos))
            (holds (null (first-difference (shown-pixels entry) pixels))))))
      (clim3:disconnect root port))))

(defproperty transcript.format-agrees-with-a-string-stream
    ((data (list (tuple (gen-output-string) (integer)) :max-length 8))
     (column (gen-integer-in 0 20)))
    (:suite :clim3.properties.transcript)
  (flet ((output (data stream)
           (let ((*print-right-margin* 30) (*print-pretty* t))
             (format stream "~a~vT~d~&" (length data) column column)
             (prin1 data stream)
             (format stream "~%~{~<~%~1,20:; ~s~>~}" data)
             (print column stream))))
    ;; A string stream does not expand tabs.
    (let ((data (subst-if "tab" (lambda (object)
                                  (and (stringp object) (find #\Tab object)))
                          data)))
      (with-transcript (transcript stream)
        (output data stream)
        (holds (string= (format nil "~{~a~^~%~}"
                                (mapcar #'clim3-text:line-string
                                        (transcript-lines transcript)))
                        (with-output-to-string (stream) (output data stream))))))))

(defproperty transcript.leaving-restores-the-stream
    ((kind (gen-member :style :color :inside :collect :block :margins :fill
                       :present))
     (before (gen-text)))
    (:suite :clim3.properties.transcript)
  (with-transcript (transcript stream)
    (write-string before stream)
    (catch 'leave
      (ecase kind
        (:style (clim3:with-text-style (stream (aref *partial-styles* 0))
                  (throw 'leave nil)))
        (:color (clim3:with-text-color (stream (aref *zone-colors* 1))
                  (throw 'leave nil)))
        (:inside (clim3:with-output-as-zone (stream (clim3:wrap))
                   (write-string "lost" stream)
                   (throw 'leave nil)))
        (:block (clim3:with-output-as-zone (stream (clim3:wrap) :block t)
                  (write-string "lost" stream)
                  (throw 'leave nil)))
        (:margins (clim3:with-margins (stream :left 5 :right 6)
                    (throw 'leave nil)))
        (:fill (clim3:with-filled-output (stream)
                 (throw 'leave nil)))
        (:present (clim3:with-output-as-presentation (stream 1)
                    (write-string "lost" stream)
                    (throw 'leave nil)))
        (:collect (clim3:with-margins (stream :left 0)
                    (format stream ""))
                  (clim3:with-output-to-zone (stream)
                    (format stream "lost~%lost")
                    (throw 'leave nil)))))
    (write-string "x" stream)
    (holds (equal (transcript-cells transcript)
                  (list (loop for char across (concatenate 'string before "x")
                              collect (list char (aref *text-styles* 0)
                                            (aref *zone-colors* 0))))))))

;;; Text inside other zones is on the same baseline as the text around it, and
;;; zones can be used again after the transcript has been cleared.

(defproperty transcript.embedded-text-shares-the-baseline
    ((outer (gen-text-style)) (inner (gen-text-style)))
    (:suite :clim3.properties.transcript)
  (with-transcript (transcript stream)
    (let* ((port (make-instance 'test-port))
           (clim3:*port* port)
           (outer (aref *text-styles* outer))
           (inner (aref *text-styles* inner))
           (text (clim3-text:text "x" inner (aref *zone-colors* 0)))
           (pile (clim3:pile* text (clim3:opaque (aref *zone-colors* 5))))
           (zone (clim3:wrap pile)))
      (clim3:with-text-style (stream outer)
        (write-string "x" stream)
        (clim3:with-output-as-zone (stream zone)))
      (clim3:connect transcript port)
      (let ((ascent (max (clim3:text-style-ascent port outer)
                         (clim3:text-style-ascent port inner))))
        (holds (= (+ (clim3:vpos zone) (clim3:text-style-ascent port inner)) ascent))
        (holds (= (clim3:hpos zone)
                  (- (clim3:text-width port outer "x")
                     (min 0 (clim3:text-ink-extents port outer "x"))))))
      (clim3:clear-transcript transcript)
      (clim3-framebuffer:update-entries port)
      (clim3:with-output-as-zone (stream zone))
      (clim3-framebuffer:update-entries port)
      (holds (= (clim3:hpos zone) 0))
      (holds (equal (list zone)
                    (clim3:children (clim3:find-zone transcript 0))))
      (clim3:disconnect transcript port))))

;;; A transcript that forgets its first lines

(defproperty transcript.a-limit-keeps-the-last-lines
    ((operations (list (gen-output-operation 1) :max-length 25))
     (limit (gen-integer-in 1 6)))
    (:suite :clim3.properties.transcript)
  (flet ((transcript (limit)
           (clim3:transcript :style (aref *text-styles* 0) :color (aref *zone-colors* 0)
                             :limit limit)))
    (let* ((limited (transcript limit))
           (entire (transcript nil))
           (limited-stream (clim3:make-text-output-stream limited))
           (entire-stream (clim3:make-text-output-stream entire))
           (children '()))
      (dolist (operation operations)
        (run-output-operation limited-stream operation)
        (run-output-operation entire-stream operation)
        (let ((open-p (not (null (clim3-text::open-line limited))))
              (lines (transcript-lines limited)))
          (holds (<= (length lines) (if open-p (1+ limit) limit)))
          (holds (equal (transcript-cells limited)
                        (last (transcript-cells entire) (length lines))))
          (holds (<= (min limit (clim3:zone-count entire)) (length lines)))
          (dolist (line lines)
            (when (typep line '(or clim3-text::row clim3-text::indented))
              (clim3-ext:map-over-children (lambda (child) (pushnew (list child line) children
                                                                    :test #'equal))
                                           line)))
          (loop for (child line) in children
                do (holds (eq (clim3-ext:parent child)
                              (if (member line lines) line nil)))))))))

(5am:test (transcript.lines-beyond-the-limit-are-garbage
           :suite :clim3.properties.transcript)
  (let* ((transcript (clim3:transcript :limit 5))
         (stream (clim3:make-text-output-stream transcript)))
    (call-with-damage-window
     (clim3:vscroll transcript) 100 60 1
     (lambda (entry)
       (let ((lines '()))
         (dotimes (i 30)
           (clim3:present i :stream stream)
           (terpri stream)
           (push (sb-ext:make-weak-pointer
                  (clim3:find-zone transcript (1- (clim3:zone-count transcript))))
                 lines)
           (clim3-framebuffer:update-entry entry))
         (dotimes (i 3)
           (clim3-framebuffer:update-entry entry))
         (sb-ext:gc :full t)
         ;; The stack can contain one of them by accident.
         (5am:is (<= 5 (count-if #'sb-ext:weak-pointer-value lines) 7)))))))

;;; Collecting output

(defun without-fill-cells (cells)
  "CELLS, also those inside other cells, without what says that a line is filled."
  (if (consp cells)
      (mapcar #'without-fill-cells
              (remove-if (lambda (cell) (typep cell '(cons (eql :fill)))) cells))
      cells))

(defproperty transcript.collected-output-is-one-row-if-it-can-be
    ((operations (list (gen-output-operation 1) :max-length 6)) (wrap-p (gen-boolean)))
    (:suite :clim3.properties.transcript)
  (with-transcript (transcript stream)
    (let* ((zone (clim3:with-output-to-zone (stream :wrap wrap-p)
                   (dolist (operation operations)
                     (run-output-operation stream operation))))
           (row (if (typep zone 'clim3-text::row) zone nil))
           (model (make-output)))
      (dolist (operation operations)
        (model-output model operation (aref *text-styles* 0) (aref *zone-colors* 0)))
      (holds (= 0 (clim3:zone-count transcript)))
      (holds (null (clim3-ext:parent zone)))
      (holds (eq (output-row-p model) (not (null row))))
      (dolist (line (if row
                        (list row)
                        (remove-if-not (lambda (line) (typep line 'clim3-text::row))
                                       (transcript-lines zone))))
        (when wrap-p
          (holds (typep line 'clim3:paragraph)))
        (clim3-ext:map-over-children
         (lambda (child) (holds (eq line (clim3-ext:parent child))))
         line))
      (let ((cells (if row (list (cells-of-row row)) (transcript-cells zone)))
            (model-cells (or (output-cells model) (list '()))))
        (if wrap-p
            (holds (equal (without-fill-cells cells) (without-fill-cells model-cells)))
            (holds (equal cells model-cells)))))))

(defproperty transcript.a-block-keeps-its-own-children
    ((deletion (gen-member :clear :limit)) (wrap-p (gen-boolean)) (block-p (gen-boolean)))
    (:suite :clim3.properties.transcript)
  (let* ((transcript (clim3:transcript :wrap wrap-p :limit 1))
         (stream (clim3:make-text-output-stream transcript))
         (icon (clim3:brick 6 6)))
    (if block-p
        (clim3:with-output-as-zone (stream (clim3:paragraph (list "a" icon)) :block t))
        (progn (clim3:with-output-as-zone (stream icon)) (terpri stream)))
    (let ((row (clim3:find-zone transcript 0)))
      (ecase deletion
        (:clear (clim3:clear-transcript transcript))
        (:limit (write-line "next" stream)))
      (holds (null (clim3-ext:parent row)))
      (holds (eq (and block-p row) (clim3-ext:parent icon)))
      (holds (equal (and block-p (list icon)) (clim3:children row)))
      ;; Once a generated paragraph is inserted as a block, its children
      ;; belong to the paragraph, not to the transcript.
      (when (and wrap-p (not block-p))
        (clim3-ext:append-zone row icon))
      (clim3:with-output-as-zone (stream row :block t))
      (holds (eq row (clim3:find-zone transcript 0)))
      (clim3:clear-transcript transcript)
      (holds (null (clim3-ext:parent row)))
      (when (or wrap-p block-p)
        (holds (eq row (clim3-ext:parent icon)))
        (holds (equal (list icon) (clim3:children row)))))))

(defproperty transcript.blocks-fill-the-width
    ((texts (list (gen-text) :max-length 8)) (width (gen-integer-in 40 300))
     (wrap-p (gen-boolean)))
    (:suite :clim3.properties.transcript)
  "A flow is broken at the edge of the transcript, and can be used again."
  (let* ((transcript (clim3:transcript :wrap wrap-p))
         (stream (clim3:make-text-output-stream transcript))
         (flow (clim3:flow (loop repeat 10 collect (clim3:brick 30 5)))))
    (dolist (text texts)
      (write-line text stream))
    (write-string "x" stream)
    (clim3:with-output-as-zone (stream flow :block t))
    (write-string "y" stream)
    (let ((lines (transcript-lines transcript)))
      (holds (= (+ 3 (length texts)) (length lines)))
      (holds (eq flow (nth (1+ (length texts)) lines))))
    (call-with-damage-window
     (clim3:hbrick width (clim3:vscroll transcript)) width 200 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (clim3:offset flow)
       (holds (= width (clim3:width transcript) (clim3:width flow)))
       (holds (= (+ (* 5 (ceiling 10 (floor (+ width 4) 34)))
                    (* 4 (1- (ceiling 10 (floor (+ width 4) 34)))))
                 (clim3:height flow)))))
    (clim3:clear-transcript transcript)
    (clim3:with-output-as-zone (stream flow :block t))
    (holds (equal (list flow) (transcript-lines transcript)))
    (holds (handler-case (progn (clim3:with-output-as-zone (stream flow :block t)) nil)
             (error () t)))
    (holds (= 1 (clim3:zone-count transcript)))))

(defproperty transcript.blocks-in-a-paragraph-are-between-newlines
    ((before (gen-text)) (after (gen-text)))
    (:suite :clim3.properties.transcript)
  (let* ((paragraph (clim3:paragraph before))
         (stream (clim3:make-text-output-stream paragraph))
         (zone (clim3:brick 5 5)))
    (clim3:with-output-as-zone (stream zone :block t))
    (write-string after stream)
    (holds (equal (list zone) (clim3:children paragraph)))
    (holds (string= (format nil "~A~A~%~A" before
                            (if (string= before "") "" #\Newline) after)
                    (clim3-text:line-string paragraph)))))
