(cl:in-package #:clim3-properties)

;;; Output operations
;;;
;;;   (:string string)    WRITE-STRING; may contain newlines and tabs
;;;   (:chars string)     WRITE-CHAR of each character
;;;   (:terpri) (:fresh-line)
;;;   (:column n)         advance to a column
;;;   (:zone width height)
;;;   (:style i operations) (:color i operations)
;;;   (:inside operations)  the output becomes the child of a wrap zone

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
           (:column (typep (first arguments) '(integer 0 20)))
           (:zone (every (lambda (size) (typep size '(integer 0 30))) arguments))
           ((:style :color) (and (typep (first arguments) '(integer 0 3))
                                 (every #'output-operation-p (second arguments))))
           (:inside (every #'output-operation-p (first arguments)))))
       t))

(define-generator gen-output-string () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *transcript-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *transcript-characters*))) :max-length 8)))

(defun gen-output-leaf ()
  (generator (frequency (4 (tuple :string (gen-output-string)))
                        (1 (tuple :chars (gen-output-string)))
                        (2 (tuple :terpri))
                        (2 (tuple :fresh-line))
                        (1 (tuple :column (gen-integer-in 0 20)))
                        (1 (tuple :zone (gen-integer-in 0 30) (gen-integer-in 0 30))))))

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
                    (1 (tuple :inside (inner))))))))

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
        (:zone (clim3:with-output-as-zone
                   (stream (clim3:brick (first arguments) (second arguments)
                                        (clim3:opaque (aref *zone-colors* 5))))))
        (:style (clim3:with-text-style (stream (aref *partial-styles* (first arguments)))
                  (run-all (second arguments))))
        (:color (clim3:with-text-color (stream (aref *zone-colors* (first arguments)))
                  (run-all (second arguments))))
        (:inside (clim3:with-output-as-zone (stream (clim3:wrap))
                   (run-all (first arguments))))))))

;;; The model: the lines, newest first, each a list of cells, newest first. A
;;; cell is (char style color), (:zone width height) or (:inside lines).

(defstruct (output (:copier nil))
  (lines '())
  (open-p nil))

(defun output-add (output cell)
  (unless (output-open-p output)
    (push '() (output-lines output))
    (setf (output-open-p output) t))
  (push cell (first (output-lines output))))

(defun output-newline (output)
  (unless (output-open-p output)
    (push '() (output-lines output)))
  (setf (output-open-p output) nil))

(defun output-column (output)
  (if (output-open-p output) (length (first (output-lines output))) 0))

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
        (:fresh-line (unless (zerop (output-column output)) (output-newline output)))
        (:column (loop while (< (output-column output) (first arguments))
                       do (add-char #\Space)))
        (:zone (output-add output operation))
        (:style (run-all (second arguments)
                         (clim3:merge-text-styles
                          (aref *partial-styles* (first arguments)) style)
                         color output))
        (:color (run-all (second arguments) style
                         (aref *zone-colors* (first arguments)) output))
        (:inside (let ((inner (make-output)))
                   (run-all (first arguments) style color inner)
                   (output-add output (list :inside (output-cells inner)))))))))

(defun output-cells (output)
  (mapcar #'reverse (reverse (output-lines output))))

(defun line-cells (line)
  (loop for item across (clim3-text::items line)
        append (typecase item
                 (clim3-text::run
                  (loop for char across (clim3-text:chars item)
                        collect (list char (clim3-text:style item)
                                      (clim3-text::color item))))
                 (clim3:wrap
                  (list (list :inside (transcript-cells (clim3:child item)))))
                 (t
                  (list (list :zone
                              (clim3-sprawl:size (clim3:hsprawl item))
                              (clim3-sprawl:size (clim3:vsprawl item))))))))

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
        (holds (eq (sb-gray:stream-start-line-p stream)
                   (zerop (output-column model)))))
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
             (open-p (plusp (sb-gray:stream-line-column stream)))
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

(defun reference-line (pixels cells default-style port hpos vpos)
  "Paint a line and return its height."
  (let* ((runs '()) (pen 0) (left 0) (ascent 0) (depth 0))
    (flet ((note-style (style)
             (setf ascent (max ascent (clim3:text-style-ascent port style))
                   depth (max depth (1+ (clim3:text-style-descent port style))))))
      (unless cells
        (note-style default-style))
      (loop while cells
            for first = (first cells)
            do (if (eq (first first) :zone)
                   (destructuring-bind (width height) (rest (pop cells))
                     (push (list :zone pen width height) runs)
                     (setf ascent (max ascent height))
                     (incf pen width))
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
                     (setf cells (nthcdr count cells))))))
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
              (incf vpos (reference-line pixels cells (aref *text-styles* 0)
                                         port 5 vpos)))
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
    ((kind (gen-member :style :color :inside)) (before (gen-text)))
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
