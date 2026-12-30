(cl:in-package #:clim3-properties)

;;; Text editors, against the model of the text fields. Here the text has several
;;; lines, and the caret keeps a horizontal position, not a column, when it moves
;;; vertically.

(defun split-lines (text)
  (or (uiop:split-string text :separator '(#\Newline)) (list "")))

(defun position-in-text (text line column)
  "The index in TEXT of COLUMN on LINE."
  (loop repeat line
        for start = 0 then (1+ (position #\Newline text :start start))
        finally (return (+ column
                           (if (zerop line)
                               0
                               (1+ (position #\Newline text :start (or start 0))))))))

(defun line-positions (port string)
  (clim3:text-positions port *text-style* string))

(defparameter *editor-commands*
  (append '(:newline :next-line :previous-line :next-page :previous-page)
          *field-commands*))

(defun editor-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:type :command :copy :cut :paste :click :drag :set :compose
                 :wheel :resize))
       t))

(define-generator gen-editor-operation () #'editor-operation-p
  (frequency (6 (tuple :type (gen-integer-in 0 3)))
             (6 (tuple :command (apply #'gen-member *editor-commands*) (gen-boolean)))
             (6 (tuple :command (gen-member :next-line :previous-line :next-page
                                            :previous-page :newline)
                       (gen-boolean)))
             (1 (tuple :copy))
             (1 (tuple :cut))
             (2 (tuple :paste (gen-edit-text)))
             (2 (tuple :click (gen-natural) (gen-natural) (gen-integer-in 1 3)
                       (gen-boolean)))
             (2 (tuple :drag (gen-natural) (gen-natural) (gen-natural) (gen-natural)
                       (gen-integer-in 1 3)))
             (1 (tuple :set (gen-edit-text)))
             (2 (tuple :compose (gen-field-text) (gen-integer-in 0 5)))
             (2 (tuple :wheel (gen-integer-in -4 4)))
             (1 (tuple :resize (gen-integer-in 60 200) (gen-integer-in 50 200)))))

;;; The rows of a wrapped line. A row is a list of its first column and the one after
;;; its last one. WIDTH is that of the view, or NIL if nothing is wrapped.

(defun reference-break-p (line column)
  "True if a row can end before COLUMN, which is neither 0 nor the end."
  (let ((before (char line (1- column)))
        (base (find-if-not #'clim3-characters:combining-p line :end column :from-end t))
        (after (char line column)))
    (and (char/= after #\Space)
         (not (clim3-characters:combining-p after))
         (or (char= before #\Space)
             (clim3-characters:break-allowed-p (or base before) after)))))

(defun reference-rows (port line width)
  (if (null width)
      (list (list 0 (length line)))
      (let ((positions (line-positions port line))
            (space (max 0 (- width 6))))
        (labels ((extent (start end)
                   ;; Spaces at the end of a row need no space.
                   (let ((last (position #\Space line :start start :end end
                                                      :test-not #'char= :from-end t)))
                     (- (aref positions (if last (1+ last) start))
                        (aref positions start))))
                 (fits-p (start end) (<= (extent start end) space))
                 (combining-p (column)
                   (clim3-characters:combining-p (char line column)))
                 (rows-from (start)
                   (if (or (= start (length line)) (fits-p start (length line)))
                       (list (list start (length line)))
                       (let* ((columns (loop for column from (1- (length line)) above start
                                             collect column))
                              (end (or (find-if (lambda (column)
                                                  (and (reference-break-p line column)
                                                       (fits-p start column)))
                                                columns)
                                       (find-if (lambda (column)
                                                  (and (not (combining-p column))
                                                       (fits-p start column)))
                                                columns)
                                       (position-if-not #'clim3-characters:combining-p line
                                                        :start (1+ start)))))
                         (if end
                             (cons (list start end) (rows-from end))
                             (list (list start (length line))))))))
          (rows-from 0)))))

(defun rows-of-text (port text width)
  "A list of the line, the index where the row starts in TEXT, the first column and
the column after the last one, for each row."
  (loop for line in (split-lines text)
        for start = 0 then (+ start length 1)
        for length = (length line)
        append (loop for (from to) in (reference-rows port line width)
                     collect (list line start from to))))

(defun row-of-index (rows index row-end-p)
  "The number of the row where a caret at INDEX is."
  (or (and row-end-p
           (position-if (lambda (row)
                          (destructuring-bind (line start from to) row
                            (declare (ignore from))
                            (and (< to (length line)) (= index (+ start to)))))
                        rows))
      (position-if (lambda (row)
                     (destructuring-bind (line start from to) row
                       (declare (ignore line to))
                       (<= (+ start from) index)))
                   rows :from-end t)))

(defun row-string (row)
  (destructuring-bind (line start from to) row
    (declare (ignore start))
    (subseq line from to)))

(defun soft-end (row column)
  "The index of COLUMN in the row if it is an end that is not that of the line."
  (destructuring-bind (line start from to) row
    (if (and (= (+ from column) to) (< to (length line)))
        (+ start to)
        nil)))

(defun x-in-row (port row column width)
  (let ((x (aref (line-positions port (row-string row)) column)))
    (if width (min x (max 0 (- width 6))) x)))

(defun editor-model-move-vertically (model port count shift-p &optional width row-end)
  "What moving the caret by COUNT rows does. ROW-END is the index of a caret that is
at the end of a row. Return what it is after that."
  (let* ((rows (rows-of-text port (edit-model-text model) width))
         (point (edit-model-point model))
         (number (row-of-index rows point (eql point row-end)))
         (selecting (field-model-selecting model)))
    (when (and shift-p (null selecting))
      (setf (edit-model-mark model) (edit-model-point model)
            (field-model-selecting model) :extended))
    (unless (eq (edit-model-kind model) :vertical)
      (destructuring-bind (line start from to) (nth number rows)
        (declare (ignore line to))
        (setf (edit-model-goal model)
              (x-in-row port (nth number rows) (- point start from) width))))
    (unless (or shift-p (eq selecting :mark))
      (setf (field-model-selecting model) nil))
    (setf (edit-model-kind model) :vertical)
    (let* ((row (nth (max 0 (min (1- (length rows)) (+ number count))) rows))
           (column (nearest-column (line-positions port (row-string row))
                                   (edit-model-goal model))))
      (setf (edit-model-point model) (+ (second row) (third row) column))
      (soft-end row column))))

(defun editor-model-move-in-row (model port direction shift-p width row-end)
  "What the home key or the end key does to a wrapped text."
  (let* ((rows (rows-of-text port (edit-model-text model) width))
         (point (edit-model-point model))
         (row (nth (row-of-index rows point (eql point row-end)) rows)))
    (when (and shift-p (null (field-model-selecting model)))
      (setf (edit-model-mark model) point
            (field-model-selecting model) :extended))
    (unless (or shift-p (eq (field-model-selecting model) :mark))
      (setf (field-model-selecting model) nil))
    (setf (edit-model-kind model) nil)
    (destructuring-bind (line start from to) row
      (let ((target (+ start (ecase direction
                               (:start (if (= point (+ start from)) 0 from))
                               (:end (if (= point (+ start to)) (length line) to))))))
        (setf (edit-model-point model) target)
        (if (= target (+ start to))
            (soft-end row (- to from))
            nil)))))

(defun editor-unit (text port x y line-height clicks &optional width)
  "What CLICKS clicks at X, Y, relative to the text, select, and the index of a caret
that is at the end of a row."
  (let* ((rows (rows-of-text port text width))
         (row (nth (max 0 (min (1- (length rows)) (floor y line-height))) rows)))
    (destructuring-bind (line start from to) row
      (let* ((positions (line-positions port (row-string row)))
             (column (nearest-column positions (- x 2))))
        (list (case clicks
                (1 (list (+ start from column) (+ start from column)))
                (2 (let ((char (max 0 (1- (or (position-if (lambda (position)
                                                             (> position (- x 2)))
                                                           positions)
                                              (length positions))))))
                     (when (and (= (+ from char) to) (< to (length line)))
                       (decf char))
                     (mapcar (lambda (column) (+ start column))
                             (word-around line (+ from char)))))
                (t (list start (min (length text) (+ start (length line) 1)))))
              (soft-end row column))))))

(defun editor-line-zones (editor)
  (let ((rows (clim3-gadgets::rows editor)))
    (loop for index from 0 below (clim3:zone-count rows)
          collect (clim3:find-zone rows index))))

(defun check-kept-lines (old-lines old-zones new-lines new-zones)
  "As many zones stay, in the same order, as there are lines at the start and at the
end that are the same."
  (let* ((limit (min (length old-lines) (length new-lines)))
         (before (or (mismatch old-lines new-lines :test #'string=) limit))
         (after (or (mismatch (reverse old-lines) (reverse new-lines) :test #'string=)
                    limit))
         (kept (remove-if-not (lambda (zone) (member zone old-zones)) new-zones)))
    (holds (>= (length kept) (min limit (+ before after))))
    (holds (equal kept (remove-if-not (lambda (zone) (member zone new-zones))
                                      old-zones)))))

(defun columns-between (start end line-start length)
  "The part of the range from START to END that is on a line, as columns."
  (if (and (<= start (+ line-start length)) (>= end line-start))
      (list (max 0 (- start line-start)) (min length (- end line-start)))
      nil))

(defun editor-painter (model composition hpos vpos width height line-height
                       &key wrap-p row-end)
  "Paint the view whose scroll position is HPOS, VPOS."
  (let* ((text (edit-model-text model))
         (point (edit-model-point model))
         (selection (field-model-selection model))
         (composed (or (car composition) ""))
         ;; Nothing is selected while text is being composed.
         (shown (concatenate 'string (subseq text 0 point) composed (subseq text point)))
         (caret (+ point (or (cdr composition) 0)))
         (underlined (and composition (list point (+ point (length composed))))))
    (lambda ()
      (clim3:paint-opaque (clim3-gadgets:field-color clim3-gadgets:*theme*))
      (let* ((rows (rows-of-text clim3:*port* shown (and wrap-p width)))
             (caret-row (row-of-index rows caret (and (null composition)
                                                      (eql point row-end)))))
        (loop for row in rows
              for number from 0
              for (line start from to) = row
              for top from (- vpos) by line-height
              do (when (< (- line-height) top height)
                   (flet ((part (range)
                            (and range
                                 (columns-between (first range) (second range)
                                                  (+ start from) (- to from)))))
                     (clim3:with-position (0 top)
                       (funcall
                        (text-line-painter
                         (row-string row) (part selection)
                         (and (= number caret-row) (- caret start from))
                         hpos width line-height
                         :underlined (part underlined)
                         :limit (and wrap-p (max 2 (- width 4)))
                         :end-selected-p (and selection
                                              (= to (length line))
                                              (<= (first selection) (+ start to))
                                              (> (second selection)
                                                 (+ start to)))))))))))))

(defun check-editor (text operations wrap-p)
  (let* ((clim3-edit:*kill-ring* '())
         ;; The index of a caret that is at the end of a row.
         (row-end nil)
         (changes '())
         (editor (clim3-gadgets:text-editor
                  :value text :wrap-p wrap-p
                  :on-change (lambda (editor value)
                               (holds (string= value (clim3-gadgets:value editor)))
                               (push value changes))))
         (view (clim3-gadgets::view-zone editor))
         (model (make-field-model :text text :point 0))
         (composition nil))
    (with-window (entry editor 120 100)
      (let ((port (clim3-ext:client editor))
            (line-height (clim3-gadgets::control-line-height editor)))
        (clim3:focus editor)
        (clim3-framebuffer:update-entry entry)
        (dolist (operation operations)
          (setf changes '())
          (let ((before (edit-model-text model))
                (zones (editor-line-zones editor))
                (client-p nil)
                (caret-p t))
            (classify (first operation))
            (labels ((scroll-position (orientation)
                       (clim3-ext:scroll-position view orientation))
                     (point-at (a b)
                       ;; Return the position relative to the text.
                       (let ((x (mod a (clim3:width view)))
                             (y (mod b (clim3:height view)))
                             ;; The motion can move the view.
                             (hpos (scroll-position :horizontal))
                             (vpos (scroll-position :vertical)))
                         (multiple-value-bind (left top) (zone-origin view)
                           (clim3-framebuffer:handle-pointer-position
                            entry (+ left x) (+ top y)))
                         (list (+ x hpos) (+ y vpos))))
                     (wrapping-width () (and wrap-p (clim3:width view)))
                     (unit (place clicks)
                       (destructuring-bind (unit new-row-end)
                           (editor-unit before port (first place) (second place)
                                        line-height clicks (wrapping-width))
                         (setf row-end new-row-end)
                         unit))
                     (move (count shift-p)
                       (setf row-end (editor-model-move-vertically
                                      model port count shift-p
                                      (wrapping-width) row-end)))
                     (press (clicks modifiers)
                       (clim3-framebuffer:handle-button-press
                        entry 1 modifiers :click-count clicks))
                     (release ()
                       (clim3-framebuffer:handle-button-release entry 1 0)))
              (when (and composition (not (eq (first operation) :compose)))
                ;; Other operations make the editor forget it.
                (unless (member (first operation) '(:command :click :drag))
                  (clim3-framebuffer:handle-composition entry "" nil))
                (setf composition nil)
                (clim3-framebuffer:update-entry entry))
              (destructuring-bind (kind &optional a b c d e) operation
                (ecase kind
                  (:type
                   (let ((string (string (char *field-characters* a))))
                     (clim3-framebuffer:handle-text-input entry string)
                     (setf row-end nil)
                     (field-model-insert-at-caret model string)))
                  (:command
                   (let ((keystroke (case a
                                      (:next-page '(:page-down))
                                      (:previous-page '(:page-up))
                                      (:next-line '(:down))
                                      (:previous-line '(:up))
                                      (:beginning-of-line '(:home))
                                      (:end-of-line '(:end))
                                      (t (first (command-keystrokes a)))))
                         (page (max 1 (1- (floor (clim3:height view) line-height)))))
                     (when (and b (not (keywordp (first keystroke))))
                       (setf b nil))
                     (type-keystroke entry (if b (append keystroke '(:shift)) keystroke))
                     (case a
                       (:next-line (move 1 b))
                       (:previous-line (move -1 b))
                       (:next-page (move page b))
                       (:previous-page (move (- page) b))
                       (t
                        (if (and wrap-p
                                 (member a '(:beginning-of-line :end-of-line)))
                            (setf row-end (editor-model-move-in-row
                                           model port
                                           (if (eq a :end-of-line) :end :start)
                                           b (wrapping-width) row-end))
                            (progn
                              (setf row-end nil)
                              (if (eq a :newline)
                                  (field-model-insert-at-caret model (string #\Newline))
                                  (field-model-command model a b))))))))
                  (:copy
                   (setf caret-p nil)
                   (type-keystroke entry '(#\c :control)))
                  (:cut
                   (setf caret-p nil)
                   (type-keystroke entry '(#\x :control))
                   (when (field-model-selection model)
                     (setf row-end nil)
                     (field-model-insert model "")))
                  (:paste
                   (setf (clim3:clipboard port) a)
                   (setf caret-p (string/= a ""))
                   (type-keystroke entry '(#\v :control))
                   (unless (string= a "")
                     (setf row-end nil)
                     (field-model-insert-at-caret model a)))
                  (:click
                   (setf caret-p (= c 1))
                   (let* ((selection (field-model-selection model))
                          (start (if selection
                                     (edit-model-mark model)
                                     (edit-model-point model)))
                          (unit (unit (point-at a b) (if d 1 c))))
                     (press c (if d 1 0))
                     (release)
                     (field-model-select model (if d (list start start) unit) unit)))
                  (:drag
                   (setf caret-p (= e 1))
                   (let ((anchor (unit (point-at a b) e)))
                     (press e 0)
                     (clim3-framebuffer:update-entry entry)
                     (field-model-select model anchor anchor)
                     (let ((first-row-end row-end)
                           (unit (unit (point-at c d) e)))
                       (release)
                       ;; Without a motion nothing happens.
                       (if (and (= (mod a (clim3:width view))
                                   (mod c (clim3:width view)))
                                (= (mod b (clim3:height view))
                                   (mod d (clim3:height view))))
                           (setf row-end first-row-end)
                           (field-model-select model anchor unit)))))
                  (:set
                   (setf client-p t
                         caret-p nil)
                   (setf (clim3-gadgets:value editor) a)
                   (unless (string= a before)
                     (let ((point (index-position before (edit-model-point model)))
                           (lines (split-lines a)))
                       (setf row-end nil)
                       (setf (edit-model-text model) a
                             (edit-model-kind model) nil
                             (field-model-selecting model) nil
                             (edit-model-mark model) nil
                             (edit-model-point model)
                             (if (and (= (edit-model-point model) (length before))
                                      (string/= before ""))
                                 (length a)
                                 (let ((line (min (car point) (1- (length lines)))))
                                   (position-in-text
                                    a line
                                    (min (cdr point) (length (nth line lines))))))))))
                  (:compose
                   (setf caret-p (string/= a ""))
                   (clim3-framebuffer:handle-composition entry a b)
                   (when (and (field-model-selection model) (string/= a ""))
                     (setf row-end nil)
                     (field-model-insert-at-caret model ""))
                   (setf composition (if (string= a "")
                                         nil
                                         (cons a (min b (length a))))))
                  (:wheel
                   (setf caret-p nil)
                   (point-at 5 5)
                   (clim3-framebuffer:handle-scroll entry 0 a 0))
                  (:resize
                   (setf caret-p nil)
                   (set-test-entry-size entry a b)))))
            (clim3-framebuffer:update-entry entry)
            (let ((after (edit-model-text model))
                  (hpos (clim3-ext:scroll-position view :horizontal))
                  (vpos (clim3-ext:scroll-position view :vertical))
                  (width (clim3:width view))
                  (height (clim3:height view)))
              (holds (string= after (clim3-gadgets:value editor)) "After ~S." operation)
              (holds (equal (index-position after (edit-model-point model))
                            (clim3-gadgets::caret-position editor))
                     "After ~S." operation)
              (holds (equal (field-model-selected-text model)
                            (clim3-gadgets:selected-text editor))
                     "After ~S." operation)
              (holds (equal clim3-edit:*kill-ring* (edit-model-kills model))
                     "After ~S." operation)
              (if (or client-p (string= before after))
                  (holds (null changes) "After ~S." operation)
                  (holds (equal changes (list after)) "After ~S." operation))
              (let ((new-zones (editor-line-zones editor)))
                (holds (equal (split-lines after)
                              (mapcar #'clim3-gadgets::chars new-zones)))
                (check-kept-lines (split-lines before) zones
                                  (split-lines after) new-zones))
              (when (and caret-p (>= height line-height) (>= width 6))
                (multiple-value-bind (caret-hpos caret-vpos)
                    (clim3-gadgets::caret-area editor)
                  (let ((top (+ caret-vpos
                                (clim3-gadgets::line-top
                                 editor
                                 (clim3-gadgets::find-line
                                  editor
                                  (car (clim3-gadgets::caret-position editor)))))))
                    (holds (<= 0 (- caret-hpos hpos) (- width 2)) "After ~S." operation)
                    (holds (<= 0 (- top vpos) (- height line-height))
                           "After ~S." operation))))
              (let ((difference
                      (first-difference
                       (zone-image entry view)
                       (painted-image width height
                                      (editor-painter model composition hpos vpos
                                                      width height line-height
                                                      :wrap-p wrap-p
                                                      :row-end row-end)))))
                (holds (null difference) "After ~S." operation)))))))))

(defproperty editors.match-the-model
    ((text (gen-edit-text))
     (operations (list (gen-editor-operation) :max-length 25)))
    (:suite :clim3.properties.editors :cost :stateful)
  (check-editor text operations nil))

;;; Long lines, with words of all lengths.
(defun concatenated (strings)
  (format nil "~{~a~}" strings))

(define-generator gen-wrapped-text () #'stringp
  (map #'concatenated
       (list (gen-member "a" "Ba" " " " " "  " "aBBa." "aaaaaaaaaaaaaaaaaaaaaaaa"
                         (string #\Newline))
             :max-length 40)))

(defproperty editors.wrapped-lines-match-the-model
    ((text (gen-wrapped-text))
     (operations (list (gen-editor-operation) :max-length 25)))
    (:suite :clim3.properties.editors :cost :stateful)
  (check-editor text operations t))

(define-generator gen-any-script () #'stringp
  (map #'concatenated
       (list (apply #'gen-member "a" "Ba" " " "  " "e" "aBBa." "aaaaaaaaaa"
                    ;; A combining accent, ideographs, punctuation, and Hangul.
                    (mapcar (lambda (code) (string (code-char code)))
                            '(#x301 #x65e5 #x672c #x3002 #x300c #xac00)))
             :max-length 30)))

(defproperty editors.rows-agree-with-reference
    ((line (gen-any-script)) (width (gen-integer-in 0 150)))
    (:suite :clim3.properties.editors)
  (let ((editor (clim3-gadgets:text-editor :wrap-p t)))
    (with-window (entry editor 120 100)
      (let ((port (clim3-ext:client editor))
            (rows (clim3-gadgets::wrapped-rows
                   (clim3-gadgets::find-line editor 0) line width)))
        (holds (equal (loop for row below (clim3-gadgets::row-count rows)
                            collect (list (clim3-gadgets::row-start rows row)
                                          (clim3-gadgets::row-end rows row)))
                      (reference-rows port line width)))))))

;;; Pressing the button several times selects a line, and the view stays although the
;;; caret goes to the next line. If it moved, a small motion would select more.

(defproperty editors.selecting-lines-does-not-move-the-view
    ((count (gen-integer-in 1 20))
     (y (gen-natural)))
    (:suite :clim3.properties.editors)
  (let* ((text (format nil "~{~a~^~%~}" (loop for i to count collect i)))
         (editor (clim3-gadgets:text-editor :value text))
         (view (clim3-gadgets::view-zone editor)))
    (with-window (entry editor 120 100)
      (multiple-value-bind (left top) (zone-origin view)
        (let* ((line-height (clim3-gadgets::control-line-height editor))
               ;; Lines that are entirely visible.
               (lines (min (1+ count) (floor (clim3:height view) line-height)))
               (y (mod y (* lines line-height)))
               (selected (format nil "~d~:[~%~;~]" (floor y line-height)
                                 (= (floor y line-height) count))))
          (clim3-framebuffer:handle-pointer-position entry (+ left 3) (+ top y))
          (clim3-framebuffer:handle-button-press entry 1 0 :click-count 3)
          (clim3-framebuffer:update-entry entry)
          (holds (string= selected (clim3-gadgets:selected-text editor)))
          (clim3-framebuffer:handle-pointer-position entry (+ left 4) (+ top y))
          (holds (string= selected (clim3-gadgets:selected-text editor)))
          (clim3-framebuffer:handle-button-release entry 1 0)
          (holds (zerop (clim3-ext:scroll-position view :vertical))))))))

;;; While the pointer is below or above the view, the selection grows until the end
;;; of the text.

(defproperty editors.scroll-while-the-pointer-is-outside
    ((count (gen-integer-in 0 15))
     (distance (gen-integer-in 0 60))
     (above-p (gen-boolean)))
    (:suite :clim3.properties.editors :cost :stateful)
  (let* ((text (format nil "~{~a~^~%~}" (loop for i to count collect (* i 7))))
         (editor (clim3-gadgets:text-editor :value text))
         (view (clim3-gadgets::view-zone editor)))
    (with-window (entry editor 120 100)
      (let ((port (clim3-ext:client editor)))
        (clim3:focus editor)
        (type-keystroke entry (if above-p '(:end :control) '(:home :control)))
        (clim3-framebuffer:update-entry entry)
        (call-with-clock
         port
         (lambda (pass)
           (multiple-value-bind (left top) (zone-origin view)
             (clim3-framebuffer:handle-pointer-position entry (+ left 3) (+ top 10))
             (clim3-framebuffer:handle-button-press entry 1 0)
             (let ((start (clim3-gadgets::caret-position editor)))
               (clim3-framebuffer:handle-pointer-position
                entry (+ left 3)
                (if above-p (- top 1 distance) (+ top (clim3:height view) distance)))
               (loop repeat (+ 2 (* 2 count))
                     for before = (car (clim3-gadgets::caret-position editor))
                     do (funcall pass 1/20)
                        (clim3-framebuffer:update-entry entry)
                        (holds (funcall (if above-p #'>= #'<=)
                                        before
                                        (car (clim3-gadgets::caret-position editor)))))
               (holds (= (car (clim3-gadgets::caret-position editor))
                         (if above-p 0 count)))
               (holds (equal start (let ((mark (clim3-edit:mark
                                                (clim3-gadgets::buffer editor))))
                                     (cons (clim3-edit:line mark)
                                           (clim3-edit:column mark))))))
             (clim3-framebuffer:handle-button-release entry 1 0)
             (holds (zerop (- (timer-count port)
                              (if (clim3-gadgets::blink-timer editor) 1 0)))))))))))

;;; When the size or the scale of the view changes, a caret that was visible stays
;;; visible. If the user has scrolled away from it, the view stays where it is.

(defun caret-in-view (editor)
  "How the view shows the caret: :ENTIRELY, :PARTLY, or NIL. The second value is
true if there is enough space for the caret."
  (let* ((view (clim3-gadgets::view-zone editor))
         (rows (clim3-gadgets::rows editor))
         ;; The layout skips the lines that are not in the view, so their zones can
         ;; have an old height.
         (height (clim3-gadgets::control-line-height editor))
         (left (+ (clim3:hpos rows)
                  (clim3-ext:with-scale-of (editor) (clim3-gadgets::caret-area editor))))
         (right (+ left clim3-gadgets::*caret-width*))
         (top (+ (clim3:vpos rows)
                 (* height (car (clim3-gadgets::caret-position editor)))))
         (bottom (+ top height)))
    (values (cond ((and (<= 0 left right (clim3:width view))
                        (<= 0 top bottom (clim3:height view)))
                   :entirely)
                  ((and (< left (clim3:width view)) (< 0 right)
                        (< top (clim3:height view)) (< 0 bottom))
                   :partly))
            (and (<= (+ clim3-gadgets::*caret-width* (* 2 clim3-gadgets::*text-margin*))
                     (clim3:width view))
                 (<= height (clim3:height view))))))

(defun view-place (editor)
  (view-position (clim3-gadgets::view-zone editor)))

(defun limited-place (editor place)
  (let ((view (clim3-gadgets::view-zone editor)))
    (loop for position in place
          for orientation in '(:horizontal :vertical)
          collect (min position (clim3-ext:scroll-limit view orientation)))))

(defun view-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:size :scale :wheel :key :scale-and-wheel :scale-and-key))
       t))

(define-generator gen-view-operation () #'view-operation-p
  ;; The frame and the scrollbars take 19 units, and a view that gets nothing has no
  ;; layout.
  (frequency (4 (tuple :size (gen-integer-in 40 260) (gen-integer-in 40 200)))
             (2 (tuple :scale (gen-member 1 2/3 5/4 3/2 2)))
             (1 (tuple :scale-and-wheel (gen-member 1 2/3 5/4 3/2 2) (gen-integer-in -8 8)))
             (1 (tuple :scale-and-key (gen-member 1 2/3 5/4 3/2 2)
                       (gen-member '(:down) '(:up) '(:end) '(#\a))))
             (3 (tuple :wheel (gen-integer-in -8 8) (gen-integer-in -8 8)))
             (3 (tuple :key (gen-member '(:down) '(:up) '(:end) '(:home) '(:page-down)
                                        '(:page-up) '(:end :control) '(#\a))))))

(defproperty editors.a-visible-caret-stays-visible
    ((line-count (gen-integer-in 1 25)) (width (gen-integer-in 1 40))
     (operations (list (gen-view-operation) :max-length 12)))
    (:suite :clim3.properties.editors :cost :stateful)
  (let* ((text (format nil "~{~a~^~%~}"
                       (loop for i below line-count
                             collect (make-string (mod (* width (1+ i)) 41)
                                                  :initial-element #\m))))
         (editor (clim3-gadgets:text-editor :value text))
         (view (clim3-gadgets::view-zone editor))
         (scaled (clim3:scaled 1 editor)))
    (with-window (entry scaled 200 120)
      (clim3:focus editor)
      (loop for (kind a b) in operations
            for place = (view-place editor)
            for (shown space-before-p) = (multiple-value-list (caret-in-view editor))
            for moved-p = nil
            do (ecase kind
                 (:scale-and-wheel
                  (setf (clim3:scale-factor scaled) a)
                  (clim3:scroll-by view 0 (* 10 b))
                  (setf moved-p (not (equal place (view-place editor)))
                        place (view-place editor)))
                 (:scale-and-key
                  (setf (clim3:scale-factor scaled) a)
                  (type-keystroke entry b))
                 (:size (set-test-entry-size entry a b))
                 (:scale (setf (clim3:scale-factor scaled) a))
                 (:wheel (clim3:scroll-by view (* 10 a) (* 10 b)))
                 (:key (type-keystroke entry a)))
               (clim3-framebuffer:update-entry entry)
               (multiple-value-bind (now space-p) (caret-in-view editor)
                 (ecase kind
                   ((:size :scale :scale-and-wheel)
                    (classify (cond (moved-p :moved) (shown :visible) (t :scrolled-away)))
                    (let ((same-place-p (equal (view-place editor)
                                               (limited-place editor place))))
                      ;; A view without enough space for the caret shows it
                      ;; when it gets the space.
                      (cond ((not (and space-before-p space-p)) (classify :no-space))
                            (moved-p (holds (or now same-place-p)))
                            ((eq shown :entirely) (holds (eq now :entirely)))
                            (shown (holds now))
                            (t (holds same-place-p)))))
                   ((:key :scale-and-key) (holds (or (eq now :entirely) (not space-p))))
                   (:wheel nil)))))))

;;; What a wrapped editor shows when its size changes, and when lines start or stop to
;;; be wrapped.

(defun words-text (count)
  (format nil "~{~a~^~%~}"
          (loop for i below count
                collect (format nil "~d~{~a~}" i
                                (loop repeat (mod (* 7 i) 40) collect " abc")))))

(defun topmost-row-position (editor)
  "The line and the first column of the row at the top of the view."
  (let ((vpos (clim3-ext:scroll-position (clim3-gadgets::view-zone editor) :vertical)))
    (multiple-value-bind (caret)
        (clim3-gadgets::position-at editor -100 vpos)
      caret)))

(defproperty editors.the-topmost-row-stays-when-the-width-changes
    ((wheel (gen-integer-in 3 40))
     (widths (list (gen-integer-in 60 400) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.editors :cost :window)
  (let* ((editor (clim3-gadgets:text-editor :value (words-text 60) :wrap-p t))
         (view (clim3-gadgets::view-zone editor)))
    (with-window (entry editor 200 100)
      (multiple-value-bind (left top) (zone-origin view)
        (clim3-framebuffer:handle-pointer-position entry (+ left 5) (+ top 5)))
      (clim3-framebuffer:handle-scroll entry 0 wheel 0)
      (clim3-framebuffer:update-entry entry)
      ;; The start of the row that is at the top at first stays in the topmost one, also
      ;; through several widths.
      (let ((before (topmost-row-position editor)))
        (dolist (width widths)
          (set-test-entry-size entry width 100)
          (clim3-framebuffer:update-entry entry)
          (destructuring-bind (line . column) (topmost-row-position editor)
            (let* ((zone (clim3-gadgets::find-line editor line))
                   (rows (clim3-gadgets::rows-of-line editor zone)))
              (holds (= line (car before)))
              (holds (<= column (cdr before)
                         (clim3-gadgets::row-end
                          rows (clim3-gadgets::row-of-column rows column)))
                     "~S at first, then ~S." before (cons line column)))))))))

(5am:test (editors.switching-the-wrapping-keeps-the-text
           :suite :clim3.properties.editors)
  (let* ((text (words-text 30))
         (editor (clim3-gadgets:text-editor :value text))
         (view (clim3-gadgets::view-zone editor)))
    (with-window (entry editor 200 120)
      (clim3:focus editor)
      (type-keystroke entry '(:end))
      (clim3-framebuffer:handle-text-input entry "x")
      (clim3-framebuffer:update-entry entry)
      (dolist (wrap-p '(t nil t))
        (setf (clim3-gadgets:wrap-p editor) wrap-p)
        (clim3-framebuffer:update-entry entry)
        (5am:is (eq (not wrap-p)
                    (and (clim3-ext:scrollable-p view :horizontal) t)))
        (5am:is (eq (not wrap-p)
                    (< (clim3:width view) (clim3:width (clim3-gadgets::rows editor)))))
        (5am:is (equal '(0 . 2) (clim3-gadgets::caret-position editor)))
        (5am:is (clim3-gadgets::caret-in-view-p editor)))
      (type-keystroke entry '(#\z :control))
      (5am:is (string= text (clim3-gadgets:value editor))))))

;;; The time that a key takes does not depend on the number of lines.
(5am:test (editors.a-key-only-wraps-its-own-line :suite :clim3.properties.editors)
  (let ((editor (clim3-gadgets:text-editor :value (words-text 2000) :wrap-p t))
        (count 0))
    (with-window (entry editor 200 120)
      (clim3:focus editor)
      (sb-int:encapsulate 'clim3-gadgets::find-row-starts 'counting-rows
                          (lambda (function &rest arguments)
                            (incf count)
                            (apply function arguments)))
      (unwind-protect
           (loop for (keystroke limit) in '(((:end :control) 0) ((:up) 0) ((:end) 0)
                                            ((:page-up) 0) (:text 2) ((#\Return) 4)
                                            ((#\Backspace) 4))
                 do (setf count 0)
                    (if (eq keystroke :text)
                        (clim3-framebuffer:handle-text-input entry "x")
                        (type-keystroke entry keystroke))
                    (clim3-framebuffer:update-entry entry)
                    (5am:is (<= count limit) "~S wraps ~D lines." keystroke count))
        (sb-int:unencapsulate 'clim3-gadgets::find-row-starts 'counting-rows)))))

;;; An update can switch it as well.
(5am:test (editors.an-update-switches-the-wrapping :suite :clim3.properties.editors)
  (flet ((new (wrap-p)
           (clim3-gadgets:text-editor :value (words-text 10) :wrap-p wrap-p)))
    (let* ((editor (new nil))
           (holder (clim3:wrap editor)))
      (with-window (entry holder 200 120)
        (dolist (wrap-p '(t nil t))
          (clim3:update holder (new wrap-p))
          (clim3-framebuffer:update-entry entry)
          (5am:is (eq editor (clim3:child holder)))
          (let ((fresh (clim3:wrap (new wrap-p)))
                (image (zone-image entry holder)))
            (with-window (other fresh 200 120)
              (5am:is (null (first-difference
                             image (zone-image other fresh)))))))))))
