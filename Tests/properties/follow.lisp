(cl:in-package #:clim3-properties)

;;; The scroll zone that the live demos share.

;;; A row that needs a certain area, so that its height depends on its width.
;;; The color is the number of the row, so that the pixels tell which row is
;;; where.

(defclass area-row (clim3:opaque)
  ((area :initarg :area :accessor area-row-area))
  (:default-initargs :vsprawl nil))

(defun area-height (area width)
  (floor area (max 1 width)))

(defmethod clim3-ext:compute-height-depends-on-width-p ((row area-row))
  t)

(defmethod clim3-ext:compute-vsprawl-for-width ((row area-row) width)
  (let ((height (area-height (area-row-area row) width)))
    (clim3-sprawl:sprawl height height height)))

(defun grow-row (row area)
  (incf (area-row-area row) area)
  (setf (clim3:vsprawl row) nil))

(defun number-color (number)
  (clim3:make-color (/ (ldb (byte 8 16) number) 255)
                    (/ (ldb (byte 8 8) number) 255)
                    (/ (ldb (byte 8 0) number) 255)))

(defun follow-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:append :grow :remove :scroll :wheel :oldest :jump :resize :draw))
       t))

(define-generator gen-follow-operation () #'follow-operation-p
  (frequency
   (8 (tuple :append (gen-integer-in 0 900)))
   (2 (tuple :grow (gen-integer-in 0 900)))
   (4 (tuple :remove))
   (6 (tuple :wheel (gen-member 10 20 20 40 -20)
             (gen-member 0 1/10 1/2 9/10 1 2)))
   (4 (tuple :scroll (gen-integer-in -60 60)))
   (1 (tuple :oldest))
   (1 (tuple :jump))
   (1 (tuple :resize (gen-integer-in 0 40) (gen-integer-in 0 60)))
   (8 (tuple :draw))))

;;; The model. ROWS is a list of (number . area). TOP is the distance from the
;;; top of the first row to the top of the view.
(defstruct follow-model
  (rows '()) (top 0) (width nil) (height 0) (following t) (unseen 0)
  ;; The number and the height of the row that a gesture goes to.
  (goal nil) (goal-height 0)
  ;; The row at the top of the view when the width changed for the first time
  ;; since the view was moved, and how much of it was hidden.
  (anchor nil) (hidden 0))

(defun follow-model-row-height (model row)
  (if (follow-model-width model) (area-height (cdr row) (follow-model-width model)) 0))

(defun follow-model-total-height (model)
  (loop for row in (follow-model-rows model) sum (follow-model-row-height model row)))

(defun follow-model-settle (model top)
  (let ((bottom (max 0 (- (follow-model-total-height model) (follow-model-height model)))))
    (setf (follow-model-top model) (min bottom (max 0 top))
          (follow-model-following model) (= (follow-model-top model) bottom))
    (when (follow-model-following model)
      (setf (follow-model-unseen model) 0
            (follow-model-anchor model) nil))))

(defun follow-model-move (model top)
  "Move the view as the user does."
  (setf (follow-model-anchor model) nil)
  (follow-model-settle model top))

(defun follow-model-goal-reached-p (model)
  (loop with start = 0
        for row in (follow-model-rows model)
        when (eql (car row) (follow-model-goal model))
          return (<= (+ start (min (follow-model-goal-height model)
                                   (follow-model-row-height model row)))
                     (+ (follow-model-top model) (follow-model-height model)))
        do (incf start (follow-model-row-height model row))
        finally (return t)))

(defun follow-model-wheel (model distance pause)
  "Scroll by DISTANCE, PAUSE seconds after the previous turn of the wheel."
  (cond ((or (follow-model-following model) (minusp distance))
         (setf (follow-model-goal model) nil)
         (follow-model-move model (+ (follow-model-top model) distance)))
        (t
         (unless (and (follow-model-goal model) (< pause 1))
           (let ((row (first (last (follow-model-rows model)))))
             (setf (follow-model-goal model) (car row)
                   (follow-model-goal-height model) (follow-model-row-height model row))))
         (follow-model-move model (+ (follow-model-top model) distance))
         (when (follow-model-goal-reached-p model)
           (unless (follow-model-following model)
             (classify :carried-to-the-bottom))
           (follow-model-settle model most-positive-fixnum))
         (when (follow-model-following model)
           (setf (follow-model-goal model) nil)))))

(defun follow-model-remove (model)
  (let* ((row (pop (follow-model-rows model)))
         (top (max 0 (- (follow-model-top model) (follow-model-row-height model row)))))
    (if (follow-model-following model)
        (setf (follow-model-top model) top)
        (follow-model-settle model top))))

(defun follow-model-change-width (model width)
  (if (or (follow-model-following model) (null (follow-model-rows model)))
      (setf (follow-model-width model) width)
      (progn
        (unless (find (follow-model-anchor model) (follow-model-rows model))
          (loop with start = 0
                for row in (follow-model-rows model)
                when (<= start (follow-model-top model))
                  do (setf (follow-model-anchor model) row
                           (follow-model-hidden model) (- (follow-model-top model) start))
                do (incf start (follow-model-row-height model row))))
        (setf (follow-model-width model) width)
        (let* ((anchor (follow-model-anchor model))
               (height (follow-model-row-height model anchor)))
          (setf (follow-model-top model)
                (+ (loop for row in (follow-model-rows model)
                         until (eq row anchor)
                         sum (follow-model-row-height model row))
                   (max 0 (min (follow-model-hidden model) (1- height)))))))))

(defun follow-model-draw (model width height)
  (unless (eql width (follow-model-width model))
    (follow-model-change-width model width))
  (setf (follow-model-height model) height)
  (follow-model-settle model (if (follow-model-following model)
                          (follow-model-total-height model)
                          (follow-model-top model))))

(defun follow-model-column (model)
  "The number of the row at each vertical position of the view, or NIL."
  (let ((column (make-array (follow-model-height model) :initial-element nil)))
    (loop with vpos = (- (follow-model-top model))
          for row in (follow-model-rows model)
          do (loop repeat (follow-model-row-height model row)
                   do (when (< -1 vpos (follow-model-height model))
                        (setf (aref column vpos) (car row)))
                      (incf vpos)))
    (coerce column 'list)))

(defun shown-column (entry)
  (let ((pixels (clim3-framebuffer:pixel-array entry)))
    (loop for vpos from 0 below (array-dimension pixels 0)
          for pixel = (aref pixels vpos 0)
          collect (if (= pixel #xffffff) nil pixel))))

(defproperty follow.matches-model
    ((operations (list (gen-follow-operation))))
    (:suite :clim3.properties.follow :cost :stateful)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (scroller (make-instance 'clim3-demo:follow-scroll))
         (rows (clim3-demo:rows-of scroller))
         (model (make-follow-model))
         (number 0)
         (width 30)
         (height 40)
         (previous nil)
         (seconds 0)
         (clim3-demo:*clock* (lambda () seconds)))
    (clim3:connect scroller port)
    (let ((entry (clim3-framebuffer:find-zone-entry port scroller)))
      (labels ((append-row (area)
                 (incf number)
                 (clim3-demo:append-row
                  scroller
                  (make-instance 'area-row :area area :color (number-color number)))
                 (setf (follow-model-rows model)
                       (append (follow-model-rows model) (list (cons number area))))
                 (unless (follow-model-following model)
                   (incf (follow-model-unseen model))))
               (still-there-p (row-number)
                 (or (null row-number)
                     (find row-number (follow-model-rows model) :key #'car)))
               (draw ()
                 (set-test-entry-size entry width height)
                 (clim3-framebuffer:update-entry entry)
                 (follow-model-draw model width height)
                 (let ((following (clim3-demo:following-p scroller))
                       (column (if (plusp width) (shown-column entry) '())))
                   (holds (eq following (follow-model-following model)))
                   (holds (= (clim3-demo:unseen-count scroller) (follow-model-unseen model)))
                   (when (plusp width)
                     (holds (equal column (follow-model-column model)))
                     ;; What the user is promised, stated without the model.
                     (when (and previous (not following)
                                (every #'still-there-p previous))
                       (classify :locked)
                       (holds (equal column previous)))
                     (when (and following (plusp height)
                                (>= (follow-model-total-height model) height))
                       (classify :following)
                       (let ((last-row (find-if (lambda (row)
                                                  (plusp (follow-model-row-height model row)))
                                                (follow-model-rows model) :from-end t)))
                         (holds (eql (first (last column)) (car last-row))))))
                   (setf previous (if following nil column)))))
        (draw)
        (loop for (kind . arguments) in operations
              do (unless (member kind '(:append :remove :draw))
                   (setf previous nil))
                 (ecase kind
                   (:append (append-row (first arguments)))
                   (:grow
                    (when (follow-model-rows model)
                      (let ((row (clim3:find-zone rows (1- (clim3:zone-count rows)))))
                        (grow-row row (first arguments))
                        (incf (cdr (first (last (follow-model-rows model))))
                              (first arguments))
                        (setf previous nil))))
                   (:wheel
                    (destructuring-bind (distance pause) arguments
                      (incf seconds pause)
                      (clim3-demo:scroll-down scroller distance)
                      (follow-model-wheel model distance pause)))
                   (:remove
                    (when (follow-model-rows model)
                      (clim3-demo:remove-oldest-row scroller)
                      (follow-model-remove model)))
                   (:scroll
                    (setf (follow-model-goal model) nil)
                    (decf (clim3:vpos rows) (first arguments))
                    (follow-model-move model (+ (follow-model-top model) (first arguments))))
                   (:oldest
                    (setf (follow-model-goal model) nil)
                    (setf (clim3:vpos rows) 0)
                    (follow-model-move model 0))
                   (:jump
                    (setf (follow-model-goal model) nil)
                    (setf (clim3:vpos rows) most-negative-fixnum)
                    (follow-model-move model most-positive-fixnum))
                   (:resize (setf width (first arguments)
                                  height (second arguments)))
                   (:draw (draw))))
        (draw)))
    (clim3:disconnect scroller port)))

;;; Scrolling down while rows arrive. These properties do not use the model.

(defun call-with-locked-view (areas distance function)
  "Call FUNCTION with a scroll zone that shows rows with AREAS, DISTANCE pixels
above the bottom, and with a function that draws and one that appends a row."
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (scroller (make-instance 'clim3-demo:follow-scroll)))
    (flet ((append-row (area)
             (clim3-demo:append-row
              scroller (make-instance 'area-row
                         :area area :color (clim3:make-color 0 0 0)))))
      (mapc #'append-row areas)
      (clim3:connect scroller port)
      (let ((entry (clim3-framebuffer:find-zone-entry port scroller)))
        (flet ((draw ()
                 (set-test-entry-size entry 10 40)
                 (clim3-framebuffer:update-entry entry)))
          (draw)
          (incf (clim3:vpos (clim3-demo:rows-of scroller)) distance)
          (when (clim3-demo:following-p scroller)
            (discard))
          (funcall function scroller #'draw #'append-row)
          (clim3:disconnect scroller port))))))

(defun distance-to-bottom (scroller)
  (- (clim3:vpos (clim3-demo:rows-of scroller))
     (clim3-demo::bottom-position scroller)))

(define-generator gen-arrivals () #'listp
  (list (gen-integer-in 0 900) :max-length 6))

(defproperty follow.gesture-reaches-the-bottom
    ((areas (list (gen-integer-in 100 900) :min-length 3 :max-length 20))
     (distance (gen-integer-in 1 400))
     (notch (gen-integer-in 5 60))
     (pauses (list (gen-member 0 1/10 1/2 99/100) :min-length 1 :max-length 5))
     (arrivals (list (gen-arrivals) :min-length 1 :max-length 5))
     (growth (gen-integer-in 0 300))
     (scrollback (gen-integer-in 1 30)))
    (:suite :clim3.properties.follow :cost :stateful)
  (let* ((seconds 0)
         (clim3-demo:*clock* (lambda () seconds)))
    (call-with-locked-view
     areas distance
     (lambda (scroller draw append-row)
       (let* ((rows (clim3-demo:rows-of scroller))
              (limit (ceiling (distance-to-bottom scroller) notch)))
         (loop for count from 0
               until (clim3-demo:following-p scroller)
               do (holds (< count limit))
                  (unless (zerop count)
                    (let ((row (clim3:find-zone rows (1- (clim3:zone-count rows)))))
                      (grow-row row growth))
                    (mapc append-row (nth (mod count (length arrivals)) arrivals))
                    (loop while (> (clim3:zone-count rows) scrollback)
                          do (clim3-demo:remove-oldest-row scroller))
                    (when (evenp count)
                      (funcall draw)))
                  (incf seconds (nth (mod count (length pauses)) pauses))
                  (clim3-demo:scroll-down scroller notch)
               finally (classify (if (= count limit) :at-the-limit :earlier)))
         (holds (zerop (distance-to-bottom scroller))))))))

(defproperty follow.slow-scrolls-move-by-one-notch
    ((areas (list (gen-integer-in 100 900) :min-length 3 :max-length 20))
     (distance (gen-integer-in 1 400))
     (notch (gen-integer-in 5 60))
     (pause (gen-member 1 11/10 5))
     (arrivals (list (gen-arrivals) :max-length 20)))
    (:suite :clim3.properties.follow :cost :stateful)
  (let* ((seconds 0)
         (clim3-demo:*clock* (lambda () seconds)))
    (call-with-locked-view
     areas distance
     (lambda (scroller draw append-row)
       (let ((rows (clim3-demo:rows-of scroller)))
         (loop for areas in arrivals
               until (clim3-demo:following-p scroller)
               do (mapc append-row areas)
                  (funcall draw)
                  (incf seconds pause)
                  (let ((expected (max (- (clim3:vpos rows) notch)
                                       (clim3-demo::bottom-position scroller))))
                    (clim3-demo:scroll-down scroller notch)
                    (holds (= (clim3:vpos rows) expected)))))))))

;;; Dragging the bar while rows arrive. The view only moves when the pointer
;;; moves along the scrollbar, and the end of the scrollbar is the bottom.

(define-generator gen-follow-drag () #'consp
  (frequency (4 (tuple :rows (gen-integer-in 0 900) (gen-integer-in 1 5)))
             (3 (tuple :move (gen-integer-in -30 230)))
             (2 (tuple :end))
             (1 (tuple :remove))))

(defproperty follow.dragging-the-bar-to-the-end-follows
    ((areas (list (gen-integer-in 400 900) :min-length 1 :max-length 10))
     (operations (list (gen-follow-drag))))
    (:suite :clim3.properties.follow :cost :stateful)
  (let* ((scroller (make-instance 'clim3-demo:follow-scroll))
         (rows (clim3-demo:rows-of scroller))
         (zone (clim3-demo:follow-zone scroller "row"))
         (number 0))
    (flet ((append-row (area)
             (clim3-demo:append-row scroller
                                    (make-instance 'area-row
                                      :area area :color (number-color (incf number))))))
      (loop repeat 20 do (mapc #'append-row areas))
      (with-window (entry zone 43 200)
        (flet ((draw () (clim3-framebuffer:update-entry entry))
               (top-rows ()
                 ;; The notice covers the lower part.
                 (loop with pixels = (clim3-framebuffer:pixel-array entry)
                       for vpos from 0 below 100
                       collect (aref pixels vpos 0))))
          (multiple-value-bind (hpos vpos) (bar-place (vertical-bar-of zone))
            (clim3-framebuffer:handle-pointer-position entry hpos vpos)
            (clim3-framebuffer:handle-button-press entry 1 0)
            (holds (clim3-demo:following-p scroller))
            (loop for (kind a b) in operations
                  for following-p = (clim3-demo:following-p scroller)
                  do (ecase kind
                       (:rows
                        (let ((before (top-rows)))
                          (loop repeat b do (append-row a))
                          (draw)
                          (holds (eq following-p (clim3-demo:following-p scroller)))
                          (unless following-p
                            (classify :locked)
                            (holds (equal before (top-rows)))
                            ;; Nor does the view move with a pointer that only
                            ;; moves across the scrollbar.
                            (clim3-framebuffer:handle-pointer-position
                             entry (if (evenp number) 0 1) vpos)
                            (draw)
                            (holds (equal before (top-rows))))))
                       (:remove
                        (when (> (clim3:zone-count rows) 20)
                          (clim3-demo:remove-oldest-row scroller)))
                       (:move
                        (setf vpos a)
                        (clim3-framebuffer:handle-pointer-position entry hpos vpos))
                       (:end
                        (setf vpos 400)
                        (clim3-framebuffer:handle-pointer-position entry hpos 399)
                        (clim3-framebuffer:handle-pointer-position entry hpos 400)
                        (holds (clim3-demo:following-p scroller))
                        (holds (zerop (clim3-demo:unseen-count scroller)))))
                     (draw)
                     (when (clim3-demo:following-p scroller)
                       (classify :following)
                       (holds (zerop (distance-to-bottom scroller)))))
            (clim3-framebuffer:handle-pointer-position entry hpos -100)
            (holds (zerop (clim3-ext:scroll-position scroller :vertical)))
            (holds (not (clim3-demo:following-p scroller)))
            (clim3-framebuffer:handle-pointer-position entry hpos 400)
            (clim3-framebuffer:handle-button-release entry 1 0)
            (append-row 600)
            (draw)
            (holds (clim3-demo:following-p scroller))
            (holds (zerop (distance-to-bottom scroller)))
            ;; A drag that is given up does not end the following, although
            ;; rows have arrived.
            (multiple-value-bind (hpos vpos) (bar-place (vertical-bar-of zone))
              (clim3-framebuffer:handle-pointer-position entry hpos vpos)
              (clim3-framebuffer:handle-button-press entry 1 0)
              (clim3-framebuffer:handle-pointer-position entry hpos -100)
              (append-row 600)
              (draw)
              (holds (not (clim3-demo:following-p scroller)))
              (type-gadget-key entry :escape)
              (append-row 600)
              (draw)
              (holds (clim3-demo:following-p scroller))
              (holds (zerop (distance-to-bottom scroller))))))))))

;;; When the width changes while the view is locked, the line that begins with or
;;; contains the character at the top left of the view stays at the top, and the
;;; view is as before when the width is.

(define-generator gen-words () #'stringp
  (map (lambda (words) (format nil "~{~a~^ ~}" words))
       (list (gen-member "a" "of" "width" "the" "paragraph" "sprawl" "iiii")
             :min-length 1 :max-length 40)))

(defproperty follow.resizing-keeps-the-first-line
    ((texts (map (lambda (texts) (append (butlast texts) (first (last texts))))
                 (tuple (gen-words) (gen-words) (gen-words) (gen-words)
                        (list (gen-words) :max-length 8))))
     (distance (gen-integer-in 0 600))
     (widths (list (gen-integer-in 20 300) :min-length 1 :max-length 5)))
    (:suite :clim3.properties.follow :cost :stateful)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (scroller (make-instance 'clim3-demo:follow-scroll))
         (rows (clim3-demo:rows-of scroller))
         (paragraphs (loop for text in texts collect (clim3:paragraph text)))
         (height 30))
    (loop for paragraph in paragraphs
          do (clim3-demo:append-row
              scroller (clim3:hbox* (clim3:hbrick 5) paragraph)))
    (clim3:connect scroller port)
    (let ((entry (clim3-framebuffer:find-zone-entry port scroller)))
      (labels ((draw (width)
                 (set-test-entry-size entry width height)
                 (clim3-framebuffer:update-entry entry))
               ;; The top of each line in the window, with its paragraph and the
               ;; indices of its first character and of that of the next line.
               (lines ()
                 (loop for (paragraph . more) on paragraphs
                       for top = (+ (clim3:vpos rows) (clim3:offset paragraph))
                       append
                       (loop for ((start) next) on (clim3-ext:paragraph-lines
                                                    paragraph (clim3:width paragraph))
                             collect (list (+ top (nth-value
                                                   1 (clim3-ext:paragraph-index-position
                                                      paragraph start)))
                                           paragraph start
                                           (if next (first next) most-positive-fixnum)))))
               (first-line ()
                 (find 0 (lines) :key #'first :test #'>= :from-end t)))
        (draw 150)
        ;; The last three paragraphs are higher than the view, so that it does not
        ;; get to the bottom for any width.
        (setf (clim3:vpos rows)
              (- (mod distance (clim3:offset (first (last paragraphs 3))))))
        (draw 150)
        (holds (not (clim3-demo:following-p scroller)))
        (destructuring-bind (vpos paragraph start next) (first-line)
          (declare (ignore next))
          (let ((position (clim3:vpos rows)))
            (dolist (width widths)
              (draw width)
              (holds (not (clim3-demo:following-p scroller)))
              (destructuring-bind (new-vpos new-paragraph new-start new-next)
                  (first-line)
                (holds (= new-vpos vpos))
                (holds (eq new-paragraph paragraph))
                (holds (and (<= new-start start) (< start new-next)))))
            (draw 150)
            (holds (= (clim3:vpos rows) position))))))
    (clim3:disconnect scroller port)))

(5am:test (follow.demo-exports-are-defined :suite :clim3.properties.follow)
  (let ((dead '()))
    (do-external-symbols (symbol (find-package '#:clim3-demo))
      (unless (or (fboundp symbol)
                  (boundp symbol)
                  (find-class symbol nil)
                  (macro-function symbol))
        (push symbol dead)))
    (5am:is (null dead))))
