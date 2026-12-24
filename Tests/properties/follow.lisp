(cl:in-package #:clim3-properties)

;;; The scroll zone and the word wrapping that the live demos share.

;;; A row that needs a certain area, so that its height depends on its width.
;;; The color is the number of the row, so that the pixels tell which row is
;;; where.

(defclass area-row (clim3:opaque)
  ((area :initarg :area :reader area-row-area))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 0)
                     :vsprawl (clim3-sprawl:sprawl 0 0 0)))

(defun area-height (area width)
  (floor area (max 1 width)))

(defmethod clim3-demo:fit-row ((row area-row) width)
  (clim3-demo:set-row-size row width (area-height (area-row-area row) width)))

(defun number-color (number)
  (clim3:make-color (/ (ldb (byte 8 16) number) 255)
                    (/ (ldb (byte 8 8) number) 255)
                    (/ (ldb (byte 8 0) number) 255)))

(defun follow-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:append :remove :scroll :oldest :jump :resize :draw))
       t))

(define-generator gen-follow-operation () #'follow-operation-p
  (frequency
   (8 (tuple :append (gen-integer-in 0 900)))
   (4 (tuple :remove))
   (4 (tuple :scroll (gen-integer-in -60 60)))
   (1 (tuple :oldest))
   (1 (tuple :jump))
   (1 (tuple :resize (gen-integer-in 0 40) (gen-integer-in 0 60)))
   (8 (tuple :draw))))

;;; The model. ROWS is a list of (number . area). TOP is the distance from the
;;; top of the first row to the top of the view.
(defstruct (follow-model (:conc-name model-))
  (rows '()) (top 0) (width nil) (height 0) (following t) (unseen 0))

(defun model-row-height (model row)
  (if (model-width model) (area-height (cdr row) (model-width model)) 0))

(defun model-total-height (model)
  (loop for row in (model-rows model) sum (model-row-height model row)))

(defun model-settle (model top)
  (let ((bottom (max 0 (- (model-total-height model) (model-height model)))))
    (setf (model-top model) (min bottom (max 0 top))
          (model-following model) (= (model-top model) bottom))
    (when (model-following model)
      (setf (model-unseen model) 0))))

(defun model-remove (model)
  (let* ((row (pop (model-rows model)))
         (top (max 0 (- (model-top model) (model-row-height model row)))))
    (if (model-following model)
        (setf (model-top model) top)
        (model-settle model top))))

(defun model-change-width (model width)
  (if (or (model-following model) (null (model-rows model)))
      (setf (model-width model) width)
      (let ((first-visible nil)
            (hidden 0))
        (loop with start = 0
              for row in (model-rows model)
              when (<= start (model-top model))
                do (setf first-visible row
                         hidden (- (model-top model) start))
              do (incf start (model-row-height model row)))
        (setf (model-width model) width)
        (setf (model-top model)
              (+ (loop for row in (model-rows model)
                       until (eq row first-visible)
                       sum (model-row-height model row))
                 (max 0 (min hidden (1- (model-row-height model first-visible)))))))))

(defun model-draw (model width height)
  (unless (eql width (model-width model))
    (model-change-width model width))
  (setf (model-height model) height)
  (model-settle model (if (model-following model)
                          (model-total-height model)
                          (model-top model))))

(defun model-column (model)
  "The number of the row at each vertical position of the view, or NIL."
  (let ((column (make-array (model-height model) :initial-element nil)))
    (loop with vpos = (- (model-top model))
          for row in (model-rows model)
          do (loop repeat (model-row-height model row)
                   do (when (< -1 vpos (model-height model))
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
         (previous nil))
    (clim3:connect scroller port)
    (let ((entry (clim3-framebuffer:find-zone-entry port scroller)))
      (labels ((append-row (area)
                 (incf number)
                 (clim3-demo:append-row
                  scroller
                  (make-instance 'area-row :area area :color (number-color number)))
                 (setf (model-rows model)
                       (append (model-rows model) (list (cons number area))))
                 (unless (model-following model)
                   (incf (model-unseen model))))
               (still-there-p (row-number)
                 (or (null row-number)
                     (find row-number (model-rows model) :key #'car)))
               (draw ()
                 (set-test-entry-size entry width height)
                 (clim3-framebuffer:update-entry entry)
                 (model-draw model width height)
                 (let ((following (clim3-demo:following-p scroller))
                       (column (if (plusp width) (shown-column entry) '())))
                   (holds (eq following (model-following model)))
                   (holds (= (clim3-demo:unseen-count scroller) (model-unseen model)))
                   (when (plusp width)
                     (holds (equal column (model-column model)))
                     ;; What the user is promised, stated without the model.
                     (when (and previous (not following)
                                (every #'still-there-p previous))
                       (classify :locked)
                       (holds (equal column previous)))
                     (when (and following (plusp height)
                                (>= (model-total-height model) height))
                       (classify :following)
                       (let ((last-row (find-if (lambda (row)
                                                  (plusp (model-row-height model row)))
                                                (model-rows model) :from-end t)))
                         (holds (eql (first (last column)) (car last-row))))))
                   (setf previous (if following nil column)))))
        (draw)
        (loop for (kind . arguments) in operations
              do (unless (member kind '(:append :remove :draw))
                   (setf previous nil))
                 (ecase kind
                   (:append (append-row (first arguments)))
                   (:remove
                    (when (model-rows model)
                      (clim3-demo:remove-oldest-row scroller)
                      (model-remove model)))
                   (:scroll
                    (decf (clim3:vpos rows) (first arguments))
                    (model-settle model (+ (model-top model) (first arguments))))
                   (:oldest
                    (setf (clim3:vpos rows) 0)
                    (model-settle model 0))
                   (:jump
                    (setf (clim3:vpos rows) most-negative-fixnum)
                    (model-settle model most-positive-fixnum))
                   (:resize (setf width (first arguments)
                                  height (second arguments)))
                   (:draw (draw))))
        (draw)))
    (clim3:disconnect scroller port)))

;;; Word wrapping.

(defparameter *wrap-styles*
  (list (clim3:text-style :free :sans :roman 12)
        (clim3:text-style :free :fixed :roman 12)
        (clim3:text-style :free :serif :italic 16)))

(define-generator gen-wrap-character () #'characterp
  (frequency (4 (gen-member #\a #\i #\m #\W #\f #\- #\.))
             (1 (gen-member #\Space))))

(defproperty wrap.lines-fit-and-lose-nothing
    ((characters (list (gen-wrap-character) :max-length 400))
     (style (gen-integer-in 0 2))
     (width (gen-integer-in 0 300)))
    (:suite :clim3.properties.follow)
  (let* ((port (make-instance 'test-port))
         (style (nth style *wrap-styles*))
         (string (coerce characters 'string))
         (lines (clim3-demo:wrap-lines port style string width)))
    (holds (equal string (format nil "~{~A~}" lines)))
    (holds (consp lines))
    (loop for (line . more) on lines
          do (holds (or (<= (length line) 1)
                        (<= (clim3:text-width port style line) width)))
             (when more
               (classify :wrapped)
               (holds (plusp (length line)))
               ;; A word is only cut if it does not fit on a line of its own.
               (holds (or (char= #\Space (char line (1- (length line))))
                          (not (find #\Space line))))))))

(defproperty wrap.chunks-make-no-difference
    ((chunks (list (list (gen-wrap-character) :max-length 12) :max-length 40))
     (style (gen-integer-in 0 2))
     (width (gen-integer-in 0 300)))
    (:suite :clim3.properties.follow)
  (let ((port (make-instance 'test-port))
        (style (nth style *wrap-styles*))
        (lines (list "")))
    (dolist (chunk chunks)
      (setf lines (clim3-demo:extend-lines port style lines
                                           (coerce chunk 'string) width)))
    (holds (equal lines
                  (clim3-demo:wrap-lines port style
                                         (format nil "~{~{~A~}~}" chunks) width)))))
