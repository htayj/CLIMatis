(cl:in-package #:clim3-properties)

;;; What is at the top of a view stays there when the view gets another size.

(define-generator gen-kept-content () #'consp
  (frequency (6 (tuple :paragraph (gen-integer-in 1 120)))
             (2 (tuple :box (gen-integer-in 1 90)))
             (2 (tuple :flow (gen-integer-in 1 40)))
             (1 (tuple :bordered (gen-integer-in 1 80)))
             (1 (tuple :beside (gen-integer-in 1 80)))
             (1 (tuple :scaled (gen-integer-in 1 80) (gen-member 1/2 4/3 2)))
             (1 (tuple :tree (gen-integer-in 1 8)))))

(defun words-of (count)
  (format nil "~{~A~^ ~}" (loop for i below count
                                collect (subseq "wordswords" 0 (1+ (mod (* i 7) 9))))))

(defun kept-content (kind size &optional factor)
  (ecase kind
    (:paragraph (clim3:paragraph (words-of size)))
    (:box (clim3:brick 40 size))
    (:flow (clim3:flow (loop for i below size
                             collect (clim3:brick (+ 10 (mod (* i 7) 30)) (+ 9 (mod i 5))))))
    (:bordered (clim3:border 13 (clim3:vbox* (kept-content :paragraph size)
                                             (kept-content :paragraph 20))))
    (:beside (clim3:hbox* (clim3:hbrick 30) (kept-content :paragraph size)))
    (:scaled (clim3:scaled factor (kept-content :paragraph size)))
    (:tree (let ((tree (clim3:vtree)))
             (dotimes (i size tree)
               (clim3:insert-zone tree (kept-content :paragraph (* 11 (1+ i))) i))))))

(defun map-over-leaves (function zone top scale)
  "Call FUNCTION with each paragraph and each other zone without children, the position of
its top, and its scale."
  (let ((children '()))
    (unless (typep zone 'clim3:paragraph)
      (clim3-ext:map-over-children (lambda (child) (push child children)) zone))
    (cond ((null children) (funcall function zone top scale))
          (t (clim3-ext:impose-child-layouts zone)
             (dolist (child (nreverse children))
               (let ((child-scale (* scale (clim3-ext:child-scale zone))))
                 (map-over-leaves function child (+ top (* child-scale (clim3:vpos child)))
                                  child-scale)))))))

(defun line-extents (paragraph)
  "A list of (START END TOP BOTTOM) for each line."
  (loop for (start end) in (clim3-ext:paragraph-lines paragraph (clim3:width paragraph))
        collect (multiple-value-bind (hpos vpos height)
                    (clim3-ext:paragraph-index-position paragraph start)
                  (declare (ignore hpos))
                  (list start end vpos (+ vpos height)))))

(defun things-at-top (scroll)
  "A list of (ZONE START END) for each line and each other thing that is at the top of the
view."
  (let ((things '()) (child (clim3:child scroll)))
    (map-over-leaves
     (lambda (zone top scale)
       (loop for (start end line-top line-bottom)
               in (if (typep zone 'clim3:paragraph)
                      (line-extents zone)
                      (list (list 0 1 0 (clim3:height zone))))
             do (when (and (<= (+ top (* scale line-top)) 0)
                           (> (+ top (* scale line-bottom)) 0))
                  (push (list zone start end) things))))
     child (clim3:vpos child) 1)
    (nreverse things)))

(defun view-clamped-p (scroll)
  (let ((child (clim3:child scroll)))
    (or (zerop (clim3:vpos child))
        (<= (+ (clim3:vpos child) (clim3:height child)) (clim3:height scroll)))))

(defun still-at-top-p (thing scroll)
  "True if the line at the top has the first character of what was there."
  (destructuring-bind (zone index end) thing
    (declare (ignore end))
    (loop for (other-zone start end) in (things-at-top scroll)
            thereis (and (eq zone other-zone) (<= start index) (< index end)))))

(defun resize-view (width height)
  (set-test-entry-size (edge-entry) width height)
  (settle))

(define-generator gen-resize-operation () #'consp
  (frequency (3 (tuple :width (gen-integer-in 60 700)))
             (2 (tuple :height (gen-integer-in 20 400)))
             (4 (tuple :both (gen-integer-in 60 700) (gen-integer-in 20 400)))
             (2 (tuple :scroll (gen-integer-in 0 6000)))
             (1 (tuple :append (gen-integer-in 1 60)))))

;;; What the view does at the end of the contents is not in the model: what is expected is
;;; not known again before the user has moved the view.
(defproperty keep-line.the-top-stays
    ((contents (list (gen-kept-content) :min-length 1 :max-length 12))
     (position (gen-integer-in 0 3000))
     (operations (list (gen-resize-operation) :min-length 1 :max-length 10)))
    (:suite :clim3.properties.keep-line :cost :stateful)
  (with-edges (:width 300 :height 100)
    (let* ((rows (clim3:vbox (loop for content in contents
                                   collect (apply #'kept-content content))))
           (scroll (clim3:vscroll rows))
           (width 300) (height 100) (expected nil))
      (setf (clim3:child (edge-window)) scroll)
      (settle)
      (flet ((expect ()
               (setf expected (if (view-clamped-p scroll) nil (first (things-at-top scroll))))))
        (clim3:scroll-to scroll nil position)
        (settle)
        (expect)
        (loop for (kind argument other) in operations
              do (ecase kind
                   (:width (resize-view (setf width argument) height))
                   (:height (resize-view width (setf height argument)))
                   (:both (resize-view (setf width argument) (setf height other)))
                   (:append (setf (clim3:children rows)
                                  (append (clim3:children rows)
                                          (list (kept-content :paragraph argument))))
                    (settle))
                   (:scroll (clim3:scroll-to scroll nil argument)
                    (settle)
                    (expect)))
                 (cond ((view-clamped-p scroll) (setf expected nil))
                       (expected
                        (classify (list kind (type-of (first expected))))
                        (holds (still-at-top-p expected scroll)))))))))

;;; The place is not looked up anew for each width, so the view does not creep, and the
;;; hidden part of a line comes back.
(defproperty keep-line.the-view-comes-back
    ((contents (list (gen-kept-content) :min-length 1 :max-length 12))
     (position (gen-integer-in 0 3000))
     (widths (list (gen-integer-in 60 700) :min-length 1 :max-length 8)))
    (:suite :clim3.properties.keep-line)
  (with-edges (:width 300 :height 100)
    (let ((scroll (clim3:vscroll (clim3:vbox (loop for content in contents
                                                   collect (apply #'kept-content content))))))
      (setf (clim3:child (edge-window)) scroll)
      (settle)
      (clim3:scroll-to scroll nil position)
      (settle)
      (let ((old-position (clim3:vpos (clim3:child scroll))))
        (dolist (width widths)
          (resize-view width 100))
        (resize-view 300 100)
        (holds (= old-position (clim3:vpos (clim3:child scroll))))))))

;;; Lines are added, and the first ones deleted, in the same frame in which the size
;;; changes. Around the transcript, there can be what lets the user select the output.
(defproperty keep-line.a-limited-transcript-keeps-its-line
    ((lengths (list (gen-integer-in 1 60) :min-length 1 :max-length 8))
     (surface-p (gen-boolean))
     (position (gen-integer-in 1 2500))
     (steps (list (tuple (gen-integer-in 0 6) (gen-integer-in 60 700) (gen-integer-in 20 300))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.keep-line :cost :stateful)
  (with-edges (:width 300 :height 100)
    (let* ((transcript (clim3:transcript :wrap t :limit 20))
           (stream (clim3:make-text-output-stream transcript))
           (scroll (clim3:vscroll (if surface-p
                                      (clim3:selectable-output transcript)
                                      transcript))))
      (setf (clim3:child (edge-window)) scroll)
      (dotimes (i 24)
        (write-line (words-of (elt lengths (mod i (length lengths)))) stream))
      (settle)
      (clim3:scroll-to scroll nil position)
      (settle)
      (let ((expected (if (view-clamped-p scroll) nil (first (things-at-top scroll)))))
        (loop for (count width height) in steps
              do (dotimes (i count) (write-line (words-of (+ 5 (* 9 i))) stream))
                 (resize-view width height)
                 (cond ((or (view-clamped-p scroll)
                            (null expected)
                            (not (eq (clim3-ext:root-zone (first expected)) (edge-window))))
                        (setf expected nil))
                       (t (classify (min count 1))
                          (holds (still-at-top-p expected scroll)))))))))

;;; The pixel just above a block can straddle its boundary after a trim.
;;; An explicit scroll, even to that same pixel, makes a fresh choice.
(defproperty keep-line.a-fractional-trim-keeps-the-same-block
    ((factor (gen-member 5/3 3/2 4/3)) (count (gen-integer-in 8 20))
     (manual-p (gen-boolean)))
    (:suite :clim3.properties.keep-line)
  (let* ((output (clim3:transcript :wrap t :limit 3))
         (view (clim3:following-vscroll (clim3:scaled factor (clim3:selectable-output output))))
         (words (words-of count))
         (paragraph (clim3:paragraph (format nil "~A~%~A~%~A" words words words)))
         (tail (clim3:vbrick 500)))
    (clim3-ext:append-block output (clim3:vbrick 1))
    (clim3-ext:append-block output paragraph)
    (clim3-ext:append-block output tail)
    (with-window (entry view 175 60)
      (let* ((edge (* factor (clim3:offset tail))) (position (1- (ceiling edge))))
        (clim3:scroll-to view nil position)
        (clim3-framebuffer:update-entry entry)
        (write-line "new" (clim3:make-text-output-stream output))
        (let* ((rounded (clim3-ext:scroll-position view :vertical))
               (on-tail-p (and manual-p (>= rounded (- edge factor)))))
          (when manual-p (clim3:scroll-to view nil rounded))
          (set-test-entry-size entry 290 60)
          (clim3-framebuffer:update-entry entry)
          (holds (eq (if on-tail-p tail paragraph)
                     (clim3-layout::place-zone (clim3-layout::place view))))
          (holds (eq on-tail-p (>= (clim3-ext:scroll-position view :vertical)
                                   (* factor (clim3:offset tail))))))))))

(5am:def-test keep-line.an-end-is-followed (:suite :clim3.properties.keep-line)
  (with-edges (:width 300 :height 100)
    (let ((scroll (clim3:following-vscroll (kept-content :paragraph 500))))
      (setf (clim3:child (edge-window)) scroll)
      (settle)
      (dolist (width '(120 500 300 90))
        (resize-view width 100)
        (5am:is (= (- (clim3:vpos (clim3:child scroll)))
                   (- (clim3:height (clim3:child scroll)) 100)))))))

(defproperty keep-line.the-paragraph-can-become-shorter
    ((operation (gen-member :clear :update :follow)) (width (gen-integer-in 156 350)))
    (:suite :clim3.properties.keep-line :cost :stateful)
  (let* ((holder (clim3:wrap))
         (paragraph (clim3:keyed :body (clim3:paragraph (words-of 120))))
         (view (clim3:update holder (if (eq operation :follow)
                                        (clim3:following-vscroll paragraph)
                                        (clim3:vscroll paragraph)))))
    (with-window (entry holder 130 50)
      (unless (eq operation :follow) (clim3:scroll-to view nil 130))
      (clim3-framebuffer:update-entry entry)
      (set-test-entry-size entry 155 50)
      (clim3-framebuffer:update-entry entry)
      (holds (minusp (clim3:vpos paragraph)))
      (if (eq operation :update)
          (clim3:update holder (clim3:vscroll (clim3:keyed :body (clim3:paragraph "x"))))
          (clim3-ext:clear-sink paragraph))
      (clim3-framebuffer:update-entry entry)
      (set-test-entry-size entry width 50)
      (clim3-framebuffer:update-entry entry)
      (holds (eq paragraph (clim3:child view)))
      (holds (zerop (clim3:vpos paragraph))))))

;;; A zone can give itself other children for each width. Then nothing is at the top that
;;; could stay there.
(defclass remaking-zone
    (clim3:standard-zone clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-nothing-mixin
     clim3-ext:changing-child-position-changes-nothing-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ((%remade-for :initform nil :accessor remade-for))
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
                     :vsprawl (clim3-sprawl:sprawl 900 900 900)))

(defmethod clim3-ext:impose-child-layouts ((zone remaking-zone))
  (let ((width (clim3:width zone)))
    (unless (eql width (remade-for zone))
      (setf (remade-for zone) width)
      (setf (clim3:children zone) (list (kept-content :paragraph 200))))
    (let ((child (first (clim3:children zone))))
      (clim3-ext:ensure-hsprawl-valid child)
      (setf (clim3-ext:hpos child) 0
            (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width
                             (clim3-sprawl:size (clim3-ext:vsprawl-for-width child width))))))

(defproperty keep-line.other-children-for-each-width
    ((position (gen-integer-in 1 800))
     (sizes (list (tuple (gen-integer-in 60 700) (gen-integer-in 20 300))
                  :min-length 1 :max-length 5)))
    (:suite :clim3.properties.keep-line)
  (with-edges (:width 300 :height 100)
    (let ((scroll (clim3:vscroll (make-instance 'remaking-zone))))
      (setf (clim3:child (edge-window)) scroll)
      (settle)
      (clim3:scroll-to scroll nil position)
      (settle)
      (loop for (width height) in sizes
            for before = (clim3-ext:scroll-position scroll :vertical)
            do (resize-view width height)
               (holds (= (clim3-ext:scroll-position scroll :vertical)
                         (min before (- 900 height))))))))

(5am:def-test keep-line.the-place-is-not-in-the-wash (:suite :clim3.properties.keep-line)
  (dolist (wrap-p '(nil t))
    (let* ((transcript (clim3:transcript :wrap wrap-p))
           (surface (clim3:selectable-output transcript)))
      (dolist (vpos '(0 50 100000))
        (5am:is (eq transcript (clim3-layout::part-at surface vpos)))))))

;;; The rows of a text editor are not paragraphs, but the same is true for them. The caret is
;;; not in the view.
(defproperty keep-line.a-text-editor-comes-back
    ((position (gen-integer-in 700 4000))
     (sizes (list (tuple (gen-integer-in 80 900) (gen-integer-in 60 300))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.keep-line)
  (with-edges (:width 300 :height 200)
    (let ((editor (clim3-gadgets:text-editor
                   :wrap-p t :value (format nil "~{~A~%~}" (loop repeat 60 collect (words-of 40))))))
      (setf (clim3:child (edge-window)) editor)
      (settle)
      (let ((view (clim3-gadgets::view-zone editor)))
        (clim3:scroll-to view 0 position)
        (settle)
        (let ((old-position (clim3-ext:scroll-position view :vertical)))
          (holds (= old-position position))
          (loop for (width height) in sizes
                do (resize-view width height))
          (resize-view 300 200)
          (holds (= old-position (clim3-ext:scroll-position view :vertical))))))))
