(cl:in-package #:clim3-properties)

;;; What is there for the pointer is there for the keys, too.

;;; Scrollers that have the focus.


(defclass moody-field (field-zone)
  ((refuses-p :initform nil :accessor refuses-p)))

(defmethod clim3:accepts-focus-p ((zone moody-field))
  (not (refuses-p zone)))

(defun make-moody-field (child)
  (make-instance 'moody-field :accepts-p nil :children child))

(define-generator gen-scroller-operation () #'consp
  (frequency (4 (tuple :key (gen-member :up :down :home :end :page-up :page-down
                                        :left :right)))
             (3 (tuple :tab))
             (1 (tuple :back-tab))
             (2 (tuple :refuse (gen-boolean)))
             (2 (tuple :contents (gen-integer-in 10 400)))
             (1 (tuple :click))))

(defun model-scroll (position limit page key)
  (max 0 (min limit
              (ecase key
                (:up (- position 20))
                (:down (+ position 20))
                (:page-up (- position page))
                (:page-down (+ position page))
                (:home 0)
                (:end limit)
                ((:left :right) position)))))

(defproperty keyboard.a-scroller-takes-the-focus-if-nothing-inside-does
    ((field-inside-p (gen-boolean))
     (field-around-p (gen-boolean))
     (operations (list (gen-scroller-operation))))
    (:suite :clim3.properties.keyboard)
  "There is a field above the scroller, and perhaps one in it or around it."
  (let* ((*zone-log* '())
         (above (make-moody-field (clim3:brick 60 10)))
         (contents (clim3:brick 60 30))
         (inside (make-moody-field contents))
         (scroller (clim3-gadgets:scroller (if field-inside-p inside contents)
                                           :horizontal nil))
         (around (make-moody-field (clim3:vbrick 80 (clim3:wrap scroller))))
         (viewport (clim3-gadgets:viewport scroller))
         (root (clim3:vbox* above
                            (if field-around-p
                                around
                                (clim3:vbrick 80 (progn (setf (clim3:children around) nil)
                                                        scroller)))
                            (clim3:sponge)))
         (height 30)
         (position 0))
    (with-window (entry root 100 90)
      (flet ((stops ()
               (append (list above)
                       (if field-around-p (list around) '())
                       (cond ((and field-inside-p (not (refuses-p inside)))
                              (list inside))
                             ((and (> height 80) (not field-around-p))
                              (list scroller))
                             (t '())))))
        (loop for (kind argument) in operations
              for focused = (clim3:focused-zone root)
              for page = 60
              do (ecase kind
                   (:key
                    (type-gadget-key entry argument)
                    (when (and focused (not (eq focused above))
                               (member scroller (chain-to-root focused)))
                      (classify (if (eq focused scroller) :own-focus :focus-inside))
                      (setf position (model-scroll position (max 0 (- height 80)) page
                                                   argument))))
                   ((:tab :back-tab)
                    (let ((stops (stops)))
                      (type-gadget-key entry :tab (if (eq kind :tab) '() '(:shift)))
                      ;; One that has the focus keeps its place among the others.
                      (when (or (null focused) (member focused stops))
                        (holds (eq (clim3:focused-zone root)
                                   (neighbor focused (if (eq kind :tab)
                                                         stops
                                                         (reverse stops))))))
                      (setf position (clim3-ext:scroll-position viewport :vertical))))
                   (:refuse (setf (refuses-p inside) argument))
                   (:contents (resize-brick contents 60 argument)
                              (setf height argument
                                    position (max 0 (min position (- height 80)))))
                   (:click
                    (clim3-framebuffer:handle-pointer-position entry 5 40)
                    (clim3-framebuffer:handle-button-press entry 1 0)
                    (clim3-framebuffer:handle-button-release entry 1 0)
                    (when (and (not field-inside-p) (not field-around-p))
                      (holds (eq focused (clim3:focused-zone root))))))
                 (clim3-framebuffer:update-entry entry)
                 (holds (= position
                           (clim3-ext:scroll-position viewport :vertical))))))))

(5am:test (keyboard.parts-of-a-list-box-are-not-stops-of-their-own
           :suite :clim3.properties.keyboard)
  (let* ((choice (clim3-gadgets:list-box (loop for i below 40 collect i)))
         (root (clim3:wrap (clim3:vbrick 60 choice))))
    (with-window (entry root 100 60)
      (5am:is (eq choice (clim3:focus-next root)))
      (5am:is (eq choice (clim3:focus-next root))))))

(5am:test (keyboard.a-scroller-shows-that-it-has-the-focus
           :suite :clim3.properties.keyboard)
  (let ((scroller (clim3-gadgets:scroller (clim3:brick 300 300))))
    (with-window (entry scroller 80 60)
      (let ((before (copy-pixels entry)))
        (5am:is-true (clim3:focus scroller))
        (clim3-framebuffer:update-entry entry)
        (5am:is (not (equalp before (copy-pixels entry))))
        (setf (clim3:focused-zone scroller) nil)
        (clim3-framebuffer:update-entry entry)
        (5am:is (equalp before (copy-pixels entry)))))))
