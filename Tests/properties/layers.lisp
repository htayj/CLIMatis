(cl:in-package #:clim3-properties)

;;; Layers over the content of a window, and what is left of them afterwards.

(defun area-of (zone)
  (multiple-value-bind (hpos vpos) (zone-origin zone)
    (list hpos vpos (clim3:width zone) (clim3:height zone))))

(defun areas-overlap-p (a b)
  (flet ((overlap-p (start size other-start other-size)
           (and (plusp size) (plusp other-size)
                (< start (+ other-start other-size))
                (< other-start (+ start size)))))
    (and (overlap-p (first a) (third a) (first b) (third b))
         (overlap-p (second a) (fourth a) (second b) (fourth b)))))

;;; An anchor is given as an area, or as a zone with that area. The model tries
;;; every position in the window and takes the best one, or does not care when
;;; there is no room beside the anchor.

(defun room-beside-p (start size extent limit)
  (or (<= (+ start size extent) limit) (<= extent start)))

(defproperty layers.floating-zones-stay-in-the-window
    ((window (tuple (gen-integer-in 1 200) (gen-integer-in 1 200)))
     (area (tuple (gen-integer-in 0 250) (gen-integer-in 0 250)
                  (gen-integer-in 0 60) (gen-integer-in 0 60)))
     (size (tuple (gen-integer-in 1 250) (gen-integer-in 1 250)))
     (side (gen-member :below :right :center))
     (zone-p (gen-boolean))
     (new-window (tuple (gen-integer-in 1 200) (gen-integer-in 1 200))))
    (:suite :clim3.properties.layers)
  (destructuring-bind (hpos vpos anchor-width anchor-height) area
    (let* ((anchor (clim3:at hpos vpos (clim3:brick anchor-width anchor-height)))
           (root (clim3:window (clim3:bboard* anchor)))
           (layer (make-instance 'clim3-ext:layer))
           (content (apply #'clim3:brick size)))
      (with-window (entry root (first window) (second window))
        (clim3-ext:add-layer root layer)
        (let ((floating (clim3-ext:float-zone
                         layer content :anchor (if zone-p anchor area) :side side)))
          (dolist (window (list window new-window))
            (set-test-entry-size entry (first window) (second window))
            (clim3-framebuffer:update-entry entry)
            (destructuring-bind (left top width height) (area-of floating)
              (destructuring-bind (window-width window-height) window
                (holds (= width (min window-width (first size))))
                (holds (= height (min window-height (second size))))
                (holds (<= 0 left (- window-width width)))
                (holds (<= 0 top (- window-height height)))
                (ecase side
                  (:center
                   (holds (<= (abs (- (* 2 left) (- window-width width))) 1))
                   (holds (<= (abs (- (* 2 top) (- window-height height))) 1)))
                  (:below
                   (when (and (room-beside-p vpos anchor-height height window-height)
                              (<= vpos window-height))
                     (classify :beside)
                     (holds (or (= top (+ vpos anchor-height))
                                (= (+ top height) vpos)
                                (= (+ top height) window-height)))
                     (when (<= (+ vpos anchor-height height) window-height)
                       (holds (= top (+ vpos anchor-height)))))
                   (when (<= (+ hpos width) window-width)
                     (holds (= left hpos))))
                  (:right
                   (when (<= (+ hpos anchor-width width) window-width)
                     (classify :beside)
                     (holds (= left (+ hpos anchor-width))))
                   (when (<= (+ vpos height) window-height)
                     (holds (= top vpos)))))
                (when (and (not (eq side :center))
                           (<= (+ hpos anchor-width) window-width)
                           (<= (+ vpos anchor-height) window-height)
                           (if (eq side :below)
                               (room-beside-p vpos anchor-height height window-height)
                               (room-beside-p hpos anchor-width width window-width)))
                  (holds (not (areas-overlap-p area (area-of floating)))))))))))))

;;; Twins. One window has menus and the other one does not, and otherwise the same
;;; happens to them. Whenever no menu is open, they must look the same and have
;;; the same state.

(define-condition twin-error (error) ())

(defvar *twin-with-menu* nil)

(defclass twin-field (clim3:wrap clim3:focusable clim3:visit)
  ((color :initarg :color :accessor twin-color)))

(defun check-no-layer (zone)
  (let ((port (clim3-ext:client zone)))
    (when (and port (null (clim3-gadgets::find-layer zone)))
      (holds (null (clim3-ext:layers port))))))

(defmethod clim3:handle-event ((zone twin-field) event)
  (check-no-layer zone)
  (typep event 'clim3:button-event))

(defmethod clim3:enter progn ((zone twin-field))
  (check-no-layer zone))

(defun twin-content (variant)
  (clim3:vbox*
   (clim3:hbox*
    (make-instance 'twin-field
     :children (clim3:brick 30 20 (clim3:opaque (aref *zone-colors* variant))))
    (clim3-gadgets:toggle (format nil "Toggle ~D" variant))
    (make-instance 'twin-field
     :children (clim3:brick 30 20 (clim3:opaque (aref *zone-colors* 5)))))
   (clim3-gadgets:list-box '("one" "two" "three" "four"))
   (clim3-gadgets:button (clim3-gadgets:text (format nil "Button ~D" variant)) nil)))

(defun twin-items-p (items)
  (every (lambda (item) (or (eq item :divider) (consp item))) items))

(define-generator gen-twin-items (&optional (depth 2)) #'twin-items-p
  (if (zerop depth)
      (generator (list (tuple "leaf") :max-length 12))
      (flet ((items () (generator (chain () (gen-twin-items (1- depth))))))
        (generator
         (list (frequency (4 (tuple "Entry" :value (gen-natural)))
                          (1 (gen-member :divider))
                          (2 (tuple "More" :items (items)))
                          (1 (tuple "Off" :enabled-p (gen-member nil))))
               :max-length 12)))))

(define-generator gen-twin-operation () #'consp
  (frequency (4 (tuple :menu (gen-twin-items) (gen-integer-in -10 200)
                       (gen-integer-in -10 200)))
             (2 (tuple :plain (gen-boolean)))
             (5 (tuple :move (gen-integer-in 0 199) (gen-integer-in 0 199)))
             (4 (tuple :press (gen-integer-in 1 3)))
             (4 (tuple :release (gen-integer-in 1 3)))
             (3 (tuple :wheel (gen-integer-in -3 3)))
             (5 (tuple :key (gen-member :down :up :right :left :end :space :tab
                                        :escape)))
             (1 (tuple :leave))
             (1 (tuple :focus-out))
             (2 (tuple :resize (gen-integer-in 1 200) (gen-integer-in 1 200)
                       (gen-member 1 5/4 2)))
             (2 (tuple :content (gen-integer-in 0 4)))
             ;; A timer or some other thread starts a drag.
             (2 (tuple :capture (gen-natural)))
             (1 (tuple :throw))
             (1 (tuple :error))))

(defun perform-twin-operation (entry operation)
  (destructuring-bind (kind &optional a b c) operation
    (ecase kind
      (:move (clim3-framebuffer:handle-pointer-position entry a b))
      (:press (clim3-framebuffer:handle-button-press entry a 0))
      (:release (clim3-framebuffer:handle-button-release entry a 0))
      (:wheel (clim3-framebuffer:handle-scroll entry 0 a 0))
      (:key (type-gadget-key entry a))
      (:leave (clim3-framebuffer:handle-pointer-leave entry))
      (:focus-out (clim3-framebuffer:handle-focus-out entry))
      (:resize (clim3-framebuffer:handle-resize entry a b c))
      (:content (clim3:update (clim3-framebuffer:zone entry) (twin-content a))))))

(defun focused-index (entry)
  (let ((zone (clim3-ext:focused-zone (clim3-framebuffer:port entry)
                                      (clim3-framebuffer:zone entry))))
    (and zone
         (position zone (zones-in 'clim3:focusable (clim3-framebuffer:zone entry))))))

(defmacro with-twins ((entry other) &body body)
  `(let ((root (clim3:window (twin-content 0)))
         (other-root (clim3:window (twin-content 0))))
     (with-window (,other other-root 200 200)
       (with-window (,entry root 200 200)
         ,@body))))

(defun check-twins (entry other)
  (clim3-framebuffer:update-entry entry)
  (clim3-framebuffer:update-entry other)
  (holds (null (clim3-ext:layers (clim3-framebuffer:zone entry))))
  (holds (null (clim3-ext:layers (clim3-framebuffer:port entry))))
  (holds (eql (focused-index entry) (focused-index other)))
  (holds (null (first-difference (clim3-framebuffer:pixel-array entry)
                                 (clim3-framebuffer:pixel-array other)))))

(defun layers-in-entry (entry)
  (clim3-ext:layers (clim3-framebuffer:zone entry)))

(defun check-focus-in-layer (entry)
  (let ((zone (clim3-ext:focused-zone (clim3-framebuffer:port entry)
                                      (clim3-framebuffer:zone entry))))
    (holds (or (null zone) (not (null (clim3-gadgets::find-layer zone)))))))

;;; A button that was pressed while a menu was open is still down when it is
;;; closed. The other window has not seen the press, so it does not see the release
;;; either.
(defproperty layers.leave-nothing-behind
    ((operations (list (gen-twin-operation))))
    (:suite :clim3.properties.layers :cost :stateful)
  (with-twins (entry other)
    (let ((port (clim3-framebuffer:port entry))
          (key-handler clim3:*key-handler*)
          (button-handler clim3:*button-handler*)
          (buttons '())
          (hidden-buttons '()))
      (labels ((call-other (operation)
                 (let ((clim3:*port* (clim3-framebuffer:port other)))
                   (perform-twin-operation other operation)))
               (open-p () (not (null (layers-in-entry entry))))
               (run ()
                 (loop until (null operations)
                       do (perform (pop operations))
                          (handle-posted-events port)))
               (check-closed ()
                 (holds (eq clim3:*key-handler* key-handler))
                 (holds (eq clim3:*button-handler* button-handler))
                 (holds (null clim3-ext:*input-context*))
                 (check-twins entry other))
               (choose (items hpos vpos)
                 (clim3:release-capture (clim3-framebuffer:port other))
                 (clim3-gadgets::run-menu
                  (clim3-framebuffer:zone entry)
                  (make-instance 'clim3-gadgets::menu-layer)
                  (lambda (layer)
                    (clim3-gadgets::open-panel
                     layer (clim3-gadgets::parse-menu-items items)
                     :anchor (list hpos vpos 1 1) :side :below))))
               (show-plain-layer (press-dismisses-p)
                 (clim3:release-capture (clim3-framebuffer:port other))
                 (let ((layer (make-instance 'clim3-gadgets:transient-layer
                               :press-dismisses-p press-dismisses-p)))
                   (clim3-gadgets:call-with-transient-layer
                    port (clim3-framebuffer:zone entry) layer
                    (lambda ()
                      (clim3-gadgets:show-transient-zone
                       layer (twin-content 0) :side :center)
                      (clim3:event-loop port)))))
               (perform (operation)
                 (destructuring-bind (kind &optional a b c) operation
                   (classify (list kind (if (open-p) :open :closed)))
                   (ecase kind
                     (:menu (choose a b c))
                     (:plain (show-plain-layer a))
                     (:capture
                      (when (open-p)
                        (let* ((zones (zones-in 'twin-field (clim3:child root)))
                               (zone (nth (mod a (length zones)) zones)))
                          (holds (null (clim3-ext:capture-pointer port zone zone))))))
                     (:throw (when (open-p) (throw 'away nil)))
                     (:error (when (open-p) (error 'twin-error)))
                     ((:move :leave :resize :content :focus-out)
                      (call-other operation)
                      (when (eq kind :focus-out)
                        (setf buttons '() hidden-buttons '()))
                      (perform-twin-operation entry operation))
                     (:press
                      (unless (member a buttons)
                        (push a buttons)
                        (if (open-p)
                            (push a hidden-buttons)
                            (call-other operation))
                        (perform-twin-operation entry operation)))
                     (:release
                      (when (member a buttons)
                        (setf buttons (remove a buttons))
                        (if (member a hidden-buttons)
                            (setf hidden-buttons (remove a hidden-buttons))
                            (call-other operation))
                        (perform-twin-operation entry operation)))
                     ((:wheel :key)
                      (unless (open-p)
                        (call-other operation))
                      (perform-twin-operation entry operation))))
                 (cond ((open-p)
                        (clim3-framebuffer:update-entry entry)
                        (check-focus-in-layer entry))
                       (t
                        (check-closed)))))
        ;; The menus run their own event loop, which is this function.
        (let ((*twin-with-menu* #'run))
          (loop until (null operations)
                do (catch 'away
                     (handler-case (run)
                       (twin-error () nil)))
                   (check-closed)))))))

(defmethod clim3:event-loop :around ((port test-port))
  (cond ((null *twin-with-menu*)
         (call-next-method))
        (t
         (clim3-framebuffer:update-entries port)
         (funcall *twin-with-menu*)
         ;; There are no more events.
         (throw 'away nil))))

;;; When the window is closed, all menus in it are, and the functions that wait for
;;; them go on.
(defproperty layers.closing-the-window-dismisses-the-menus
    ((windows (list (gen-boolean) :min-length 1 :max-length 5))
     (closed-p (gen-boolean)))
    (:suite :clim3.properties.layers)
  (let* ((port (make-instance 'scripted-port))
         (clim3:*port* port)
         (roots (list (clim3:window (twin-content 0)) (clim3:window (twin-content 1))))
         (closed (if closed-p (first roots) (second roots)))
         (returned '()))
    (dolist (root roots)
      (clim3:connect root port))
    (labels ((choose (windows depth)
               (lambda ()
                 (setf (scripted-port-script port)
                       (list (if (null windows)
                                 (lambda ()
                                   (clim3:disconnect closed port)
                                   (handle-posted-events port))
                                 (choose (rest windows) (1+ depth)))))
                 (let ((window (if (first windows) (first roots) (second roots))))
                   (when windows
                     (holds (equal (multiple-value-list
                                    (clim3:menu-choose '("a" "b") :window window))
                                   '(nil nil)))
                     (push depth returned))))))
      (catch 'end-of-script
        (setf (scripted-port-script port) (list (choose windows 0)))
        (clim3:event-loop port)))
    (let ((first-dismissed (position closed windows
                                     :key (lambda (window)
                                            (if window (first roots) (second roots))))))
      (holds (equal returned (if first-dismissed (list first-dismissed) '())))
      (holds (null (clim3-ext:layers port)))
      (dolist (root roots)
        (holds (null (clim3-ext:layers root))))
      (dolist (entry (clim3-framebuffer:zone-entries port))
        (clim3-framebuffer:update-entry entry)
        (holds (null (test-port-problems port)))))))

(defproperty layers.a-zone-stays-clear-of-its-anchor
    ((height (gen-integer-in 1 200)) (start (gen-integer-in 0 200))
     (anchor-height (gen-integer-in 0 60)) (wanted (gen-integer-in 1 250)))
    (:suite :clim3.properties.layers)
  (let* ((start (min start height))
         (anchor-height (min anchor-height (- height start)))
         (root (clim3:window (clim3:bboard* (clim3:at 3 start (clim3:brick 20 anchor-height)))))
         (layer (make-instance 'clim3-ext:layer))
         (above start)
         (below (- height start anchor-height)))
    (with-window (entry root 100 height)
      (clim3-ext:add-layer root layer)
      (let ((floating (clim3-ext:float-zone layer (clim3:brick 30 wanted)
                                            :anchor (list 3 start 20 anchor-height)
                                            :side :clear)))
        (clim3-framebuffer:update-entry entry)
        (classify (cond ((>= wanted (max above below)) :all-the-room) ((>= above below) :above)
                        (t :below)))
        (let ((size (min wanted (max above below))))
          (holds (equal (area-of floating)
                        (list 0 (if (>= above below) (- start size) (+ start anchor-height))
                              100 size))))))))
