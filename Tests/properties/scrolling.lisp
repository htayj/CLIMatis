(cl:in-package #:clim3-properties)

;;; Scroll zones, their operations, the wheel, and bars that are dragged.

(defun call-with-window (zone width height function)
  "Connect ZONE to a new test port and call FUNCTION with the entry of its window,
which has the size WIDTH, HEIGHT."
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (unwind-protect (funcall function entry)
        (clim3:disconnect zone port)))))

(defmacro with-window ((entry zone width height) &body body)
  `(call-with-window ,zone ,width ,height
                     (lambda (,entry) (declare (ignorable ,entry)) ,@body)))

(defun plain-brick (width height)
  (clim3:brick width height))

(defun resize-brick (brick width height)
  (setf (clim3:hsprawl brick) (clim3-sprawl:sprawl width width width)
        (clim3:vsprawl brick) (clim3-sprawl:sprawl height height height)))

(defun view-position (scroll)
  (list (clim3-ext:scroll-position scroll :horizontal)
        (clim3-ext:scroll-position scroll :vertical)))

;;; The view against a model, which is a pair of positions.

(defun scroll-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:to :by :set :units :wheel :shift-wheel :contents
                                 :window))
       t))

(define-generator gen-scroll-operation () #'scroll-operation-p
  (frequency (3 (tuple :to (gen-member nil 0 7 90 400) (gen-integer-in -50 400)))
             (3 (tuple :by (gen-integer-in -90 90) (gen-integer-in -90 90)))
             (2 (tuple :set (gen-integer-in -90 400) (gen-integer-in -90 400)))
             (2 (tuple :units (gen-member :horizontal :vertical)
                       (gen-member :line :page) (gen-integer-in -3 3)))
             (3 (tuple :wheel (gen-integer-in -3 3) (gen-integer-in -3 3)))
             (2 (tuple :shift-wheel (gen-integer-in -3 3) (gen-integer-in -3 3)))
             (1 (tuple :contents (gen-integer-in 0 300) (gen-integer-in 0 300)))
             (1 (tuple :window (gen-integer-in 0 120) (gen-integer-in 0 120)))))

;;; A vscroll of another width goes back to where the user has left it, once there is room
;;; for that again. The place in the model is that position, with the height of the contents
;;; when the width changed first, and the height of the window at the last layout.

(defun model-place-position (place content-height)
  (destructuring-bind (position old-height window-height) place
    (declare (ignore window-height))
    (cond ((>= position old-height) (+ content-height (- position old-height)))
          ((< position content-height) position)
          (t (max 0 (1- content-height))))))

(defun model-place-to-keep (place position content-height)
  (cond ((and place
              (= position
                 (max 0 (min (model-place-position place content-height)
                             (- content-height (third place))))))
         place)
        ((plusp position)
         (list position content-height nil))
        (t
         nil)))

(defun moves-view-down-p (operation before after)
  "Return true if the vertical position is set, maybe to what it was."
  (destructuring-bind (operator a &optional b c) operation
    (case operator
      ((:to :set) t)
      (:by (/= b 0))
      (:units (and (eq a :vertical) (/= c 0)))
      (:wheel (/= (second before) (second after)))
      (t nil))))

(defproperty scrolling.view-matches-a-model
    ((kind (gen-member 'clim3:scroll 'clim3:vscroll 'clim3:hscroll))
     (contents (tuple (gen-integer-in 0 300) (gen-integer-in 0 300)))
     (operations (list (gen-scroll-operation))))
    (:suite :clim3.properties.scrolling)
  (let* ((brick (apply #'plain-brick contents))
         (scroll (funcall kind brick))
         (window (list 60 50))
         (model (list 0 0))
         (place nil))
    (with-window (entry scroll 60 50)
      (flet ((settle (positions)
               (loop for position in positions
                     for content in contents
                     for size in window
                     for movable in (list (not (eq kind 'clim3:vscroll))
                                          (not (eq kind 'clim3:hscroll)))
                     collect (if movable
                                 (max 0 (min position (- content size)))
                                 0))))
        (dolist (operation operations)
          (destructuring-bind (operator a &optional b c) operation
            (let* ((before model)
                   (moved-p :unknown)
                   (target
                     (ecase operator
                       (:to (setf moved-p (clim3:scroll-to scroll a b))
                        (list (or a (first model)) b))
                       (:by (setf moved-p (clim3:scroll-by scroll a b))
                        (list (+ (first model) a) (+ (second model) b)))
                       (:set (setf (clim3:hpos brick) (- a) (clim3:vpos brick) (- b))
                        (list a b))
                       (:units
                        (setf moved-p (clim3:scroll-by-units scroll a b c))
                        (flet ((moved (position size axis)
                                 (if (eq axis a)
                                     (+ position
                                        (* c (if (eq b :line) 20 (max 20 (- size 20)))))
                                     position)))
                          (list (moved (first model) (first window) :horizontal)
                                (moved (second model) (second window) :vertical))))
                       (:wheel
                        (clim3-framebuffer:handle-pointer-position entry 0 0)
                        (clim3-framebuffer:handle-scroll entry a b 0)
                        (if (some #'zerop window)
                            model
                            (list (+ (first model) (* 40 a))
                                  (+ (second model) (* 60 b)))))
                       (:shift-wheel
                        (clim3-framebuffer:handle-pointer-position entry 0 0)
                        (clim3-framebuffer:handle-scroll entry a b 1)
                        (if (some #'zerop window)
                            model
                            (list (+ (first model)
                                     (* 40 (if (< (abs a) (abs b)) b a)))
                                  (second model))))
                       (:contents (setf contents (list a b))
                        (resize-brick brick a b)
                        model)
                       (:window
                        (let ((new-width-p (and (eq kind 'clim3:vscroll)
                                                (/= (first window) 0)
                                                (/= (first window) a)))
                              (height (second contents)))
                          (setf window (list a b))
                          (set-test-entry-size entry a b)
                          (when new-width-p
                            (setf place (model-place-to-keep place (second model) height)))
                          (if (and new-width-p place)
                              (list 0 (model-place-position place height))
                              model))))))
              (setf model (settle target))
              (when (moves-view-down-p operation before model)
                (setf place nil))
              (when place
                (setf place (list (first place) (second place) (second window))))
              (unless (eq moved-p :unknown)
                (classify (if moved-p :moved :did-not-move))
                (holds (eq (not (null moved-p)) (not (equal before model))))
                (holds (equal (view-position scroll) model)))))
          (clim3-framebuffer:update-entry entry)
          (holds (equal (view-position scroll) model)))))))

(defproperty scrolling.unconnected-zones-can-be-scrolled
    ((position (gen-integer-in -50 400)))
    (:suite :clim3.properties.scrolling)
  (let ((scroll (clim3:scroll (plain-brick 10 300))))
    (clim3:scroll-to scroll 0 position)
    (with-window (entry (clim3:brick 50 100 scroll) 50 100)
      (holds (equal (view-position scroll)
                    (list 0 (max 0 (min 200 position))))))))

;;; Turning the wheel by parts of a step adds up, and the innermost scroll zone
;;; that can still move is the one that moves.

(defproperty scrolling.parts-of-a-step-add-up
    ((parts (list (gen-integer-in 1 30) :max-length 30)))
    (:suite :clim3.properties.scrolling)
  (let ((scroll (clim3:scroll (plain-brick 10 5000))))
    (with-window (entry scroll 50 50)
      (clim3-framebuffer:handle-pointer-position entry 5 5)
      (dolist (part parts)
        (clim3-framebuffer:handle-scroll entry 0 (/ part 100) 0))
      (holds (= (clim3-ext:scroll-position scroll :vertical)
                (floor (* 60 (reduce #'+ parts)) 100))))))

(defproperty scrolling.wheel-goes-to-the-innermost-zone-with-room
    ((inner-height (gen-integer-in 0 300))
     (outer-height (gen-integer-in 60 300))
     (turns (list (gen-integer-in -4 4))))
    (:suite :clim3.properties.scrolling)
  (let* ((inner (clim3:scroll (plain-brick 40 inner-height)))
         (below (max 0 (- outer-height 60)))
         (outer (clim3:scroll (clim3:vbox* (clim3:brick 40 60 inner)
                                           (plain-brick 40 below))))
         (inner-position 0)
         (outer-position 0)
         (rest-of-inner (max 0 (- inner-height 60))))
    (with-window (entry outer 40 60)
      (dolist (turn turns)
        ;; The outer zone can move the inner one away from the pointer.
        (when (< outer-position 60)
          (clim3-framebuffer:handle-pointer-position entry 5 0)
          (clim3-framebuffer:handle-scroll entry 0 turn 0)
          (flet ((moved (position limit)
                   (max 0 (min limit (+ position (* 60 turn))))))
            (cond ((/= (moved inner-position rest-of-inner) inner-position)
                   (classify :inner)
                   (setf inner-position (moved inner-position rest-of-inner)))
                  (t
                   (classify :outer)
                   (setf outer-position (moved outer-position below))))))
        (clim3-framebuffer:update-entry entry)
        (holds (= (clim3-ext:scroll-position inner :vertical) inner-position))
        (holds (= (clim3-ext:scroll-position outer :vertical) outer-position))))))

;;; Bars.

(defproperty scrolling.bar-touches-an-end-when-the-scrollee-does
    ((scrollee-size (gen-integer-in 1 5000))
     (scroller-size (gen-integer-in 1 300))
     (positions (tuple (gen-integer-in 0 5000) (gen-integer-in 0 5000)))
     (size (gen-integer-in 0 300))
     (min-size (gen-integer-in 0 40)))
    (:suite :clim3.properties.scrolling)
  (let* ((limit (max 0 (- scrollee-size scroller-size)))
         (positions (sort (mapcar (lambda (position) (min limit position)) positions)
                          #'<))
         (bars (loop for position in positions
                     collect (multiple-value-list
                              (clim3-layout::bar-geometry
                               (- position) scrollee-size scroller-size
                               size min-size)))))
    (holds (<= (first (first bars)) (first (second bars))))
    (loop for position in positions
          for (bar-position bar-size) in bars
          for travel = (- size bar-size)
          do (holds (<= 0 bar-position travel))
             (when (plusp limit)
               (when (zerop position) (holds (zerop bar-position)))
               (when (= position limit) (holds (= bar-position travel)))
               (when (>= travel 2)
                 (classify :room)
                 (when (zerop bar-position) (holds (zerop position)))
                 (when (= bar-position travel) (holds (= position limit))))))))

(defun scrollbars-of (zone)
  (let ((bars '()))
    (labels ((walk (zone)
               (when (typep zone 'clim3-gadgets:draggable-scrollbar)
                 (push zone bars))
               (clim3-ext:map-over-children #'walk zone)))
      (walk zone))
    (nreverse bars)))

(defun vertical-bar-of (zone)
  (find :vertical (scrollbars-of zone) :key #'clim3-gadgets:orientation))

;;; Try all subsets, smallest first.  Two bars can each be needed only
;;; because the other is there, in which case neither belongs.
(defun reference-filling-view (puddle width height hbar vbar)
  (loop for (h v) in '((nil nil) (t nil) (nil t) (t t))
        when (and (or (not h) hbar) (or (not v) vbar))
          do (let* ((w (if v (max 0 (- width (clim3-sprawl:size (clim3:hsprawl vbar)))) width))
                    (hgt (if h (max 0 (- height (clim3-sprawl:size (clim3:vsprawl hbar)))) height))
                    (cw (if hbar (max w (puddle-natural-width puddle)) w))
                    (ch (if vbar (max hgt (puddle-height puddle cw)) hgt)))
               (when (and (eq h (> cw w)) (eq v (> ch hgt)))
                 (return (values w hgt cw ch))))
        finally (error "No consistent set of scrollbars.")))

(defclass measured-puddle (puddle)
  ((measurements :initform 0 :accessor puddle-measurements)))

(defmethod clim3-ext:compute-vsprawl-for-width :before ((zone measured-puddle) width)
  (declare (ignore width))
  (incf (puddle-measurements zone)))

(defproperty scrolling.only-the-needed-bars
    ((directions (gen-member :both :horizontal :vertical))
     (steps (list (tuple (gen-integer-in 0 150) (gen-integer-in 0 150)
                         (gen-integer-in 0 150) (gen-integer-in 0 12000))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.scrolling)
  (let* ((puddle (make-instance 'measured-puddle :natural-width 0 :area 0))
         (scroller (clim3-gadgets:scroller puddle :bars :when-needed
                                         :horizontal (not (eq directions :vertical))
                                         :vertical (not (eq directions :horizontal))))
         (view (clim3-gadgets:viewport scroller))
         (hbar (find :horizontal (scrollbars-of scroller) :key #'clim3-gadgets:orientation))
         (vbar (vertical-bar-of scroller)))
    (holds (eq (null hbar) (eq directions :vertical)))
    (holds (eq (null vbar) (eq directions :horizontal)))
    (with-window (entry scroller 100 100)
      (loop for (width height preferred area) in steps
            do (change-puddle puddle area preferred)
               (set-test-entry-size entry width height)
               (clim3-framebuffer::update-entry-once entry nil)
               ;; A view reduced to nothing need not have been visited.
               (when (or (< width 20) (< height 20))
                 (clim3-ext:ensure-layout-valid view))
               (multiple-value-bind (w h cw ch)
                   (reference-filling-view puddle width height hbar vbar)
                 (classify (list (< w width) (< h height)))
                 (flet ((check ()
                          (holds (= w (clim3:width view)))
                          (holds (= h (clim3:height view)))
                          (holds (= cw (clim3:width puddle)))
                          (holds (= ch (clim3:height puddle)))
                          (when hbar
                            (holds (= h (clim3:vpos hbar)))
                            (holds (= w (clim3:width hbar)))
                            (holds (= (- height h) (clim3:height hbar))))
                          (when vbar
                            (holds (= w (clim3:hpos vbar)))
                            (holds (= h (clim3:height vbar)))
                            (holds (= (- width w) (clim3:width vbar))))
                          (holds (= (- cw w) (clim3-ext:scroll-limit view :horizontal)))
                          (holds (= (- ch h) (clim3-ext:scroll-limit view :vertical)))
                          (holds (eq (clim3:accepts-focus-p scroller)
                                     (or (> cw w) (> ch h))))))
                   ;; The first layout is final.  Neither another layout nor
                   ;; scrolling to the end can bring back a bar or lose one.
                   (check)
                   ;; Even starting without a cached height, the bars need at
                   ;; most two measurements: full width and beside a bar.
                   (setf (clim3:vsprawl puddle) nil (puddle-measurements puddle) 0)
                   (clim3-ext:impose-child-layouts scroller)
                   (holds (<= (puddle-measurements puddle) 2))
                   (clim3:scroll-to view 100000 100000)
                   (clim3-ext:ensure-layout-valid view)
                   (check)
                   (holds (equal (view-position view) (list (- cw w) (- ch h))))))))))

(defproperty scrolling.the-clients-sprawl-does-not-decide-about-bars
    ((small (gen-integer-in 0 100)) (large (gen-integer-in 101 250)))
    (:suite :clim3.properties.scrolling)
  (dolist (axis '(:horizontal :vertical))
    (dolist (size (list small large))
      (let* ((horizontal (eq axis :horizontal))
             (hint (clim3-sprawl:sprawl 0 (if (= size small) large small) nil))
             (contents (if horizontal (plain-brick size 40) (plain-brick 40 size)))
             (scroller (clim3-gadgets:scroller contents :bars :when-needed
                                             :horizontal horizontal :vertical (not horizontal)))
             (view (clim3-gadgets:viewport scroller))
             (bar (first (scrollbars-of scroller))))
        (with-window (entry scroller 100 100)
          (if horizontal (setf (clim3:hsprawl scroller) hint) (setf (clim3:vsprawl scroller) hint))
          (clim3-framebuffer:update-entry entry)
          (clim3-ext:ensure-layout-valid view)
          (holds (= (max 0 (- size 100)) (clim3-ext:scroll-limit view axis)))
          (holds (eq (> size 100) (plusp (if horizontal (clim3:height bar) (clim3:width bar))))))))))

;;; The two tall bricks sit together only at the narrower width.  There is
;;; no fixed point: removing the bar would make the flow too tall again.
(defproperty scrolling.a-shorter-flow-beside-a-bar-keeps-it
    ((height (gen-integer-in 70 119)))
    (:suite :clim3.properties.scrolling)
  (let* ((flow (clim3:flow (list (plain-brick 50 10) (plain-brick 50 60) (plain-brick 30 60))
                           :hspacing 0 :vspacing 0))
         (scroller (clim3-gadgets:scroller flow :horizontal nil :bars :when-needed))
         (view (clim3-gadgets:viewport scroller)))
    (with-window (entry scroller 100 height)
      (dotimes (i 3)
        (clim3-ext:ensure-layout-valid view)
        (holds (plusp (clim3:width (vertical-bar-of scroller))))
        (holds (zerop (clim3-ext:scroll-limit view :vertical)))
        (holds (= height (clim3:height flow)))))))

(defproperty scrolling.a-page-fills-and-comes-back-to-its-place
    ((height (gen-integer-in 101 400)) (position (gen-integer-in 1 400))
     (extra (gen-integer-in 0 100)))
    (:suite :clim3.properties.scrolling)
  (let* ((page (clim3:vframe height height nil (clim3:sponge)))
         (scroller (clim3-gadgets:scroller page :horizontal nil :bars :when-needed))
         (view (clim3-gadgets:viewport scroller)))
    (with-window (entry scroller 100 100)
      (clim3-ext:ensure-vsprawl-valid scroller)
      (holds (equal (sprawl-values (clim3:vsprawl scroller)) (list 0 height nil)))
      (clim3:scroll-to view nil position)
      (clim3-framebuffer:update-entry entry)
      (set-test-entry-size entry 100 (+ height extra))
      (clim3-framebuffer:update-entry entry)
      (holds (= (clim3:width page) 100))
      (holds (= (clim3:height page) (+ height extra)))
      (holds (zerop (clim3:vpos page)))
      (set-test-entry-size entry 100 100)
      (clim3-framebuffer:update-entry entry)
      (holds (= (clim3:height page) height))
      (holds (= (clim3-ext:scroll-position view :vertical) (min position (- height 100)))))))

(defun bar-place (scrollbar)
  "The position in the window of the middle of the bar, and its two dimensions
along the track: its position in the track and its size."
  (let* ((track (clim3-gadgets:track scrollbar))
         (bar (clim3:children track)))
    (multiple-value-bind (hpos vpos) (zone-origin bar)
      (values (+ hpos (floor (clim3:width bar) 2))
              (+ vpos (floor (clim3:height bar) 2))
              (clim3:vpos bar) (clim3:height bar) (clim3:height track)))))

(defun make-tall-scroller (height)
  (let ((brick (plain-brick 30 height)))
    (values (clim3-gadgets:scroller brick) brick)))

(defproperty scrolling.a-bar-can-disappear-during-a-drag
    ((height (gen-integer-in 500 2000)) (small (gen-integer-in 0 200)))
    (:suite :clim3.properties.scrolling)
  (let* ((contents (plain-brick 40 height))
         (scroller (clim3-gadgets:scroller contents :horizontal nil :bars :when-needed))
         (view (clim3-gadgets:viewport scroller))
         (bar (vertical-bar-of scroller)))
    (with-window (entry scroller 100 200)
      (multiple-value-bind (x y) (bar-place bar)
        (clim3-framebuffer:handle-pointer-position entry x y)
        (clim3-framebuffer:handle-button-press entry 1 0)
        (clim3-framebuffer:handle-pointer-position entry x (+ y 50))
        (holds (plusp (clim3-ext:scroll-position view :vertical)))
        (resize-brick contents 40 small)
        (clim3-framebuffer:update-entry entry)
        (holds (zerop (clim3:width bar)))
        (clim3-framebuffer:handle-pointer-position entry x (+ y 70))
        (clim3-framebuffer:handle-button-release entry 1 0)
        (holds (zerop (clim3-ext:scroll-position view :vertical)))
        (resize-brick contents 40 height)
        (clim3-framebuffer:update-entry entry)
        (holds (plusp (clim3:width bar)))
        (clim3-framebuffer:handle-pointer-position entry x (+ y 90))
        (holds (zerop (clim3-ext:scroll-position view :vertical)))))))

(defproperty scrolling.dragging-back-restores-the-position
    ((height (gen-integer-in 200 20000))
     (start (gen-integer-in 0 20000))
     (distances (list (gen-integer-in -300 300))))
    (:suite :clim3.properties.scrolling)
  (let* ((scroller (make-tall-scroller height))
         (viewport (clim3-gadgets:viewport scroller))
         (scrollbar (vertical-bar-of scroller)))
    (with-window (entry scroller 100 200)
      (clim3:scroll-to viewport nil start)
      (clim3-framebuffer:update-entry entry)
      (let ((limit (clim3-ext:scroll-limit viewport :vertical))
            (before (clim3-ext:scroll-position viewport :vertical))
            (seen '()))
        (multiple-value-bind (hpos vpos bar-start bar-size track-size)
            (bar-place scrollbar)
          (let ((travel (- track-size bar-size)))
            (clim3-framebuffer:handle-pointer-position entry hpos vpos)
            (clim3-framebuffer:handle-button-press entry 1 0)
            (holds (= before (clim3-ext:scroll-position viewport :vertical)))
            (dolist (distance (append distances '(0)))
              ;; Leaving the scrollbar sideways makes no difference.
              (clim3-framebuffer:handle-pointer-position
               entry (- hpos (abs distance)) (+ vpos distance))
              (clim3-framebuffer:update-entry entry)
              (let ((position (clim3-ext:scroll-position viewport :vertical))
                    (wanted (+ bar-start distance)))
                (push (cons distance position) seen)
                (cond ((zerop distance)
                       (holds (= position before)))
                      ((<= wanted 0)
                       (classify :start)
                       (holds (zerop position)))
                      ((>= wanted travel)
                       (classify :end)
                       (holds (= position limit)))
                      (t
                       (classify :between)
                       (holds (<= (abs (- (nth-value 2 (bar-place scrollbar)) wanted))
                                  1))))))
            (clim3-framebuffer:handle-pointer-position entry hpos (+ vpos 50))
            (clim3-framebuffer:handle-key-press entry 27 0)
            (holds (= before (clim3-ext:scroll-position viewport :vertical)))
            (clim3-framebuffer:handle-button-release entry 1 0)
            ;; The position grows with the distance.
            (loop for (a . position) in seen
                  do (loop for (b . other) in seen
                           do (when (< a b) (holds (<= position other)))))
            ;; Nothing happens after the release.
            (clim3-framebuffer:handle-pointer-position entry hpos (+ vpos 50))
            (holds (= before (clim3-ext:scroll-position viewport :vertical)))))))))

(defproperty scrolling.contents-that-change-do-not-move-the-view
    ((height (gen-integer-in 500 5000))
     (start (gen-integer-in 0 5000))
     (steps (list (tuple (gen-integer-in 0 2000) (gen-integer-in -3 3)))))
    (:suite :clim3.properties.scrolling)
  (multiple-value-bind (scroller brick) (make-tall-scroller height)
    (let ((viewport (clim3-gadgets:viewport scroller))
          (scrollbar (vertical-bar-of scroller)))
      (with-window (entry scroller 100 200)
        (clim3:scroll-to viewport nil start)
        (clim3-framebuffer:update-entry entry)
        (multiple-value-bind (hpos vpos wanted) (bar-place scrollbar)
          (clim3-framebuffer:handle-pointer-position entry hpos vpos)
          (clim3-framebuffer:handle-button-press entry 1 0)
          (loop with side = 0
                for (growth distance) in steps
                for position = (clim3-ext:scroll-position viewport :vertical)
                do (incf height growth)
                   (resize-brick brick 30 height)
                   (clim3-framebuffer:update-entry entry)
                   ;; Moving across the track is not dragging.
                   (setf side (- 1 side))
                   (clim3-framebuffer:handle-pointer-position
                    entry (- hpos side) vpos)
                   (holds (= position (clim3-ext:scroll-position viewport :vertical)))
                   (incf vpos distance)
                   (incf wanted distance)
                   (clim3-framebuffer:handle-pointer-position
                    entry (- hpos side) vpos)
                   (let ((new (clim3-ext:scroll-position viewport :vertical))
                         (travel (multiple-value-bind (hpos vpos start size track-size)
                                     (bar-place scrollbar)
                                   (declare (ignore hpos vpos start))
                                   (- track-size size))))
                     (cond ((zerop distance) (holds (= new position)))
                           ((>= wanted travel)
                            (holds (= new (- height (clim3:height viewport)))))
                           ((<= wanted 0) (holds (zerop new)))
                           ;; The view moves in proportion to what is left, and
                           ;; does not catch up with the new contents.
                           ((and (plusp growth) (< 0 (- wanted distance) travel))
                            (classify :after-growth)
                            (let* ((limit (- height (clim3:height viewport)))
                                   (from (- wanted distance))
                                   (slope (if (plusp distance)
                                              (/ (- limit position) (- travel from))
                                              (/ position from))))
                              (holds (<= (abs (- new position (* slope distance)))
                                         1))))
                           ((plusp distance) (holds (>= new position)))
                           (t (holds (<= new position))))))
          (clim3-framebuffer:handle-pointer-position entry hpos 1000)
          (holds (= (clim3-ext:scroll-position viewport :vertical) (- height
                                                                      (clim3:height viewport))))
          (clim3-framebuffer:handle-pointer-position entry hpos -1000)
          (holds (zerop (clim3-ext:scroll-position viewport :vertical))))))))

(defproperty scrolling.a-press-in-the-track-pages-towards-the-pointer
    ((height (gen-integer-in 500 5000))
     (start (gen-integer-in 0 5000))
     (place (gen-integer-in 0 186)))
    (:suite :clim3.properties.scrolling)
  (let* ((scroller (make-tall-scroller height))
         (viewport (clim3-gadgets:viewport scroller))
         (scrollbar (vertical-bar-of scroller)))
    (with-window (entry scroller 100 200)
      (clim3:scroll-to viewport nil start)
      (clim3-framebuffer:update-entry entry)
      (let ((before (clim3-ext:scroll-position viewport :vertical))
            (page (clim3:scroll-step (clim3:children viewport) :vertical :page)))
        (multiple-value-bind (hpos vpos bar-start bar-size) (bar-place scrollbar)
          (declare (ignore vpos))
          (clim3-framebuffer:handle-pointer-position entry hpos place)
          (clim3-framebuffer:handle-button-press entry 1 0)
          (clim3-framebuffer:handle-button-release entry 1 0)
          (let ((where (cond ((< place bar-start) -1)
                             ((< place (+ bar-start bar-size)) 0)
                             (t 1))))
            (classify where)
            (holds (= (clim3-ext:scroll-position viewport :vertical)
                      (max 0 (min (- height (clim3:height viewport))
                                  (+ before (* where page))))))))))))

;;; A bar is right in the first frame, wherever the scrollbar is.

(defproperty scrolling.bars-do-not-lag
    ((contents (tuple (gen-integer-in 0 900) (gen-integer-in 0 900)))
     (bar-first-p (gen-boolean))
     (deep-p (gen-boolean))
     (sizes (list (tuple (gen-integer-in 20 200) (gen-integer-in 1 200))
                  :min-length 1 :max-length 5)))
    (:suite :clim3.properties.scrolling)
  (let* ((scroll (clim3:scroll (apply #'plain-brick contents)))
         (place (if deep-p (clim3:border 3 (clim3:vbox* (clim3:pile* scroll))) scroll))
         (scrollbar (clim3-gadgets:vscrollbar scroll))
         (zone (clim3:hbox (if bar-first-p
                               (list scrollbar place)
                               (list place scrollbar)))))
    (with-window (entry zone 100 100)
      (loop for (width height) in sizes
            do (set-test-entry-size entry width height)
               (clim3-framebuffer::update-entry-once entry nil)
               (let* ((track (clim3-gadgets:track scrollbar))
                      (bar (clim3:children track)))
                 (holds (equal (list (clim3:vpos bar) (clim3:height bar))
                               (multiple-value-list
                                (clim3-layout::bar-geometry
                                 (- (clim3-ext:scroll-position scroll :vertical))
                                 (second contents) (clim3:height scroll)
                                 (clim3:height track) 39)))))))))

;;; Scrolling a zone into view. The zones are cells of nested scroll zones.

(defun rectangle-visible-p (zone root)
  "True if all of ZONE is inside every scroll zone that contains it."
  (loop with hpos = 0 and vpos = 0
        with width = (clim3:width zone) and height = (clim3:height zone)
        for child = zone then parent
        for parent = (clim3-ext:parent child)
        until (eq child root)
        do (incf hpos (clim3:hpos child))
           (incf vpos (clim3:vpos child))
        always (or (not (typep parent 'clim3-ext:scroll-mixin))
                   (and (<= 0 hpos (- (clim3:width parent) width))
                        (<= 0 vpos (- (clim3:height parent) height))))))

(defproperty scrolling.into-view
    ((inner-size (gen-integer-in 30 60))
     (outer-size (gen-integer-in 60 120))
     (inner-kind (gen-member 'clim3:scroll 'clim3:vscroll))
     (targets (list (tuple (gen-integer-in 0 9) (gen-integer-in 0 9)))))
    (:suite :clim3.properties.scrolling)
  (let* ((cells '())
         (tables (loop repeat 10
                       collect (let ((zones (loop repeat 10
                                                  collect (plain-brick 25 25))))
                                 (push zones cells)
                                 (clim3:brick inner-size inner-size
                                              (funcall inner-kind
                                                       (clim3:vbox zones))))))
         (outer (clim3:scroll (clim3:vbox (reverse tables)))))
    (with-window (entry outer outer-size outer-size)
      (loop for (table row) in targets
            for zone = (nth row (nth table cells))
            do (clim3-ext:ensure-layout-valid (clim3-ext:parent zone))
               (let ((visible-p (rectangle-visible-p zone outer))
                     (moved-p (clim3:scroll-into-view zone)))
                 (classify (if visible-p :already-visible :moved))
                 (holds (eq (not (null moved-p)) (not visible-p))))
               (holds (rectangle-visible-p zone outer))
               (holds (not (clim3:scroll-into-view zone)))
               (clim3-framebuffer:update-entry entry)
               (holds (rectangle-visible-p zone outer))))))

(defproperty scrolling.a-large-zone-shows-its-start
    ((size (gen-integer-in 51 200))
     (above (gen-integer-in 0 200))
     (start (gen-integer-in 0 400)))
    (:suite :clim3.properties.scrolling)
  (let* ((zone (plain-brick 10 size))
         (scroll (clim3:scroll (clim3:vbox* (plain-brick 10 above) zone))))
    (with-window (entry scroll 50 50)
      (clim3:scroll-to scroll 0 start)
      (clim3:scroll-into-view zone)
      (holds (= above (clim3-ext:scroll-position scroll :vertical)))
      (holds (not (clim3:scroll-into-view zone))))))

;;; Contents whose height depends on their width. Without a horizontal scrollbar,
;;; they are as wide as the view, and with one, they have their natural width.

(defun contents-height (children width)
  (loop for (kind a b) in children
        sum (if (eq kind :puddle) (ceiling a (max 1 width)) b)))

(defun substitute-nth (element index list)
  (loop for old in list
        for i from 0
        collect (if (= i index) element old)))

(defproperty scrolling.contents-have-the-height-for-their-width
    ((kind (gen-member :vbox :vtree))
     (children (list (gen-layout-leaf) :max-length 8))
     (horizontal-p (gen-boolean))
     (steps (list (tuple (gen-integer-in 60 250) (gen-integer-in 60 200)
                         (gen-integer-in 0 3000) (gen-boolean))
                  :min-length 1 :max-length 6)))
    (:suite :clim3.properties.scrolling)
  (when (null children)
    (discard))
  (multiple-value-bind (contents puddles) (build-layout (list kind children))
    (let* ((scroller (clim3-gadgets:scroller contents :horizontal horizontal-p))
           (viewport (clim3-gadgets:viewport scroller))
           (scrollbar (vertical-bar-of scroller))
           (index (position :puddle children :key #'first))
           ;; The puddles are in the order in which they were made.
           (puddle (and index (find (second (nth index children)) puddles
                                    :key #'puddle-area))))
      (with-window (entry scroller 100 100)
        (loop for (width height area drag-p) in steps
              for before = (clim3-ext:scroll-position viewport :vertical)
              for width-before = (clim3:width contents)
              do (set-test-entry-size entry width height)
                 (when puddle
                   (change-puddle puddle area (puddle-natural-width puddle))
                   (setf children (substitute-nth
                                   (list :puddle area (puddle-natural-width puddle))
                                   index children)))
                 (clim3-framebuffer:update-entry entry)
                 (let* ((contents-width
                          (if horizontal-p
                              (clim3-sprawl:size (clim3:hsprawl contents))
                              (clim3:width viewport)))
                        (contents-height (contents-height children contents-width)))
                   (holds (= (clim3:width contents) contents-width))
                   (holds (= (clim3:height contents) contents-height))
                   (let ((limit (max 0 (- contents-height (clim3:height viewport)))))
                     (classify (if (plusp limit) :scrollable :fits))
                     (holds (= (clim3-ext:scroll-limit viewport :vertical) limit))
                     ;; See the properties KEEP-LINE for what another width does.
                     (if (eql width-before contents-width)
                         (holds (= (clim3-ext:scroll-position viewport :vertical)
                                   (min before limit)))
                         (holds (<= 0 (clim3-ext:scroll-position viewport :vertical) limit)))
                     (cond (drag-p
                            (multiple-value-bind (hpos vpos) (bar-place scrollbar)
                              (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                              (clim3-framebuffer:handle-button-press entry 1 0)
                              (clim3-framebuffer:handle-pointer-position
                               entry hpos (+ vpos 300))
                              (clim3-framebuffer:handle-button-release entry 1 0)))
                           (t
                            (clim3:scroll-to viewport nil 100000)))
                     (clim3-framebuffer:update-entry entry)
                     (holds (= (clim3-ext:scroll-position viewport :vertical)
                               limit)))))))))

;;; The zone behind a row has the height that the cells have for the width of the
;;; table, whatever its own height would be, and a click in a cell is in it.
(defproperty scrolling.row-zones-are-as-high-as-the-cells
    ((areas (list (tuple (gen-integer-in 0 3000) (gen-integer-in 0 3000))
                  :min-length 1 :max-length 4))
     (row-area (gen-integer-in 0 5000))
     (widths (list (gen-integer-in 40 200) :min-length 1 :max-length 4)))
    (:suite :clim3.properties.scrolling)
  (when (null areas)
    (discard))
  (let* ((cells (loop for row in areas
                      collect (loop for area in row
                                    collect (make-instance 'puddle
                                              :area area :natural-width 90))))
         (row-zones '())
         (table (clim3:table cells
                             :columns '((:align :fill) (:align :fill))
                             :hspacing 0 :vspacing 0
                             :row-zone (lambda (index)
                                         (declare (ignore index))
                                         (first (push (clim3:wrap
                                                       (make-instance 'puddle
                                                         :area row-area
                                                         :natural-width 50))
                                                      row-zones))))))
    (setf row-zones (reverse row-zones))
    (with-window (entry (clim3:vscroll table) (first widths) 300)
      (loop for width in widths
            do (set-test-entry-size entry width 300)
               (clim3-framebuffer:update-entry entry)
               (loop with vpos = 0
                     for row in cells
                     for row-zone in row-zones
                     for height = (loop for cell in row
                                        maximize (puddle-height cell (clim3:width cell)))
                     do (holds (equal (list 0 vpos width height)
                                      (list (clim3:hpos row-zone) (clim3:vpos row-zone)
                                            (clim3:width row-zone)
                                            (clim3:height row-zone))))
                        (incf vpos height)
                     finally (holds (= vpos (clim3:height table))))))))

;;; What gets the focus is scrolled into view, unless it is clicked.

(define-generator gen-focus-view-operation () #'consp
  (frequency (3 (tuple :tab))
             (2 (tuple :back-tab))
             (2 (tuple :focus (gen-natural)))
             (2 (tuple :click (gen-integer-in 0 69)))
             (2 (tuple :scroll (gen-integer-in 0 900)))))

(defun shown-in-window-p (zone height)
  "Whether ZONE is inside a window with HEIGHT, or at its start if it is larger."
  (multiple-value-bind (root hpos vpos scale) (clim3-ext:root-zone zone)
    (declare (ignore root hpos))
    (let ((size (* scale (clim3:height zone))))
      (if (> size height)
          (= vpos 0)
          (<= 0 vpos (- height size))))))

(defproperty focus.is-scrolled-into-view
    ((factor (gen-member 1/2 1 3))
     (heights (list (gen-integer-in 4 40) :min-length 1 :max-length 12))
     (operations (list (gen-focus-view-operation) :max-length 8)))
    (:suite :clim3.properties.focus)
  (let* ((*zone-log* '())
         (fields (loop repeat (length heights)
                       collect (build-field '(:field nil (:empty)))))
         (scroll (clim3:scroll
                  (clim3:scaled factor
                                (clim3:vbox (loop for height in heights
                                                  for field in fields
                                                  collect (clim3:brick 30 height
                                                                       field)))))))
    (with-window (entry scroll 90 70)
      (loop for (kind argument) in operations
            for before = (clim3-ext:scroll-position scroll :vertical)
            for shown = (ecase kind
                          (:tab (neighbor (clim3:focused-zone scroll) fields))
                          (:back-tab (neighbor (clim3:focused-zone scroll)
                                               (reverse fields)))
                          (:focus (nth (mod argument (length fields)) fields))
                          ((:click :scroll) nil))
            do (ecase kind
                 (:tab (clim3-framebuffer:handle-key-press entry 9 0))
                 (:back-tab (clim3-framebuffer:handle-key-press entry 9 1))
                 (:focus (clim3:focus shown))
                 (:scroll (clim3:scroll-to scroll nil argument))
                 (:click
                  (clim3-framebuffer:handle-pointer-position entry 5 argument)
                  (clim3-framebuffer:handle-button-press entry 1 0)
                  (clim3-framebuffer:handle-button-release entry 1 0)
                  (holds (= before (clim3-ext:scroll-position scroll :vertical)))))
               (when shown
                 (classify (if (= before (clim3-ext:scroll-position scroll :vertical))
                               :already-visible
                               :moved))
                 (holds (eq shown (clim3:focused-zone scroll))))
               (clim3-framebuffer:update-entry entry)
               (when shown
                 (holds (shown-in-window-p shown 70)))))))

;;; A view that goes along with the end. The model is a list of the heights of the lines,
;;; the position of the view and its height.

(defun following-step-p (step)
  (and (consp step) (member (first step) '(:write :scroll :height :look)) t))

(define-generator gen-following-step () #'following-step-p
  (frequency
   (4 (tuple :write (gen-integer-in 0 30)))
   (3 (tuple :scroll (gen-integer-in -80 80)))
   (1 (tuple :scroll (gen-member -1000 1000)))
   (1 (tuple :height (gen-integer-in 1 90)))
   (4 (tuple :look 0))))

(defproperty scrolling.a-following-view-goes-along-with-the-end
    ((heights (list (gen-integer-in 0 30) :max-length 8))
     (limit (gen-member nil 1 4 8))
     (steps (list (gen-following-step) :max-length 14)))
    (:suite :clim3.properties.scrolling)
  "Output moves a view that is at the end to the new end, and what is in any other view
stays where it is, also when lines above it are deleted."
  (let* ((transcript (clim3:transcript :limit limit))
         (stream (clim3:make-text-output-stream transcript))
         (view (clim3:following-vscroll transcript))
         (lines '())
         (position 0)
         (view-height 50)
         (follow-p t))
    (labels ((end ()
               (max 0 (- (reduce #'+ lines) view-height)))
             (write-line-of (height)
               (clim3:with-output-as-zone (stream (clim3:vbrick height) :block t))
               (setf lines (append lines (list height)))
               (when (and limit (> (length lines) limit))
                 (let ((deleted (pop lines)))
                   (unless follow-p
                     (decf position (min deleted position))))))
             (look (entry)
               (clim3-framebuffer:update-entry entry)
               (setf position (if follow-p (end) (min position (end))))
               (classify (cond ((zerop (end)) :everything-fits)
                               (follow-p :at-the-end)
                               (t :further-up)))
               (holds (= position (clim3-ext:scroll-position view :vertical)))
               (setf follow-p (= position (end)))))
      (mapc #'write-line-of heights)
      (with-window (entry view 100 view-height)
        (look entry)
        (loop for (kind argument) in steps
              do (ecase kind
                   (:write (write-line-of argument))
                   (:scroll (look entry)
                    (clim3:scroll-by view 0 argument)
                    (setf position (max 0 (min (end) (+ position argument)))
                          follow-p (= position (end))))
                   (:height (look entry)
                    (setf view-height argument)
                    (set-test-entry-size entry 100 view-height)
                    (look entry))
                   (:look (look entry))))
        (look entry)))))
