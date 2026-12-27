(cl:in-package #:clim3-properties)

;;; Which zone a press is for. The zone that is highlighted, the documentation of
;;; the pointer, and the zone that a press goes to are compared with a model, for
;;; random nestings of zones and random stacks of requests.
;;;
;;; Descriptors: (:gem index zone), where INDEX is one of *PRESENTED-OBJECTS*;
;;; (:action command zone); (:field zone), which accepts :SELECT; (:pan zone),
;;; which accepts :DESCRIBE; (:brick w h zone); (:corner zone), which leaves ZONE at its
;;; natural size at the upper left, so that it covers only a part; (:pile zones); (:empty).

(defvar *pressed*)

(defclass pointing-zone (highlight-recorder clim3:visit) ())

(defmethod clim3:handle-event :around
    ((zone pointing-zone) (event clim3:button-press-event))
  (let ((accepted-p (clim3-ext:accepts-press-p zone event))
        (handled-p t))
    ;; HANDLE-EVENT can transfer control, and then it has handled the event.
    (unwind-protect (setf handled-p (call-next-method))
      (when (or accepted-p handled-p)
        (push zone *pressed*)))))

(defclass pointing-gem (pointing-zone clim3:presentation) ())
(defclass pointing-action (pointing-zone clim3:action) ())
(defclass pointing-field (pointing-zone clim3:focusable) ())
(defclass pan-area (pointing-zone) ())

(defmethod clim3:action ((zone pointing-action))
  (clim3:command-name zone))

(defmethod clim3-ext:accepts-press-p ((zone pan-area) event)
  (or (clim3:event-matches-p event :describe) (call-next-method)))

(defun pointing-descriptor-p (descriptor)
  (and (consp descriptor)
       (destructuring-bind (kind &optional a b c) descriptor
         (ecase kind
           (:empty t)
           (:gem (and (typep a '(integer 0)) (pointing-descriptor-p b)))
           (:action (and (symbolp a) (pointing-descriptor-p b)))
           ((:field :pan :corner) (pointing-descriptor-p a))
           (:brick (and (integerp a) (integerp b) (pointing-descriptor-p c)))
           (:pile (every #'pointing-descriptor-p a))))
       t))

(define-generator gen-pointing (&optional (depth 6)) #'pointing-descriptor-p
  (if (zerop depth)
      (generator (tuple :empty))
      (flet ((child () (generator (chain () (gen-pointing (1- depth))))))
        (generator
         (frequency (1 (tuple :empty))
                    (8 (tuple :gem (gen-presented-object) (child)))
                    (3 (tuple :action (gen-member 'probe-none 'probe-abort) (child)))
                    (2 (tuple :field (child)))
                    (2 (tuple :pan (child)))
                    (1 (tuple :brick (gen-integer-in 20 60) (gen-integer-in 20 60)
                              (child)))
                    (2 (tuple :corner
                              (tuple :brick (gen-integer-in 20 60) (gen-integer-in 20 60)
                                     (child))))
                    (1 (tuple :pile (list (child) :max-length 2))))))))

(defun build-pointing (descriptor)
  (destructuring-bind (kind &optional a b c) descriptor
    (ecase kind
      (:empty (clim3:sponge))
      (:gem (destructuring-bind (object label) (nth a *presented-objects*)
              (make-instance 'pointing-gem :gem object :type label
                                           :children (build-pointing b))))
      (:action (make-instance 'pointing-action :command-name a
                                               :children (build-pointing b)))
      (:field (make-instance 'pointing-field :children (build-pointing a)))
      (:pan (make-instance 'pan-area :children (build-pointing a)))
      (:brick (clim3:brick a b (build-pointing c)))
      (:corner (clim3:top-left (build-pointing a)))
      (:pile (clim3:pile (mapcar #'build-pointing a))))))

;;; The model. A gesture is the name of one, and all of them are tried.

(defparameter *press-gestures* '(:select :describe :menu :edit :delete :create))

(defun model-label (zone)
  "The object and the name of its label."
  (find-if (lambda (entry)
             (and (eql (first entry) (clim3:gem zone))
                  (eq (clim3:ptype (second entry)) (clim3:presentation-label zone))))
           *presented-objects*))

(defun model-answers (zone specifications open gesture)
  "What GESTURE can do to a presentation, best first, as names of translators and
positions of requests in OPEN."
  (etypecase zone
    (pointing-gem
     (destructuring-bind (object label) (model-label zone)
       (loop for (name index) in (reference-translators
                                  specifications object label open gesture)
             collect (list name (position index open :key #'first)))))
    (pointing-action
     ;; None of the generated translators is from the type COMMAND.
     (let ((position (position 'clim3:command open :key #'second)))
       (if (and position (eq gesture :select)
                (eq (clim3:command-name zone) 'probe-none))
           (list (list :identity position))
           '())))))

(defun model-taken-p (zone gesture)
  (typecase zone
    (pointing-field (eq gesture :select))
    (pan-area (eq gesture :describe))))

(defun model-pointed-zone (path specifications open)
  "The zone, and the gestures that are left for it."
  (let ((candidates '()))
    ;; The candidates are in the same order as PATH, with the gestures that
    ;; remain and the best request.
    (loop for (zone . outer) on (reverse path)
          do (when (typep zone '(or pointing-gem pointing-action))
               (let* ((gestures (remove-if
                                 (lambda (gesture)
                                   (some (lambda (inner) (model-taken-p inner gesture))
                                         outer))
                                 *press-gestures*))
                      (requests (loop for gesture in gestures
                                      append (mapcar #'second
                                                     (model-answers
                                                      zone specifications open
                                                      gesture)))))
                 (push (list zone gestures (and requests (reduce #'min requests)))
                       candidates))))
    (flet ((button-p (candidate)
             (and (typep (first candidate) 'pointing-action)
                  (model-answers (first candidate) specifications open :select))))
      (let* ((from (member-if #'third candidates))
             (group (and from
                         (if (button-p (first from))
                             (list (first from))
                             (remove nil (ldiff from (member-if #'button-p from))
                                     :key #'third))))
             (least (and group (reduce #'min group :key #'third)))
             (best (find least group :key #'third)))
        (values (first best) (second best))))))

(defun model-press (path pointed specifications open gesture)
  "The zone that is told about the press, and the translator."
  (loop for zone in path
        do (cond ((model-taken-p zone gesture) (return (values zone nil)))
                 ((eq zone pointed)
                  (let ((answers (model-answers zone specifications open gesture)))
                    (when answers
                      (return (values zone (first (first answers))))))))))

(defun gesture-button (gesture)
  "The code of the button and the modifiers of a gesture, for the test port."
  (let ((event (cdr (assoc gesture (clim3-ext:press-gestures)))))
    (values (position (clim3:event-button event) '(nil :button-1 :button-2 :button-3))
            (or (loop for code in (cons 0 (loop for bit below 16 collect (ash 1 bit)))
                      when (equal (clim3-sdl:decode-button 1 code)
                                  (cons :button-1 (clim3:event-modifiers event)))
                        return code)
                (error "No modifiers make the gesture ~S." gesture)))))

(defun check-pointing (descriptor specifications requests position)
  (with-translators (specifications)
    (let* ((*highlighted* '())
           (clim3-ext:*command-table* (probe-table '(probe-none probe-one)))
           (open (open-requests requests))
           (clim3-ext:*input-context*
             (loop for (nil type) in open
                   collect (make-instance 'clim3:input-context
                                          :type (clim3:ptype type) :tag :accept))))
      (with-connected-zone (zone port entry '(:empty) 60 60)
        (setf (clim3:children zone) (build-pointing descriptor))
        (clim3-framebuffer:update-entry entry)
        (apply #'clim3-framebuffer:handle-pointer-position entry position)
        (clim3-framebuffer:update-entry entry)
        (let ((path (expected-zones zone 60 60 position)))
          (multiple-value-bind (pointed gestures)
              (model-pointed-zone path specifications open)
            (classify (typecase pointed
                        (null :none)
                        (pointing-action :button)
                        (t (if (eq pointed (find-if (lambda (zone)
                                                      (typep zone 'clim3:presentation))
                                                    path))
                               :innermost-presentation
                               :outer-presentation))))
            (holds (equal *highlighted* (and pointed (list pointed))))
            ;; The documentation names the translator that each gesture runs.
            (let ((documentation (clim3:pointer-documentation))
                  (expected
                    (and pointed
                         (loop for gesture in gestures
                               for (name) = (first (model-answers
                                                    pointed specifications open gesture))
                               when name collect (list gesture name)))))
              (loop for (gesture nil translator) in documentation
                    unless (eq gesture t)
                      do (holds (member (list gesture
                                              (clim3:translator-name translator))
                                        expected :test #'equal)))
              (loop for (gesture name) in expected
                    do (holds (or (find gesture documentation :key #'first)
                                  (find t documentation :key #'first))
                              "~S runs ~S." gesture name)))
            (dolist (gesture *press-gestures*)
              (multiple-value-bind (expected-zone translator)
                  (model-press path pointed specifications open gesture)
                (declare (ignore translator))
                (let ((*pressed* '()))
                  (multiple-value-bind (button modifiers) (gesture-button gesture)
                    (catch :accept
                      (clim3-framebuffer:handle-button-press entry button modifiers))
                    (clim3-framebuffer:handle-button-release entry button modifiers))
                  (holds (equal *pressed* (and expected-zone (list expected-zone)))
                         "The gesture is ~S." gesture)
                  ;; A presentation that is not highlighted is never told.
                  (when (typep (first *pressed*) 'clim3:presentation)
                    (holds (equal *pressed* *highlighted*))))))))))))

(defproperty pointing.highlight-documentation-and-press-agree
    ((descriptor (gen-pointing))
     (specifications (list (gen-translator) :max-length 4))
     (requests (list (gen-request) :min-length 1 :max-length 4))
     (position (tuple (gen-integer-in 0 59) (gen-integer-in 0 59))))
    (:suite :clim3.properties.pointing)
  (check-pointing descriptor specifications requests position))

;;; A class can have a method on only one of the two functions.

(defclass press-taker (clim3:wrap clim3:visit)
  ((way :initarg :way :reader way)
   (offers :initform 0 :accessor offers)))

(defmethod clim3-ext:accepts-press-p ((zone press-taker) event)
  (declare (ignore event))
  (eq (way zone) :accepts))

(defmethod clim3:handle-event ((zone press-taker) (event clim3:button-press-event))
  (incf (offers zone))
  (eq (way zone) :handles))

(defproperty pointing.either-method-makes-a-zone-take-a-press
    ((ways (list (gen-member :nothing :accepts :handles) :max-length 6)))
    (:suite :clim3.properties.pointing)
  (let ((zones (loop for way in ways
                     collect (make-instance 'press-taker :way way))))
    ;; The first one is the innermost one.
    (loop for (inner outer) on zones
          while outer do (setf (clim3:children outer) inner))
    (with-connected-zone (zone port entry '(:empty) 60 60)
      (when zones
        (setf (clim3:children (first zones)) (clim3:sponge)
              (clim3:children zone) (first (last zones))))
      (clim3-framebuffer:update-entry entry)
      (clim3-framebuffer:handle-pointer-position entry 5 5)
      (clim3-framebuffer:handle-button-press entry 1 0)
      (let ((taker (find :nothing zones :key #'way :test-not #'eq)))
        (holds (eq (clim3:captured-zone port) taker))
        (loop with offered-p = t
              for zone in zones
              do (holds (= (offers zone) (if offered-p 1 0)))
                 (when (eq zone taker) (setf offered-p nil))))
      (clim3-framebuffer:handle-button-release entry 1 0))))

;;; What passes through a presentation.

(defclass bubble-area (pan-area)
  ((events :initform '() :accessor bubble-events)))

(defmethod clim3:handle-event ((zone bubble-area) event)
  (push (type-of event) (bubble-events zone))
  t)

(defmacro with-bubbles ((outer entry &rest inner) &body body)
  "OUTER contains a presentation of 5, which contains INNER. An integer is asked for."
  `(let* ((*highlighted* '())
          (*pressed* '())
          (clim3-ext:*input-context* (nested-contexts 'integer))
          (,outer (make-instance 'bubble-area
                   :children (make-instance 'pointing-gem :gem 5 :type 'integer
                                                          :children ,@inner))))
     (with-connected-zone (zone port ,entry '(:empty) 60 60)
       (setf (clim3:children zone) ,outer)
       (clim3-framebuffer:update-entry ,entry)
       (clim3-framebuffer:handle-pointer-position ,entry 5 5)
       (setf (bubble-events ,outer) '())
       ,@body)))

;;; The middle button does nothing to the presentation, so the area gets it.
(5am:test (pointing.press-reaches-the-area-around :suite :clim3.properties.pointing)
  (with-bubbles (outer entry (clim3:sponge))
    (5am:is (= 1 (length *highlighted*)))
    (clim3-framebuffer:handle-button-press entry 2 0)
    (5am:is (equal '(clim3:button-press-event) (bubble-events outer)))
    (clim3-framebuffer:handle-button-release entry 2 0)
    (5am:is (eql 5 (catch :accept
                     (clim3-framebuffer:handle-button-press entry 1 0)
                     nil)))))

(5am:test (pointing.wheel-reaches-the-area-around :suite :clim3.properties.pointing)
  (with-bubbles (outer entry (clim3:sponge))
    (clim3-framebuffer:handle-scroll entry 0 1 0)
    (5am:is (equal '(clim3:scroll-event) (bubble-events outer)))))

(5am:test (pointing.key-reaches-the-area-around :suite :clim3.properties.pointing)
  (let ((field (make-instance 'pointing-field :children (clim3:sponge))))
    (with-bubbles (outer entry field)
      (5am:is (clim3:focus field))
      (clim3-framebuffer:handle-key-press entry (char-code #\a) 0)
      (5am:is (equal '(clim3:key-press-event) (bubble-events outer))))))

;;; Zones that overlap. The one with the smallest depth is on top, and the one that
;;; the client gave first if several have it.

(defclass stacked-zone (clim3:opaque clim3:visit) ())

(defun make-stack (kind depths)
  "A pile or a bulletin board, and the bricks in it."
  (let ((bricks (loop for depth in depths
                      for index from 0
                      for color = (clim3:make-color (/ (1+ index) 16.0) 0.5 0.5)
                      for brick = (clim3:brick 20 20 (make-instance 'stacked-zone
                                                       :color color))
                      do (setf (clim3:depth brick) depth
                               (clim3:hpos brick) (* 4 index))
                      collect brick)))
    (values (ecase kind
              (:pile (clim3:pile bricks))
              (:bboard (clim3:bboard bricks)))
            bricks)))

(defun brick-that-is-hit (root bricks hpos vpos)
  (let ((found nil))
    (clim3-ext:map-over-zones-at-position
     (lambda (zone hpos vpos)
       (declare (ignore hpos vpos))
       (when (member zone bricks :key #'clim3:children)
         (setf found (clim3-ext:parent zone))))
     root hpos vpos)
    found))

(defun brick-that-is-seen (bricks pixel)
  (find pixel bricks
        :key (lambda (brick) (reference-pixel (clim3:color (clim3:children brick))))))

(defun brick-on-top (bricks hpos)
  "The first of the bricks with the smallest depth at HPOS."
  (let ((there (remove-if-not (lambda (brick)
                                (< -1 (- hpos (clim3:hpos brick)) (clim3:width brick)))
                              bricks)))
    (find (loop for brick in there minimize (clim3:depth brick)) there
          :key #'clim3:depth)))

(defproperty pointing.what-is-on-top-is-hit
    ((kind (gen-member :pile :bboard))
     (depths (list (gen-integer-in 0 2) :min-length 1 :max-length 12))
     (changes (list (tuple (gen-member :depth :first) (gen-natural) (gen-integer-in 0 2))
                    :max-length 4)))
    (:suite :clim3.properties.pointing)
  (multiple-value-bind (stack bricks) (make-stack kind depths)
    (with-window (entry stack 64 20)
      (flet ((check ()
               (clim3-framebuffer:update-entry entry)
               (loop for hpos from 1 below 64 by 4
                     for top = (brick-on-top bricks hpos)
                     do (holds (eq top (brick-that-is-hit stack bricks hpos 10)))
                        (holds (eq top (brick-that-is-seen
                                        bricks (aref (shown-pixels entry) 10 hpos)))))))
        (classify (if (= (length depths) (length (remove-duplicates depths)))
                      :different-depths
                      :equal-depths))
        (check)
        (loop for (change number depth) in changes
              for brick = (nth (mod number (length bricks)) bricks)
              do (ecase change
                   (:depth (setf (clim3:depth brick) depth))
                   (:first (setf bricks (cons brick (remove brick bricks))
                                 (clim3:children stack) bricks)))
                 (check))))))
