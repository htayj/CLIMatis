(cl:in-package #:clim3-properties)

;;; Zones that can have the focus, nested at random, in two windows of one port.
;;;
;;; Descriptors: (:field accepts-p zone), (:slot zone), (:hbox zones), (:empty).

(defclass field-zone (clim3:wrap clim3:focusable)
  ((accepts-p :initarg :accepts-p :reader field-accepts-p)))

(defmethod clim3:focus-gained progn ((zone field-zone))
  (push (list :gained zone) *zone-log*)
  (maybe-exit))

(defmethod clim3:focus-lost progn ((zone field-zone))
  (push (list :lost zone) *zone-log*)
  (maybe-exit))

(defmethod clim3:handle-event ((zone field-zone) (event clim3:key-press-event))
  (push (list :key zone) *zone-log*)
  (field-accepts-p zone))

(defun field-descriptor-p (descriptor)
  (and (consp descriptor)
       (destructuring-bind (kind &optional a b) descriptor
         (ecase kind
           (:empty t)
           (:field (and (typep a 'boolean) (field-descriptor-p b)))
           (:slot (field-descriptor-p a))
           (:hbox (every #'field-descriptor-p a))))
       t))

(define-generator gen-field (&optional (depth 4)) #'field-descriptor-p
  (if (zerop depth)
      (generator (tuple :empty))
      (flet ((child () (generator (chain () (gen-field (1- depth))))))
        (generator
         (frequency (1 (tuple :empty))
                    (5 (tuple :field (gen-boolean) (child)))
                    (2 (tuple :slot (child)))
                    (3 (tuple :hbox (list (child) :max-length 3))))))))

(defun build-field (descriptor)
  (destructuring-bind (kind &optional a b) descriptor
    (ecase kind
      (:empty (clim3:sponge))
      (:field (make-instance 'field-zone :accepts-p a :children (build-field b)))
      (:slot (clim3:wrap (build-field a)))
      (:hbox (clim3:hbox (mapcar #'build-field a))))))

(defun zones-in-order (root)
  "The zones of a hierarchy, each one before those that it contains."
  (let ((zones '()))
    (labels ((walk (zone)
               (push zone zones)
               (when (typep zone 'clim3-ext:compound-mixin)
                 (clim3-ext:map-over-children #'walk zone))))
      (walk root))
    (reverse zones)))

(defun fields-in-order (root)
  (remove-if-not (lambda (zone) (typep zone 'field-zone)) (zones-in-order root)))

(defun chain-to-root (zone)
  (loop for parent = zone then (clim3-ext:parent parent)
        while (clim3:zone-p parent) collect parent))

(defun focus-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:focus :next :previous :key :tab :back-tab :clear :set :click :none))
       t))

(define-generator gen-focus-operation () #'focus-operation-p
  (frequency (4 (tuple :focus (gen-natural)))
             (1 (tuple :next))
             (1 (tuple :previous))
             (3 (tuple :key))
             (2 (tuple :tab))
             (1 (tuple :back-tab))
             (2 (tuple :clear (gen-natural)))
             (2 (tuple :set (gen-natural) (gen-field 2)))
             (2 (tuple :click (gen-integer-in 0 59)))
             (1 (tuple :none))))

(defun logged (kind)
  (loop for (key zone) in (reverse *zone-log*)
        when (eq key kind) collect zone))

(defun has-focus-according-to-log ()
  (let ((focused '()))
    (loop for (kind zone) in (reverse *zone-log*)
          do (case kind
               (:gained (holds (null focused)) (push zone focused))
               (:lost (holds (equal focused (list zone))) (pop focused))))
    (first focused)))

(defun neighbor (zone zones)
  "The zone after ZONE in ZONES, which start again after the last one."
  (let ((position (position zone zones)))
    (cond ((null zones) nil)
          ((null position) (first zones))
          (t (nth (mod (1+ position) (length zones)) zones)))))

(defun apply-focus-operation (root entry operation focused)
  "Apply OPERATION and return the zone that must have the focus afterwards."
  (let ((fields (fields-in-order root))
        (wraps (remove-if-not (lambda (zone) (typep zone 'clim3:wrap))
                              (zones-in-order root))))
    (flet ((after-key (code modifiers successor)
             (let* ((chain (if focused (chain-to-root focused) (list root)))
                    (asked (remove-if-not (lambda (zone) (typep zone 'field-zone))
                                          chain))
                    (acceptor (find-if #'field-accepts-p asked))
                    (before (length (logged :key))))
               (clim3-framebuffer:handle-key-press entry code modifiers)
               (holds (equal (nthcdr before (logged :key))
                             (if acceptor
                                 (append (ldiff asked (member acceptor asked))
                                         (list acceptor))
                                 asked)))
               (classify (if acceptor :key-accepted :key-declined))
               (if (and successor (not acceptor))
                   successor
                   focused)))
           (after-surgery (index child)
             (let ((chain (and focused (chain-to-root focused))))
               (setf (clim3:children (nth (mod index (length wraps)) wraps)) child)
               (let ((heir (find-if (lambda (zone)
                                      (and (typep zone 'field-zone)
                                           (eq (first (last (chain-to-root zone))) root)))
                                    chain)))
                 (unless (eq heir focused)
                   (classify (if heir :inherited :no-heir)))
                 heir))))
      (destructuring-bind (kind &optional a b) operation
        (ecase kind
          (:focus
           (cond ((null fields) focused)
                 (t (let ((zone (nth (mod a (length fields)) fields)))
                      (holds (clim3:focus zone))
                      zone))))
          (:none (setf (clim3:focused-zone root) nil) nil)
          (:next (let ((expected (neighbor focused fields)))
                   (holds (eq (clim3:focus-next root) expected))
                   expected))
          (:previous (let ((expected (neighbor focused (reverse fields))))
                       (holds (eq (clim3:focus-previous root) expected))
                       expected))
          (:key (after-key (char-code #\a) 0 nil))
          (:tab (after-key 9 0 (neighbor focused fields)))
          (:back-tab (after-key 9 1 (neighbor focused (reverse fields))))
          (:clear (after-surgery a nil))
          (:set (after-surgery a (build-field b)))
          (:click
           (clim3-framebuffer:handle-pointer-position entry a 5)
           (let ((target '()))
             (clim3-ext:map-over-zones-at-position
              (lambda (zone hpos vpos)
                (declare (ignore hpos vpos))
                (when (typep zone 'field-zone) (setf target zone)))
              root a 5)
             (clim3-framebuffer:handle-button-press entry 1 0)
             (clim3-framebuffer:handle-button-release entry 1 0)
             (or target focused))))))))

(defproperty focus.stays-in-the-window
    ((descriptors (tuple (gen-field) (gen-field)))
     (operations (list (tuple (gen-boolean) (gen-focus-operation)))))
    (:suite :clim3.properties.focus)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (windows (loop for descriptor in descriptors
                        collect (let ((root (clim3:wrap (build-field descriptor))))
                                  (clim3:connect root port)
                                  (let ((entry (clim3-framebuffer:find-zone-entry
                                                port root)))
                                    (set-test-entry-size entry 60 60)
                                    (clim3-framebuffer:update-entry entry)
                                    (list root entry nil '()))))))
    (loop for (second-p operation) in operations
          for window = (if second-p (second windows) (first windows))
          for other = (if second-p (first windows) (second windows))
          do (destructuring-bind (root entry focused *zone-log*) window
               (let ((expected (apply-focus-operation root entry operation focused)))
                 (clim3-framebuffer:update-entry entry)
                 (holds (eq (clim3:focused-zone root) expected))
                 (holds (eq (has-focus-according-to-log) expected))
                 (setf (third window) expected
                       (fourth window) *zone-log*)))
             (holds (eq (clim3:focused-zone (first other)) (third other))))
    (loop for (root nil nil *zone-log*) in windows
          do (clim3:disconnect root port)
             (holds (null (clim3:focused-zone root)))
             (holds (null (has-focus-according-to-log))))))

(defproperty focus.survives-exits
    ((descriptor (gen-field))
     (operations (list (tuple (gen-integer-in 0 3) (gen-natural) (gen-boolean)))))
    (:suite :clim3.properties.focus)
  (let ((*zone-log* '()))
    (with-connected-zone (root port entry '(:empty) 60 60)
      (setf (clim3:children root) (build-field descriptor))
      (loop for (calls index remove-p) in operations
            for fields = (fields-in-order root)
            while fields
            do (let ((zone (nth (mod index (length fields)) fields)))
                 (let ((*calls-until-exit* calls))
                   (catch 'exit (clim3:focus zone)))
                 (when remove-p
                   (setf (clim3:children zone) nil)
                   (clim3-framebuffer:update-entry entry))
                 (holds (eq (has-focus-according-to-log) (clim3:focused-zone root))))))))

;;; A text knows the press that it is from, and what the backend knows about that
;;; key. Here the number of a press is its physical key.

(defclass writing-zone (clim3:wrap clim3:focusable)
  ((accepts-p :initarg :accepts-p :reader writing-accepts-p)))

(defmethod clim3:accepts-text-p ((zone writing-zone))
  t)

(defun key-event-facts (event)
  (list (clim3:event-keystroke event) (clim3:event-repeat-p event)
        (clim3-ext:event-physical-key event) (clim3-ext:event-base-key event)
        (clim3-ext:event-shifted-key event) (clim3-ext:event-held-modifiers event)))

(defmethod clim3:handle-event ((zone writing-zone) (event clim3:key-event))
  (push (cons (if (typep event 'clim3:key-press-event) :press :release)
              (key-event-facts event))
        *zone-log*)
  t)

(defmethod clim3:handle-event ((zone writing-zone) (event clim3:text-input-event))
  (when (writing-accepts-p zone)
    (let ((press (clim3-ext:event-key-press event)))
      (push (list :text (clim3:event-text event) (clim3:event-repeat-p event)
                  (and press (key-event-facts press)))
            *zone-log*)
      t)))

(defun writing-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:press :text :release :composition :focus-out))
       t))

(define-generator gen-writing-operation () #'writing-operation-p
  (frequency (5 (tuple :press (gen-member #\a #\b #\A) (gen-boolean) (gen-boolean)
                       (gen-boolean)))
             (5 (tuple :text (gen-member "a" "b" "A" "ab" "x")))
             (1 (tuple :release))
             (1 (tuple :composition))
             (1 (tuple :focus-out))))

(defproperty focus.a-text-knows-its-press
    ((accepts-p (gen-boolean))
     (operations (list (gen-writing-operation) :max-length 12)))
    (:suite :clim3.properties.focus)
  (let ((zone (make-instance 'writing-zone :accepts-p accepts-p
                                           :children (clim3:sponge)))
        (pending nil)
        (latest nil)
        (expected '()))
    (with-window (entry zone 60 60)
      (clim3:focus zone)
      (setf *zone-log* '())
      (loop for (kind argument follows-p repeat-p inverted-p) in operations
            for number from 4
            for held = (if inverted-p '(:caps-lock) '(:num-lock))
            for data = (list :physical-key number :base-key #\b :shifted-key #\B
                             :held-modifiers held)
            do (flet ((facts (char repeat-p number held)
                        (list* (list char) repeat-p
                               (if number
                                   (list number #\b #\B held)
                                   '(nil nil nil nil)))))
                 (ecase kind
                   (:press
                    (clim3-framebuffer:handle-key-press
                     entry (char-code argument) 0
                     :repeat-p repeat-p :text-follows-p follows-p :key-data data)
                    (let ((facts (facts argument repeat-p number held)))
                      (setf pending (if follows-p facts nil))
                      (unless follows-p
                        (push (cons :press facts) expected))))
                   (:text
                    (clim3-framebuffer:handle-text-input entry argument)
                    (destructuring-bind (&optional keystroke pressed-again-p number base
                                           shifted held
                                         &aux (repeat-p
                                               (or pressed-again-p
                                                   (and (second pending)
                                                        (= (length argument) 1)
                                                        (equal (list argument (caar pending))
                                                               latest)))))
                        (if (and pending
                                 (if (member :caps-lock (sixth pending))
                                     (string-equal argument (string (caar pending)))
                                     (string= argument (string (caar pending)))))
                            pending
                            '())
                      (declare (ignore base shifted))
                      (if accepts-p
                          (push (list :text argument repeat-p
                                      (and keystroke pending))
                                expected)
                          (loop for char across argument
                                do (push (cons :press (facts char repeat-p number held))
                                         expected))))
                    (setf latest (and pending (list argument (caar pending)))
                          pending nil))
                   (:release
                    (clim3-framebuffer:handle-key-release
                     entry (char-code #\a) 0 :key-data data)
                    (push (cons :release (facts #\a nil number held)) expected)
                    (setf pending nil))
                   (:composition
                    (clim3-framebuffer:handle-composition entry "" nil)
                    (setf pending nil))
                   (:focus-out
                    (clim3-framebuffer:handle-focus-out entry)
                    (setf pending nil
                          latest nil)))))
      (holds (equal (reverse *zone-log*) (reverse expected))
             "~S instead of ~S." (reverse *zone-log*) (reverse expected)))))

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
