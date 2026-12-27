(cl:in-package #:clim3-properties)

;;; Pointer operations are (:move hpos vpos) and (:leave).

(defun pointer-operation-p (operation)
  (or (equal operation '(:leave))
      (and (consp operation) (eq (first operation) :move)
           (integerp (second operation)) (integerp (third operation))
           (null (cdddr operation)))))

(define-generator gen-pointer-operation () #'pointer-operation-p
  (frequency (1 (tuple :leave))
             (8 (tuple :move (gen-integer-in -5 85) (gen-integer-in -5 85)))))

(defun apply-pointer-operation (entry operation)
  "Tell ENTRY about the pointer and return its new position or NIL."
  (ecase (first operation)
    (:move
     (clim3-framebuffer:handle-pointer-position
      entry (second operation) (third operation))
     (rest operation))
    (:leave
     (clim3-framebuffer:handle-pointer-leave entry)
     nil)))

(defun expected-zones (zone width height position)
  (and position
       (reference-visited zone width height (first position) (second position))))

(defun motion-zones (zone)
  (let ((zones '()))
    (labels ((walk (zone)
               (when (typep zone 'motion-probe-zone)
                 (push zone zones))
               (when (typep zone 'clim3-ext:compound-mixin)
                 (clim3-ext:map-over-children #'walk zone))))
      (walk zone))
    zones))

(defproperty pointer.enter-and-leave-follow-the-pointer
    ((descriptor (gen-zone))
     (width (gen-window-size))
     (height (gen-window-size))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor width height)
    (dolist (operation operations)
      (let ((position (apply-pointer-operation entry operation)))
        (clim3-framebuffer:update-entry entry)
        (let ((expected (expected-zones zone width height position)))
          (classify (case (length expected)
                      (0 :outside) (1 :inside-one-zone) (t :inside-nested-zones)))
          (holds (same-zones-p (entered-zones *zone-log*) expected)))))))

(defproperty pointer.nested-zones-are-told-in-order
    ((descriptor (gen-zone))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (let ((before '()))
      (dolist (operation operations)
        (setf *zone-log* '())
        (let* ((position (apply-pointer-operation entry operation))
               (after (expected-zones zone 80 80 position))
               (calls (loop for (kind nil zone) in (reverse *zone-log*)
                            when (member kind '(:enter :leave))
                              collect (list kind zone))))
          (holds (equal calls
                        (append (loop for zone in before
                                      unless (member zone after)
                                        collect (list :leave zone))
                                (loop for zone in (reverse after)
                                      unless (member zone before)
                                        collect (list :enter zone)))))
          (setf before after))))))

(defproperty pointer.each-entered-zone-is-left-once
    ((descriptor (gen-zone))
     (operations (list (tuple (gen-integer-in 0 4) (gen-pointer-operation)))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (let ((position nil))
      (loop for (calls operation) in operations
            do (setf position (if (eq (first operation) :move) (rest operation) nil))
               (let ((*calls-until-exit* calls))
                 (when (eq (catch 'exit
                             (apply-pointer-operation entry operation)
                             nil)
                           :exit)
                   (classify :exit)))
               (clim3-framebuffer:update-entry entry)
               (holds (same-zones-p (entered-zones *zone-log*)
                                    (expected-zones zone 80 80 position))))
      (let ((*calls-until-exit* 0))
        (catch 'exit (clim3:disconnect zone port)))
      (holds (null (entered-zones *zone-log*))))))

(defun logged-events (log)
  "The zones that were offered an event according to LOG, oldest first, each with
the event and its position in the zone."
  (loop for (kind nil . rest) in (reverse log)
        when (eq kind :event) collect rest))

(defun event-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:move :wheel :press))
       t))

(define-generator gen-event-operation () #'event-operation-p
  (frequency (3 (tuple :move (gen-integer-in 0 80) (gen-integer-in 0 80)))
             (2 (tuple :wheel (gen-integer-in -3 3) (gen-integer-in -3 3)))
             (2 (tuple :press (gen-member 1 2 3 8)))))

(defproperty pointer.events-go-to-the-innermost-acceptor
    ((descriptor (gen-zone))
     (operations (list (gen-event-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (let ((clim3:*button-handler* (make-instance 'recording-button-handler))
          (position nil)
          (scrolls (zones-in 'clim3-ext:scroll-mixin zone)))
      (dolist (operation operations)
        (setf *zone-log* '())
        (let ((scroll-positions (mapcar #'view-position scrolls))
              (class (ecase (first operation)
                       (:move 'clim3:motion-event)
                       (:wheel 'clim3:scroll-event)
                       (:press 'clim3:button-press-event)))
              (previous position))
          (destructuring-bind (kind a &optional b) operation
            (ecase kind
              (:move (setf position (list a b))
               (clim3-framebuffer:handle-pointer-position entry a b))
              (:wheel (clim3-framebuffer:handle-scroll entry a b 0))
              (:press (clim3-framebuffer:handle-button-press entry a 0))))
          (let* ((path (remove-if-not (lambda (zone) (typep zone 'area-zone))
                                      (expected-zones zone 80 80 position)))
                 (offered (remove-if-not (lambda (event) (typep event class))
                                         (logged-events *zone-log*) :key #'second))
                 (event (second (first offered)))
                 (acceptor (and event
                                (find-if (lambda (zone) (accepts-event-p zone event))
                                         path)))
                 (presses (count :button-press *zone-log* :key #'first))
                 (scrolled-p (and (eq class 'clim3:scroll-event)
                                  (not (equal scroll-positions
                                              (mapcar #'view-position scrolls))))))
            (unless (and (eq class 'clim3:motion-event) (equal previous position))
              (holds (equal (mapcar #'first offered)
                            (if acceptor
                                (append (ldiff path (member acceptor path))
                                        (list acceptor))
                                path))))
            (when offered
              (classify (list class (if acceptor :accepted :declined)))
              (holds (every (lambda (offer) (eq (second offer) event)) offered))
              (holds (eq (clim3:event-window event) zone))
              (holds (equal (list (clim3:event-hpos event) (clim3:event-vpos event))
                            position))
              (loop for (zone nil zone-position) in offered
                    do (holds (equal (multiple-value-list (zone-origin zone))
                                     (mapcar #'- position zone-position)))))
            (holds (= presses
                      (cond ((or acceptor scrolled-p) 0)
                            ((eq (first operation) :move) 0)
                            ((eq (first operation) :press) 1)
                            (t (+ (abs (second operation))
                                  (abs (third operation)))))))))
        (when (eq (first operation) :press)
          (clim3-framebuffer:handle-button-release entry (second operation) 0))))))

;;; Capture. An operation is paired with the number of calls of client code after
;;; which one of them transfers control; a large number means that none does.

(defun capture-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:move :leave :wheel :press :release :clear :focus-out :give-up))
       t))

(define-generator gen-capture-operation () #'capture-operation-p
  (frequency (5 (tuple :move (gen-integer-in 0 80) (gen-integer-in 0 80)))
             (1 (tuple :leave))
             (1 (tuple :wheel (gen-integer-in -3 3) (gen-integer-in -3 3)))
             (5 (tuple :press (gen-integer-in 1 3)))
             (5 (tuple :release (gen-integer-in 1 3)))
             (1 (tuple :clear (gen-natural)))
             (1 (tuple :focus-out))
             (1 (tuple :give-up))))

(defun apply-capture-operation (port entry operation)
  (destructuring-bind (kind &optional a b) operation
    (ecase kind
      (:move (clim3-framebuffer:handle-pointer-position entry a b))
      (:leave (clim3-framebuffer:handle-pointer-leave entry))
      (:wheel (clim3-framebuffer:handle-scroll entry a b 0))
      (:press (clim3-framebuffer:handle-button-press entry a 0))
      (:release (clim3-framebuffer:handle-button-release entry a 0))
      (:clear (setf (clim3:children (aref *zone-slots* (mod a (length *zone-slots*))))
                    nil))
      (:focus-out (clim3-framebuffer:handle-focus-out entry))
      (:give-up (clim3:release-capture port)))))

(defun follow-captures (log captured)
  "The zone that has the pointer after the calls in LOG, newest first, if CAPTURED
had it before. Signal an error if an event goes elsewhere meanwhile."
  (loop for ((kind nil zone event) . later) on (reverse log)
        do (when (eq kind :event)
             (typecase event
               (clim3:capture-lost-event
                (unless (eq zone captured)
                  (error "~S lost the pointer that ~S had." zone captured))
                (setf captured nil))
               (clim3:pointer-event
                (when (and captured (not (eq zone captured)))
                  (error "~S got an event while ~S had the pointer." zone captured))
                (when (and (typep event 'clim3:button-release-event) (null captured))
                  (error "~S got a release without a press." zone))
                (when (and (typep event 'clim3:button-press-event)
                           (or (accepts-event-p zone event)
                               (equal (first later) '(:exit))))
                  (setf captured zone))))))
  captured)

(defproperty pointer.a-press-is-followed-by-one-end
    ((descriptor (gen-zone))
     (operations (list (tuple (gen-member 1000 1000 0 1 2 3)
                              (gen-capture-operation)))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (let ((captured nil)
          (down '())
          (position nil))
      (loop
        for (calls operation) in operations
        for (kind argument) = operation
        do (setf *zone-log* (remove-if-not (lambda (kind) (member kind '(:enter :leave)))
                                           *zone-log* :key #'first))
           (case kind
             (:move (setf position (rest operation)))
             (:leave (setf position nil))
             (:press (pushnew argument down))
             (:release (setf down (remove argument down)))
             (:focus-out (setf down '())))
           (let ((*calls-until-exit* calls))
             (catch 'exit (apply-capture-operation port entry operation)))
           (clim3-framebuffer:update-entry entry)
           (let ((before captured)
                 (events (remove-if-not (lambda (kind) (member kind '(:event :exit)))
                                        *zone-log* :key #'first)))
             (setf captured (follow-captures events before))
             (when (and before (eq kind :release))
               (classify :release)
               ;; The zone is told about the release, and then about the end.
               (holds (typep (fourth (find :event (reverse events) :key #'first))
                             'clim3:button-release-event)))
             (when (or (null down) (eq kind :give-up)
                       (and before (not (eq (clim3-ext:root-zone before) zone))))
               (holds (null captured)))
             (when (and before (null captured))
               (classify (list :end kind)))
             (when (and before down (not (member kind '(:give-up :focus-out)))
                        (eq (clim3-ext:root-zone before) zone))
               (holds (eq captured before)))
             (holds (eq captured (clim3:captured-zone port))))
           (holds (same-zones-p (entered-zones *zone-log*)
                                (reference-during-capture
                                 (expected-zones zone 80 80 position) captured))))
      (setf *zone-log* '())
      (let ((*calls-until-exit* 0))
        (catch 'exit (clim3:disconnect zone port)))
      (holds (null (follow-captures *zone-log* captured)))
      (holds (null (clim3:captured-zone port))))))

;;; A table answers with its rows, and a row answers with the cells of the table
;;; that are in it.

(defclass table-zone (clim3:bboard) ())

(defclass row-zone (probe-zone)
  ((cells :initarg :cells :reader row-cells)))

(defmethod clim3-ext:map-over-children-at-position
    (function (zone table-zone) hpos vpos)
  (let ((row (find-if (lambda (row)
                        (and (typep row 'row-zone)
                             (< -1 hpos (clim3:width row))
                             (< -1 (- vpos (clim3:vpos row)) (clim3:height row))))
                      (clim3:children zone))))
    (when row
      (funcall function row hpos (- vpos (clim3:vpos row))))))

(defmethod clim3-ext:map-over-children-at-position (function (zone row-zone) hpos vpos)
  (let ((cell (find-if (lambda (cell)
                         (< -1 (- hpos (clim3:hpos cell)) (clim3:width cell)))
                       (row-cells zone))))
    (when cell
      (funcall function cell (- hpos (clim3:hpos cell)) vpos))))

(defun make-table-zone (rows columns)
  (flet ((place (class hpos vpos width height &rest initargs)
           (let ((zone (apply #'make-instance class
                              :hsprawl (clim3-sprawl:sprawl width width width)
                              :vsprawl (clim3-sprawl:sprawl height height height)
                              initargs)))
             (setf (clim3:hpos zone) hpos (clim3:vpos zone) vpos)
             zone)))
    (make-instance
     'table-zone
     :children
     (loop for row below rows
           append (let ((cells (loop for column below columns
                                     collect (place 'probe-zone
                                                    (* 10 column) (* 10 row) 10 10
                                                    :id (list row column)))))
                    (cons (place 'row-zone 0 (* 10 row) (* 10 columns) 10
                                 :id row :cells cells)
                          cells))))))

(defproperty pointer.a-zone-can-answer-for-its-children
    ((rows (gen-integer-in 1 5))
     (columns (gen-integer-in 1 5))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry '(:empty) 80 80)
    (setf (clim3:children zone) (make-table-zone rows columns))
    (clim3-framebuffer:update-entry entry)
    (dolist (operation operations)
      (setf *zone-log* (remove :event *zone-log* :key #'first))
      (let* ((position (apply-pointer-operation entry operation))
             (row (and position (floor (second position) 10)))
             (column (and position (floor (first position) 10))))
        (holds (null (set-exclusive-or
                      (mapcar #'probe-id (entered-zones *zone-log*))
                      (if (and position (< -1 row rows) (< -1 column columns))
                          (list row (list row column))
                          '())
                      :test #'equal)))))))

(defproperty pointer.disconnecting-leaves-the-zone
    ((descriptor (gen-zone))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (dolist (operation operations)
      (apply-pointer-operation entry operation))
    (clim3:disconnect zone port)
    (holds (null (entered-zones *zone-log*)))
    (holds (null (clim3-ext:parent zone)))
    (holds (null (clim3-framebuffer:zone-entries port)))))

(defproperty pointer.motion-is-reported-in-zone-coordinates
    ((descriptor (gen-zone))
     (operations (list (gen-pointer-operation))))
    (:suite :clim3.properties.pointer)
  (with-connected-zone (zone port entry descriptor 80 80)
    (let ((zones (motion-zones zone))
          (previous nil))
      (classify (if zones :motion-zones :no-motion-zones))
      (dolist (operation operations)
        (setf *zone-log* '())
        ;; mallet:suppress needless-let* -- the first fills the log
        (let* ((position (apply-pointer-operation entry operation))
               (reports (remove :motion *zone-log* :key #'first :test-not #'eq)))
          (cond ((or (null position) (equal position previous))
                 (holds (null reports)))
                (t
                 (holds (= (length reports) (length zones)))
                 (dolist (motion-zone zones)
                   (multiple-value-bind (hpos vpos) (zone-origin motion-zone)
                     (holds (member (list :motion (probe-id motion-zone)
                                          (- (first position) hpos)
                                          (- (second position) vpos))
                                    reports :test #'equal))))))
          (setf previous position))))))

;;; The zones below the pointer are not searched each time that somebody needs them. Here
;;; zones that are told or asked something move others, change what an INSIDE-P function
;;; returns, or move the pointer. The same must happen as with a search each time.
;;;
;;; A rule is a moment, the number of a zone, and an action: (:shift zone hpos),
;;; (:open zone), which marks nothing, or (:point hpos vpos). A zone that is only asked
;;; must not do more than the first.

(defvar *meddling* '()
  "The rules.")
(defvar *meddle* nil
  "A function that carries out an action.")
(defvar *meddling-log* '())

(defclass meddler (clim3:wrap clim3:visit)
  ((number :initarg :number :reader meddler-number)))

(defun meddle (moment zone)
  (loop for (rule-moment number action) in *meddling*
        do (when (and (eq rule-moment moment) (= number (meddler-number zone)))
             (funcall *meddle* action))))

(defun meddle-when-told (moment zone)
  (push (list moment (meddler-number zone)) *meddling-log*)
  (meddle moment zone))

(defmethod clim3:enter progn ((zone meddler)) (meddle-when-told :enter zone))
(defmethod clim3:leave progn ((zone meddler)) (meddle-when-told :leave zone))
(defmethod clim3:highlight ((zone meddler)) (meddle-when-told :highlight zone))
(defmethod clim3:unhighlight ((zone meddler)) (meddle-when-told :unhighlight zone))
(defmethod clim3:handle-event ((zone meddler) (event clim3:motion-event))
  (meddle-when-told :event zone)
  nil)
(defmethod clim3:sensitive-p ((zone meddler))
  (meddle :sensitive zone)
  t)
(defmethod clim3-ext:request-rank ((zone meddler) gestures)
  (declare (ignore gestures))
  (meddler-number zone))
(defmethod clim3:cursor ((zone meddler))
  (meddle :cursor zone)
  (if (evenp (meddler-number zone)) :hand nil))

(define-generator gen-meddling () #'consp
  (frequency (3 (tuple (gen-member :enter :leave :highlight :unhighlight :event
                                   :sensitive :cursor)
                       (gen-integer-in 0 5)
                       (tuple :shift (gen-integer-in 0 5) (gen-integer-in 0 60))))
             (2 (tuple (gen-member :enter :leave :highlight :unhighlight :event)
                       (gen-integer-in 0 5)
                       (tuple :open (gen-integer-in 0 5))))
             (1 (tuple (gen-member :enter :leave :highlight :unhighlight :event)
                       (gen-integer-in 0 5)
                       (tuple :point (gen-integer-in 0 79) (gen-integer-in 0 20))))))

(defun result-of-meddling (rules positions)
  "What the zones were told while the pointer went to POSITIONS, and what holds after each."
  (let* ((*meddling* rules)
         (*meddling-log* '())
         (open (make-array 6 :initial-element t))
         (depth 0)
         (tiles (loop for i below 6
                      collect (let ((i i))
                                (make-instance
                                 'meddler :number i :child (color-tile i 24 20)
                                 :inside-p (lambda (hpos vpos)
                                             (declare (ignore hpos vpos))
                                             (aref open i)))))))
    (loop for tile in tiles
          for i from 0
          do (setf (clim3:hpos tile) (* 11 i)))
    (call-with-marks-window
     (clim3:wrap (clim3:bboard tiles))
     (lambda (entry)
       (let ((*meddle* (lambda (action)
                         (destructuring-bind (kind a &optional b) action
                           (ecase kind
                             (:shift (setf (clim3:hpos (elt tiles a)) b))
                             (:open (setf (aref open a) (not (aref open a))))
                             (:point (when (< depth 2)
                                       (incf depth)
                                       (clim3-framebuffer:handle-pointer-position
                                        entry a b)
                                       (decf depth))))))))
         (loop for (hpos vpos) in positions
               do (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                  (push :update *meddling-log*)
                  (clim3-framebuffer:update-entry entry)
                  (push (list (mapcar #'meddler-number
                                      (clim3-framebuffer::entered-zones entry))
                              (let ((zone (clim3-framebuffer::highlighted-zone entry)))
                                (and zone (meddler-number zone)))
                              (cdr (clim3-framebuffer::shown-cursor
                                    (clim3-framebuffer:port entry))))
                        *meddling-log*))
         ;; Nobody is told anything about the end.
         (setf *meddling* '())
         (reverse *meddling-log*)))
     :width 90 :height 24)))

(defun call-searching-each-time (function)
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'clim3-framebuffer::found-path 'search-each-time
                        (lambda (original finder)
                          (declare (ignore original))
                          (clim3-framebuffer::path-at-pointer
                           (clim3-framebuffer::finder-entry finder))))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'clim3-framebuffer::found-path 'search-each-time))))

(defproperty pointer.a-path-that-is-kept-is-the-right-one
    ((rules (list (gen-meddling) :max-length 6))
     (positions (list (tuple (gen-integer-in 0 79) (gen-integer-in 0 20))
                      :min-length 1 :max-length 8)))
    (:suite :clim3.properties.pointer)
  (let ((kept (result-of-meddling rules positions))
        (searched (call-searching-each-time
                   (lambda () (result-of-meddling rules positions)))))
    (dolist (moment '(:enter :leave :highlight :unhighlight :event))
      (when (find moment (remove :update kept) :key (lambda (entry)
                                                      (if (consp entry) (first entry) nil)))
        (classify moment)))
    (holds (equal kept searched))))

;;; A layer hears of a press before anybody else, and what it does then can change which
;;; zones the pointer is in without a mark.

(defvar *open-tile* 0)
(defvar *pressed-tiles* '())

(defclass openable-tile (clim3:wrap clim3:visit)
  ((number :initarg :number :reader tile-number)))

(defmethod clim3:handle-event ((zone openable-tile) (event clim3:button-press-event))
  (push (tile-number zone) *pressed-tiles*)
  t)

(defclass previewing-floating (clim3-gadgets:transient-zone) ())

(defmethod clim3-ext:preview-event
    ((zone previewing-floating) (event clim3:button-press-event))
  (setf *open-tile* (- 1 *open-tile*))
  nil)

(defproperty pointer.a-layer-hears-of-a-press-before-the-path-is-found
    ((known-p (gen-boolean)) (tile (gen-integer-in 0 1)))
    (:suite :clim3.properties.pointer)
  (let* ((*open-tile* tile)
         (*pressed-tiles* '())
         (window (clim3:window
                  (clim3:pile
                   (loop for i below 2
                         collect (let ((i i))
                                   (make-instance
                                    'openable-tile :number i :child (color-tile i 40 40)
                                    :inside-p (lambda (hpos vpos)
                                                (declare (ignore hpos vpos))
                                                (= i *open-tile*)))))))))
    (call-with-marks-window
     window
     (lambda (entry)
       (clim3-gadgets:show-edge-zone window (clim3:brick 5 5) :bottom 'previewing-floating)
       (clim3-framebuffer:update-entry entry)
       (clim3-framebuffer:handle-pointer-position entry 20 10)
       (let ((finder (clim3-framebuffer::make-path-finder entry)))
         (when (classify known-p)
           (clim3-framebuffer::found-path finder))
         (clim3-framebuffer::offer-pointer-event
          entry (clim3-framebuffer::make-pointer-event
                 entry 'clim3:button-press-event :button :button-1 :click-count 1)
          finder)
         (holds (equal *pressed-tiles* (list (- 1 tile)))))))))
