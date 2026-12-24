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

(defun zone-origin (zone)
  "The position of ZONE in its window."
  (let ((hpos 0) (vpos 0))
    (loop for parent = (clim3-ext:parent zone)
          while (clim3:zone-p parent)
          do (incf hpos (clim3:hpos zone))
             (incf vpos (clim3:vpos zone))
             (setf zone parent))
    (values hpos vpos)))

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
          (position nil))
      (dolist (operation operations)
        (setf *zone-log* '())
        (let ((class (ecase (first operation)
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
                 (presses (count :button-press *zone-log* :key #'first)))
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
                      (cond (acceptor 0)
                            ((eq (first operation) :move) 0)
                            ((eq (first operation) :press) 1)
                            (t (+ (abs (second operation))
                                  (abs (third operation)))))))))
        (when (eq (first operation) :press)
          (clim3-framebuffer:handle-button-release entry (second operation) 0))))))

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
