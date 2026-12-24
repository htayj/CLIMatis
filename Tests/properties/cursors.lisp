(cl:in-package #:clim3-properties)

;;; Descriptors: (:shape cursor zone), (:brick w h zone), (:pile zones), (:empty).

(defclass cursor-zone (clim3:wrap)
  ((cursor :initarg :cursor :accessor zone-cursor)))

(defmethod clim3:cursor ((zone cursor-zone))
  (zone-cursor zone))

(defmethod clim3-ext:accepts-press-p ((zone cursor-zone) event)
  (declare (ignore event))
  t)

(defun cursor-descriptor-p (descriptor)
  (and (consp descriptor)
       (destructuring-bind (kind &optional a b c) descriptor
         (ecase kind
           (:empty t)
           (:shape (and (symbolp a) (cursor-descriptor-p b)))
           (:brick (and (integerp a) (integerp b) (cursor-descriptor-p c)))
           (:pile (every #'cursor-descriptor-p a))))
       t))

(define-generator gen-cursor-zone (&optional (depth 4)) #'cursor-descriptor-p
  (if (zerop depth)
      (generator (tuple :empty))
      (flet ((child () (generator (chain () (gen-cursor-zone (1- depth))))))
        (generator
         (frequency (1 (tuple :empty))
                    (5 (tuple :shape (gen-member nil :text :move) (child)))
                    (3 (tuple :brick (gen-integer-in 5 60) (gen-integer-in 5 60)
                              (child)))
                    (1 (tuple :pile (list (child) :max-length 3))))))))

(defun build-cursor-zone (descriptor)
  (destructuring-bind (kind &optional a b c) descriptor
    (ecase kind
      (:empty (clim3:sponge))
      (:shape (make-instance 'cursor-zone :cursor a :children (build-cursor-zone b)))
      (:brick (clim3:brick a b (build-cursor-zone c)))
      (:pile (clim3:pile (mapcar #'build-cursor-zone a))))))

(defun reference-cursor (root position captured)
  (flet ((cursor (zone) (and (typep zone 'cursor-zone) (zone-cursor zone))))
    (or (if captured
            (cursor captured)
            (let ((topmost nil))
              (map-visible-zones
               (lambda (zone left top right bottom hpos vpos)
                 (declare (ignore hpos vpos))
                 (when (and (<= left (first position) (1- right))
                            (<= top (second position) (1- bottom)))
                   (setf topmost zone)))
               root 60 60)
              (some #'cursor (chain-to-root topmost))))
        :default)))

(defun cursor-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:move :leave :change :clear :press :release))
       t))

(define-generator gen-cursor-operation () #'cursor-operation-p
  (frequency (5 (tuple :move (gen-integer-in 0 59) (gen-integer-in 0 59)))
             (1 (tuple :leave))
             (3 (tuple :change (gen-natural) (gen-member nil :text :wait)))
             (1 (tuple :clear (gen-natural)))
             (2 (tuple :press))
             (2 (tuple :release))))

(defproperty cursors.follow-the-pointer
    ((descriptor (gen-cursor-zone))
     (operations (list (gen-cursor-operation))))
    (:suite :clim3.properties.cursors)
  (with-connected-zone (zone port entry '(:empty) 60 60)
    (setf (clim3:children zone) (build-cursor-zone descriptor))
    (clim3-framebuffer:update-entry entry)
    (let ((position nil))
      (dolist (operation operations)
        (destructuring-bind (kind &optional a b) operation
          (let ((zones (remove-if-not (lambda (zone) (typep zone 'cursor-zone))
                                      (zones-in-order zone))))
            (ecase kind
              ((:move :leave)
               (setf position (apply-pointer-operation entry operation)))
              (:change (when zones
                         (setf (zone-cursor (nth (mod a (length zones)) zones)) b)))
              (:clear (when zones
                        (setf (clim3:children (nth (mod a (length zones)) zones)) nil)))
              (:press (when position (clim3-framebuffer:handle-button-press entry 1 0)))
              (:release (clim3-framebuffer:handle-button-release entry 1 0)))))
        (clim3-framebuffer:update-entry entry)
        (when position
          (let ((expected (reference-cursor zone position (clim3:captured-zone port))))
            (classify expected)
            (holds (equal (first (test-port-cursors port)) (list zone expected))))))
      (holds (loop for (one other) on (test-port-cursors port)
                   never (equal one other))))))
