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
