(cl:in-package #:clim3-properties)

;;; Dragging one presentation onto another, against a naive search for what accepts
;;; it. There are cells next to each other. Each one is a presentation that contains
;;; a smaller one. A place is a cell and the part of it, :INNER or :OUTER, or the
;;; blank area behind the last cell.
;;;
;;; A drag translator is given as a list of the type that it is from, the type of the
;;; destination, the type that it is to, its priority, what its tester returns, and
;;; what its body returns.

(defparameter *cell-size* 40)
(defparameter *cell-count* 4)

(define-generator gen-drag-translator () #'consp
  (tuple (gen-member 'creature 'integer 'salary t)
         (gen-member 'creature 'integer 'salary t)
         (gen-member 'integer 'clim3:command 'clim3:command t)
         (gen-integer-in 0 2)
         (gen-member t t t nil)
         (gen-member 5 'probe-none 'probe-none :no-value :action)))

(defun make-random-drag-translator (name specification)
  (destructuring-bind (from destination to priority tester result) specification
    (make-instance 'clim3:drag-translator
      :name name :from-type from :destination-type destination :to-type to
      :priority priority :tester (constantly tester)
      :action (eq result :action)
      :drop-documentation (lambda (object destination stream)
                            (declare (ignore object))
                            (format stream "Drop ~D ~A" name destination))
      :function (lambda (object destination)
                  (declare (ignore object destination))
                  (push name *bodies-run*)
                  (if (member result '(:no-value :action)) (values) result)))))

(defun drag-place-p (place)
  (typep place '(cons (integer 0) (cons (member :inner :outer) null))))

(define-generator gen-drag-place () #'drag-place-p
  (tuple (gen-integer-in 0 *cell-count*) (gen-member :inner :outer)))

(define-generator gen-drag-cell () #'consp
  (tuple (gen-presented-object) (gen-presented-object)))

(define-generator gen-drag-step () #'consp
  (frequency (6 (tuple :move (gen-drag-place)))
             (1 (tuple :replace (gen-integer-in 0 (1- *cell-count*))
                       (gen-presented-object) (gen-presented-object)))))

(defun make-drag-cell (outer inner)
  "A list of the two zones."
  (flet ((gem-zone (index child)
           (destructuring-bind (object label) (nth index *presented-objects*)
             (make-instance 'gem-area :gem object :type label :children child))))
    (let ((inner (gem-zone inner (clim3:brick 20 20))))
      (list (gem-zone outer (clim3:brick *cell-size* *cell-size* (clim3:center inner)))
            inner))))

(defun zones-in-place (cells place)
  "The presentations, innermost first."
  (destructuring-bind (cell part) place
    (if (= cell *cell-count*)
        '()
        (destructuring-bind (outer inner) (aref cells cell)
          (if (eq part :inner) (list inner outer) (list outer))))))

(defun gem-and-label (zone)
  (values (clim3:gem zone) (second (model-label zone))))

(defun drag-from-p (specification zone type)
  (destructuring-bind (from destination to priority tester result) specification
    (declare (ignore destination priority result))
    (multiple-value-bind (object label) (gem-and-label zone)
      (and tester
           (reference-request-matches-p from object label)
           (or (eq to t) (request-admits-p type to))))))

(defun reference-drop (drags source zones open)
  "The position of the request, the name of the translator, and the zone, or NIL."
  (loop for (index type) in open
        do (loop for zone in (remove source zones)
                 do (loop for priority from 2 downto 0
                          do (loop for drag in drags
                                   for name from 100
                                   for (nil destination to its-priority nil result) = drag
                                   when (and (= priority its-priority)
                                             (drag-from-p drag source type)
                                             (multiple-value-call
                                                 #'reference-request-matches-p
                                               destination (gem-and-label zone))
                                             (case result
                                               (:no-value nil)
                                               (:action t)
                                               (t (reference-request-matches-p
                                                   type result
                                                   (result-label to result)))))
                                     do (return-from reference-drop
                                          (list index name zone)))))))

(defproperty dragging.agrees-with-reference
    ((cells (tuple (gen-drag-cell) (gen-drag-cell) (gen-drag-cell) (gen-drag-cell)))
     (clicks (list (gen-translator) :max-length 2))
     (drags (list (gen-drag-translator) :min-length 1 :max-length 4))
     (inner-requests (list (gen-request) :max-length 2))
     (start (gen-drag-place))
     (steps (list (gen-drag-step) :max-length 5))
     (end (gen-member :release :release :release :escape :close)))
    (:suite :clim3.properties.dragging)
  (with-translators (clicks (probe-table '(probe-none probe-one)))
    (loop for drag in drags
          for name from 100
          do (clim3-ext:add-translator (make-random-drag-translator name drag)))
    (let* ((*highlighted* '())
           (requests (cons '(clim3:command nil) inner-requests))
           (open (open-requests requests))
           (cells (map 'vector (lambda (cell) (apply #'make-drag-cell cell)) cells))
           (wraps (loop for (outer) across cells collect (clim3:wrap outer)))
           (root (clim3:window (clim3:vsnug (clim3:hbox* (clim3:hbox wraps)
                                                         (clim3:sponge)))))
           (place start)
           (source nil)
           (drag-p nil)
           (started-p nil)
           (expected nil)
           (actions '()))
      (with-window (entry root (* *cell-size* (1+ *cell-count*)) *cell-size*)
        (labels ((point (new)
                   (setf place new)
                   (destructuring-bind (cell part) new
                     (let ((offset (if (eq part :inner) 20 4)))
                       (clim3-framebuffer:handle-pointer-position
                        entry (+ (* *cell-size* cell) offset) offset)))
                   (clim3-framebuffer:update-entry entry))
                 (drop ()
                   (reference-drop drags source (zones-in-place cells place) open))
                 (check-target ()
                   (holds (= (length (clim3-ext:layers root)) (if started-p 1 0)))
                   (when started-p
                     (holds (equal *highlighted* (last (drop))))
                     (holds (equal (clim3:pointer-documentation)
                                   (let ((name (second (drop))))
                                     (if name
                                         (format nil "Drop ~D ~A" name
                                                 (clim3:gem (third (drop))))
                                         (format nil "Nothing accepts ~A here"
                                                 (multiple-value-call
                                                     #'clim3:present-to-string
                                                   (gem-and-label source)))))))))
                 (expect (index result name)
                   (if (eq result :action)
                       (push name actions)
                       (setf expected (list index result))))
                 (expect-click ()
                   (multiple-value-bind (object label) (gem-and-label source)
                     (destructuring-bind (&optional name index)
                         (first (reference-translators clicks object label open :select))
                       (cond ((null name))
                             ((eq name :identity) (expect index object name))
                             (t (expect index (sixth (nth name clicks)) name))))))
                 (perform (step)
                   (ecase (first step)
                     (:move
                      (let ((moves-p (not (equal (second step) place))))
                        (when (and moves-p drag-p (not (equal (second step) start)))
                          (setf started-p t))
                        (point (second step))
                        (check-target)))
                     (:replace
                      ;; Before the drag has started, that would take the pointer away.
                      (when started-p
                        (destructuring-bind (cell outer inner) (rest step)
                          (let ((new (make-drag-cell outer inner)))
                            (setf (aref cells cell) new
                                  (clim3:children (nth cell wraps)) (first new))
                            (clim3-framebuffer:update-entry entry)
                            ;; The zone that was highlighted can be gone.
                            (clim3-framebuffer:handle-pointer-position
                             entry (+ 2 (* *cell-size* *cell-count*)) 30)
                            (point place)
                            (check-target)))))))
                 (run ()
                   (point start)
                   (setf source (first *highlighted*))
                   (when source
                     (setf drag-p (some (lambda (drag)
                                          (some (lambda (request)
                                                  (drag-from-p drag source (second request)))
                                                open))
                                        drags)))
                   (when (and source (not drag-p))
                     (expect-click))
                   (setf *bodies-run* '())
                   (clim3-framebuffer:handle-button-press entry 1 0)
                   (when drag-p
                     (mapc #'perform steps)
                     (classify (cond ((not started-p) :click)
                                     ((not (eq end :release)) end)
                                     ((drop) :drop)
                                     (t :nowhere)))
                     (ecase end
                       (:escape (type-gadget-key entry :escape))
                       (:close (clim3:disconnect root (clim3-framebuffer:port entry)))
                       (:release
                        (if started-p
                            (let ((drop (drop)))
                              (when drop
                                (expect (first drop)
                                        (sixth (nth (- (second drop) 100) drags))
                                        (second drop))))
                            (expect-click))))
                     (unless (eq end :close)
                       (clim3-framebuffer:handle-button-release entry 1 0)))))
          (let ((result (call-with-requests requests #'run)))
            (holds (equal expected (and result (subseq result 0 2))))
            (holds (equal actions
                          (remove-if-not
                           (lambda (name)
                             (eq :action (sixth (if (>= name 100)
                                                    (nth (- name 100) drags)
                                                    (nth name clicks)))))
                           *bodies-run*)))
            (holds (null (clim3-ext:layers root)))
            (holds (null (clim3-presentation::drop-text
                          (clim3-presentation::pointer-state))))
            (unless (and drag-p (eq end :close))
              ;; An answer to the press leaves the button down.
              (clim3-framebuffer:handle-button-release entry 1 0)
              (clim3-framebuffer:update-entry entry)
              (holds (null (clim3:captured-zone (clim3-framebuffer:port entry)))))))))))

;;; The documentation says what a click and what a drag would do.
(defproperty dragging.feedback-leaves-the-focus-alone ((cancel-p (gen-boolean)))
    (:suite :clim3.properties.dragging)
  (with-translators ('())
    (clim3-ext:add-translator (make-random-drag-translator 100 '(integer integer integer 0 t 5)))
    (let* ((field (clim3:typed-field 'integer :value 42))
           (source (clim3:present 1))
           (target (clim3:present 2))
           (root (clim3:window (clim3:vbox* field (clim3:hbox* source (clim3:hbrick 30) target)))))
      (with-window (entry root 400 120)
        (flet ((point (zone)
                 (multiple-value-bind (x y) (zone-origin zone)
                   (clim3-framebuffer:handle-pointer-position
                    entry (+ x (floor (clim3:width zone) 2)) (+ y (floor (clim3:height zone) 2)))))
               (check-field ()
                 (holds (eq field (clim3:focused-zone root)))
                 (holds (eql 42 (clim3:typed-field-object field)))))
          (clim3:focus field)
          (check-field)
          (let ((result
                  (call-with-requests
                   '((integer nil))
                   (lambda ()
                     (point source)
                     (clim3-framebuffer:handle-button-press entry 1 0)
                     (unwind-protect
                          (progn
                            (point target)
                            (clim3-framebuffer:update-entry entry)
                            (holds (typep (clim3:captured-zone clim3:*port*)
                                          'clim3-presentation::drag-layer))
                            (check-field)
                            (when cancel-p (type-gadget-key entry :escape)))
                       (clim3-framebuffer:handle-button-release entry 1 0))))))
            (holds (if cancel-p (null result) (eql 5 (second result)))))
          (clim3-framebuffer:update-entry entry)
          (holds (null (clim3:captured-zone clim3:*port*)))
          (holds (null (clim3-ext:layers root)))
          (check-field))))))

(5am:test (dragging.documentation :suite :clim3.properties.dragging)
  (with-translators ('())
    (clim3-ext:add-translator
     (make-random-drag-translator 100 '(integer integer t 0 t 5)))
    (let ((zone (make-instance 'gem-area :gem 5 :type 'integer))
          (clim3-ext:*input-context* (requests '(integer))))
      (5am:is (equal "Use 5; Drag 5"
                     (second (find :select
                                   (clim3-presentation::compute-documentation
                                    zone
                                    (clim3:applicable-translators
                                     zone clim3-ext:*input-context*)
                                    (clim3-ext:press-gestures))
                                   :key #'first)))))))

;;; Without documentation of its own, a drop says what it supplies.
(5am:test (dragging.default-documentation-of-a-drop
           :suite :clim3.properties.dragging)
  (flet ((document (&rest options)
           (clim3-presentation::document-drop
            5 (clim3:ptype 'integer) (make-instance 'gem-area :gem 6 :type 'integer)
            (apply #'make-instance 'clim3:drag-translator
                   :name 'add-numbers :from-type 'integer :destination-type 'integer
                   :to-type 'integer :function #'+ options)
            nil 11 (clim3:ptype 'integer))))
    (5am:is (equal "Use 11" (document)))
    (5am:is (equal "add-numbers" (document :action t)))
    (5am:is (equal "Add them" (document :drop-documentation "Add them")))))
