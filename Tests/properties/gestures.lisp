(cl:in-package #:clim3-properties)

(defparameter *gesture-modifiers* '(:shift :control :meta :super :hyper))

(defun specification-list-p (specification)
  (and (consp specification)
       (member (first specification)
               '(:key :key-release :button-press :button-release))
       t))

(define-generator gen-gesture-modifiers () #'listp
  (map #'remove-duplicates
       (list (apply #'gen-member *gesture-modifiers*) :max-length 5)))

(define-generator gen-specification () #'specification-list-p
  (frequency
   (2 (map (lambda (kind key modifiers) (list* kind key modifiers))
           (gen-member :key :key-release) (gen-member #\a #\b :left :f1)
           (gen-gesture-modifiers)))
   (2 (map (lambda (kind button clicks modifiers)
             (append (list kind button) modifiers (and clicks (list :clicks clicks))))
           (gen-member :button-press :button-release)
           (gen-member :button-1 :button-2) (gen-member nil 1 2)
           (gen-gesture-modifiers)))))

(defun specification-clicks (specification)
  (getf (member :clicks specification) :clicks))

(defun specification-modifiers (specification)
  (intersection *gesture-modifiers* specification))

(defun specified-event (specification modifiers &optional (clicks 1))
  (destructuring-bind (kind key &rest rest) specification
    (declare (ignore rest))
    (ecase kind
      ((:key :key-release)
       (make-instance (if (eq kind :key) 'clim3:key-press-event 'clim3:key-release-event)
                      :keystroke (cons key modifiers)))
      ((:button-press :button-release)
       (make-instance (if (eq kind :button-press)
                          'clim3:button-press-event
                          'clim3:button-release-event)
                      :button key :modifiers modifiers :click-count clicks)))))

(defproperty gestures.match-exactly-the-modifiers
    ((specification (gen-specification))
     (modifier (apply #'gen-member *gesture-modifiers*)))
    (:suite :clim3.properties.gestures)
  (let ((table (make-instance 'clim3:gesture-table))
        (modifiers (specification-modifiers specification))
        (clicks (or (specification-clicks specification) 1)))
    (clim3-ext:add-gesture :test (list specification) table)
    (flet ((matches-p (modifiers &optional (clicks clicks))
             (and (clim3:event-matches-p
                   (specified-event specification modifiers clicks) :test table)
                  t)))
      (holds (matches-p modifiers))
      (holds (matches-p (reverse modifiers)))
      (holds (matches-p (cons :lock modifiers)))
      (holds (not (matches-p (set-exclusive-or modifiers (list modifier)))))
      (holds (eq (matches-p modifiers (1+ clicks))
                 (null (specification-clicks specification)))))))

(defun gesture-definition-p (definition)
  (and (consp definition) (typep (first definition) '(integer 0 2))
       (keywordp (second definition)) (listp (third definition))))

(define-generator gen-gesture-definition () #'gesture-definition-p
  (tuple (gen-integer-in 0 2) (gen-member :first :second :third)
         (list (gen-specification) :max-length 3)))

(defun model-event-matches-p (event specifications)
  (some (lambda (specification)
          (let ((like (specified-event specification
                                       (specification-modifiers specification))))
            (and (eq (type-of like) (type-of event))
                 (flet ((key (event)
                          (if (typep event 'clim3:key-event)
                              (clim3:event-keystroke event)
                              (cons (clim3:event-button event)
                                    (clim3:event-modifiers event)))))
                   (and (eql (first (key like)) (first (key event)))
                        (null (set-exclusive-or (rest (key like)) (rest (key event))))
                        (or (null (specification-clicks specification))
                            (= (specification-clicks specification)
                               (clim3:event-click-count event))))))))
        specifications))

;;; Table 0 inherits from the tables 1 and 2, in that order.
(defproperty gestures.are-inherited-unless-redefined
    ((definitions (list (gen-gesture-definition)))
     (specification (gen-specification)))
    (:suite :clim3.properties.gestures)
  (let* ((second (make-instance 'clim3:gesture-table))
         (third (make-instance 'clim3:gesture-table))
         (first (make-instance 'clim3:gesture-table :parents (list second third)))
         (tables (list first second third))
         (event (specified-event specification
                                 (specification-modifiers specification)))
         (model '()))
    (loop for (index name specifications) in definitions
          do (clim3-ext:add-gesture name specifications (nth index tables))
             (setf model (acons (list index name) specifications model)))
    (flet ((lookup (name &rest indices)
             (loop for index in indices
                   for entry = (assoc (list index name) model :test #'equal)
                   when entry return (rest entry))))
      (loop for table in tables
            for indices in '((0 1 2) (1) (2))
            do (let ((expected
                       (loop for name in '(:first :second :third)
                             when (model-event-matches-p event
                                                         (apply #'lookup name indices))
                               collect name)))
                 (classify (length expected))
                 (holds (null (set-exclusive-or (clim3:event-gestures event table)
                                                expected)))
                 (holds (= (length (clim3:event-gestures event table))
                           (length expected))))))))

(defproperty gestures.refuse-what-makes-no-sense
    ((specification (gen-member '(:key) '(:press #\a) '(:key "a") '(:key #\a :alt)
                                '(:key #\a :clicks 2) '(:button-press :button-1 :clicks 0)
                                '(:button-press :button-1 :clicks) :key)))
    (:suite :clim3.properties.gestures)
  (holds (nth-value 1 (ignore-errors
                       (clim3-ext:add-gesture
                        :test (list specification)
                        (make-instance 'clim3:gesture-table))))))
