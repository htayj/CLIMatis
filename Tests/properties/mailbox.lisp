(cl:in-package #:clim3-properties)

;;; Mailbox operations are (:push kind entry payload) and (:pop). The entries
;;; are small integers that stand for windows.

(defun mailbox-operation-p (operation)
  (and (consp operation)
       (or (equal operation '(:pop))
           (and (eq (first operation) :push)
                (= (length operation) 4)
                (keywordp (second operation))
                (integerp (third operation))
                (integerp (fourth operation))))))

(define-generator gen-mailbox-operation () #'mailbox-operation-p
  (frequency (2 (tuple :pop))
             (5 (tuple :push
                       (gen-member :motion :resize :key-press :button-press :leave)
                       (gen-integer-in 0 2)
                       (integer)))))

(defun mailbox-replaceable-p (event)
  (member (first event) '(:motion :resize)))

(defun run-mailbox-operations (operations)
  "Return the pushed events and the popped events, the mailbox emptied at the end."
  (let ((mailbox (clim3-sdl:make-mailbox))
        (pushed '())
        (popped '()))
    (dolist (operation operations)
      (if (eq (first operation) :push)
          (let ((event (copy-list (rest operation))))
            (push event pushed)
            (clim3-sdl:mailbox-push mailbox event))
          (let ((event (clim3-sdl:mailbox-pop mailbox)))
            (when event (push event popped)))))
    (loop for event = (clim3-sdl:mailbox-pop mailbox)
          while event do (push event popped))
    (values (nreverse pushed) (nreverse popped) mailbox)))

(defproperty mailbox.matches-model
    ((operations (list (gen-mailbox-operation))))
    (:suite :clim3.properties.mailbox)
  (let ((mailbox (clim3-sdl:make-mailbox))
        (model '()))
    (dolist (operation operations)
      (cond ((eq (first operation) :push)
             (let* ((event (copy-list (rest operation)))
                    (newest (first (last model))))
               (clim3-sdl:mailbox-push mailbox event)
               (setf model
                     (if (and newest
                              (mailbox-replaceable-p event)
                              (eq (first event) (first newest))
                              (eql (second event) (second newest)))
                         (append (butlast model) (list event))
                         (append model (list event))))))
            (t
             (let ((expected (pop model)))
               (classify (if expected :pop :pop-empty))
               (holds (equal (clim3-sdl:mailbox-pop mailbox) expected)))))
      (holds (= (clim3-sdl:mailbox-count mailbox) (length model))))))

(defproperty mailbox.drops-only-superseded-events
    ((operations (list (gen-mailbox-operation))))
    (:suite :clim3.properties.mailbox)
  (multiple-value-bind (pushed popped) (run-mailbox-operations operations)
    (loop for (event next) on pushed
          do (cond ((eq event (first popped))
                    (pop popped))
                   (t
                    (classify :dropped)
                    (holds (mailbox-replaceable-p event))
                    (holds (and next
                                (eq (first next) (first event))
                                (eql (second next) (second event)))
                           "~S was dropped before ~S" event next))))
    (holds (null popped))))

(defproperty mailbox.keeps-the-newest-event
    ((operations (list (gen-mailbox-operation))))
    (:suite :clim3.properties.mailbox)
  (multiple-value-bind (pushed popped) (run-mailbox-operations operations)
    (when pushed
      (holds (eq (first (last pushed)) (first (last popped)))))))

(defproperty mailbox.carries-events-between-threads
    ((count (gen-integer-in 0 300)))
    (:suite :clim3.properties.mailbox :cost :stateful)
  (let* ((mailbox (clim3-sdl:make-mailbox))
         (producer (bt:make-thread
                    (lambda ()
                      (dotimes (index count)
                        (clim3-sdl:mailbox-push mailbox (list :key-press 0 index))
                        (when (zerop (mod index 17)) (bt:thread-yield))))
                    :name "mailbox producer"))
         (received (loop repeat count
                         for event = (clim3-sdl:mailbox-pop mailbox :timeout 5)
                         while event
                         collect (third event))))
    (bt:join-thread producer)
    (holds (equal received (alexandria:iota count)))
    (holds (null (clim3-sdl:mailbox-pop mailbox)))))
