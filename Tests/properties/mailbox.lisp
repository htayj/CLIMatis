(cl:in-package #:clim3-properties)

;;; Mailbox operations are (:push kind entry payload) and (:pop). The entries
;;; are small integers that stand for windows. The kind :CALL stands for a
;;; posted function, which is for no window if its entry is 0; everything
;;; else is input.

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
                       (gen-member :motion :motion :resize :call :call
                                   :key-press :button-press :leave)
                       (gen-integer-in 0 2)
                       (integer)))))

(defun mailbox-replaceable-p (event)
  (member (first event) '(:motion :resize)))

(defun mailbox-input-p (event)
  (not (null (second event))))

(defun mailbox-operation-event (operation)
  (destructuring-bind (kind entry payload) (rest operation)
    (list kind
          (if (and (eq kind :call) (zerop entry)) nil entry)
          payload)))

(defun mailbox-supersedes-p (new old)
  (and (mailbox-replaceable-p new)
       (eq (first new) (first old))
       (eql (second new) (second old))))

(defun run-mailbox-operations (operations)
  "Return the pushed events and the popped events, the mailbox emptied at the end."
  (let ((mailbox (clim3-port:make-mailbox))
        (pushed '())
        (popped '()))
    (dolist (operation operations)
      (if (eq (first operation) :push)
          (let ((event (mailbox-operation-event operation)))
            (push event pushed)
            (clim3-port:mailbox-push mailbox event))
          (let ((event (clim3-port:mailbox-pop mailbox)))
            (when event (push event popped)))))
    (loop for event = (clim3-port:mailbox-pop mailbox)
          while event do (push event popped))
    (values (nreverse pushed) (nreverse popped) mailbox)))

(defproperty mailbox.matches-model
    ((operations (list (gen-mailbox-operation))))
    (:suite :clim3.properties.mailbox)
  (let ((mailbox (clim3-port:make-mailbox))
        (model '()))
    (dolist (operation operations)
      (cond ((eq (first operation) :push)
             (let* ((event (mailbox-operation-event operation))
                    (newest (find-if (lambda (other)
                                       (and (mailbox-input-p other)
                                            (eql (second other) (second event))))
                                     model :from-end t)))
               (clim3-port:mailbox-push mailbox event)
               (when (and newest (mailbox-supersedes-p event newest))
                 (classify (if (eq newest (first (last model)))
                               :superseded
                               :superseded-behind-a-function))
                 (setf model (remove newest model :test #'eq)))
               (setf model (append model (list event)))))
            (t
             (let ((expected (pop model)))
               (classify (if expected :pop :pop-empty))
               (holds (equal (clim3-port:mailbox-pop mailbox) expected)))))
      (holds (= (clim3-port:mailbox-count mailbox) (length model))))
    (holds (equal (loop for event = (clim3-port:mailbox-pop mailbox)
                        while event collect event)
                  model))))

(defproperty mailbox.drops-only-superseded-events
    ((operations (list (gen-mailbox-operation))))
    (:suite :clim3.properties.mailbox)
  (multiple-value-bind (pushed popped) (run-mailbox-operations operations)
    (loop for (event . later) on pushed
          for next = (find-if (lambda (other)
                                (and (mailbox-input-p other)
                                     (eql (second other) (second event))))
                              later)
          do (cond ((eq event (first popped))
                    (pop popped))
                   (t
                    (classify :dropped)
                    (holds (mailbox-replaceable-p event))
                    (holds (and next (mailbox-supersedes-p next event))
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
  (let* ((mailbox (clim3-port:make-mailbox))
         (producer (bt:make-thread
                    (lambda ()
                      (dotimes (index count)
                        (clim3-port:mailbox-push mailbox (list :key-press 0 index))
                        (when (zerop (mod index 17)) (bt:thread-yield))))
                    :name "mailbox producer"))
         (received (loop repeat count
                         for event = (clim3-port:mailbox-pop mailbox :timeout 5)
                         while event
                         collect (third event))))
    (bt:join-thread producer)
    (holds (equal received (alexandria:iota count)))
    (holds (null (clim3-port:mailbox-pop mailbox)))))

(defproperty mailbox.windows-can-be-numbers
    ((window (integer)) (other (integer)) (large-p (gen-boolean)))
    (:suite :clim3.properties.mailbox)
  (let ((mailbox (clim3-port:make-mailbox)))
    ;; Each of the large numbers is a new object.
    (flet ((push-motion (number payload)
             (clim3-port:mailbox-push
              mailbox (list :motion (if large-p (+ number (expt 2 70)) number) payload))))
      (push-motion window 0)
      (push-motion window 1)
      (push-motion other 2))
    (holds (equal (loop for event = (clim3-port:mailbox-pop mailbox)
                        while event collect (third event))
                  (if (= window other) '(2) '(1 2))))))

(defproperty mailbox.what-is-taken-out-refers-to-nothing
    ((operations (list (gen-mailbox-operation))))
    (:suite :clim3.properties.mailbox)
  (let ((mailbox (clim3-port:make-mailbox))
        (cells '()))
    (flet ((check ()
             (let ((present (loop for cell on (clim3-port::mailbox-events mailbox)
                                  collect cell)))
               (setf cells (union present cells :test #'eq))
               (dolist (cell (set-difference cells present :test #'eq))
                 (classify :taken-out)
                 (holds (equal cell '(nil))
                        "A cell that is not in the mailbox refers to ~S" cell)))))
      (dolist (operation operations)
        (if (eq (first operation) :push)
            (clim3-port:mailbox-push mailbox (copy-list (rest operation)))
            (clim3-port:mailbox-pop mailbox))
        (check))
      (loop while (clim3-port:mailbox-pop mailbox)
            do (check)))))
