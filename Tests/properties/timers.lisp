(cl:in-package #:clim3-properties)

;;; Timers, with a clock that the test sets.

(defun timer-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:schedule :cancel :advance :detach :run))
       t))

(define-generator gen-timer-operation () #'timer-operation-p
  (frequency (5 (tuple :schedule (gen-integer-in 0 8)
                       (gen-member nil nil 1 3 5) (gen-boolean)))
             (1 (tuple :cancel (gen-natural)))
             (4 (tuple :advance (gen-integer-in 0 12)))
             (1 (tuple :detach))
             (4 (tuple :run (gen-member 1000 1000 0 1)))))

(defvar *fired*)

(defclass timer-client () ())

(defclass timer-zone (clim3:opaque) ())

(defun note-timer (event)
  (push (clim3:event-tag event) *fired*)
  (maybe-exit))

(defmethod clim3:handle-event ((client timer-client) (event clim3:timer-event))
  (note-timer event))

(defmethod clim3:handle-event ((client timer-zone) (event clim3:timer-event))
  (note-timer event))

(defstruct model-timer number deadline repeat zone-p timer)

(defproperty timers.match-a-model
    ((operations (list (gen-timer-operation))))
    (:suite :clim3.properties.timers)
  (with-connected-zone (zone port entry '(:empty) 10 10)
    (let ((now 0)
          (clim3-framebuffer::*batch-seconds* 100)
          (number 0)
          (order 0)
          (model '())
          (pending '())
          (all '())
          (attached-p t)
          (client (make-instance 'timer-client))
          (*fired* '()))
      (setf (clim3-port:mailbox-clock (clim3-ext:event-queue port)) (lambda () now))
      (setf (clim3:children zone)
            (make-instance 'timer-zone :color (aref *zone-colors* 0)))
      (let ((timer-zone (clim3:children zone)))
        (flet ((sorted ()
                 (stable-sort (copy-list model)
                              (lambda (a b)
                                (or (< (model-timer-deadline a) (model-timer-deadline b))
                                    (and (= (model-timer-deadline a)
                                            (model-timer-deadline b))
                                         (< (model-timer-number a)
                                            (model-timer-number b))))))))
          (loop
            for (kind a b c) in operations
            do (ecase kind
                 (:schedule
                  (let ((tag (incf number)))
                    (push (make-model-timer
                           :number (incf order) :deadline (+ now a) :repeat b
                           :zone-p c
                           :timer (cons tag (clim3:schedule (if c timer-zone client) a
                                                            :repeat b :tag tag
                                                            :port port)))
                          model)
                    (push (first model) all)))
                 (:cancel
                  (when all
                    (let ((timer (nth (mod a (length all)) all)))
                      (clim3:cancel (cdr (model-timer-timer timer)))
                      (setf model (remove timer model)
                            pending (remove timer pending)))))
                 (:advance (incf now a))
                 (:detach (setf attached-p nil (clim3:children zone) nil))
                 (:run
                  (setf *fired* '())
                  (let ((expected '())
                        (exit-p nil)
                        (calls a))
                    ;; Every timer that is due gives an event, unless one of
                    ;; its events still waits, and counts again from now.
                    (dolist (timer (sorted))
                      (when (<= (model-timer-deadline timer) now)
                        (cond ((and (model-timer-zone-p timer) (not attached-p))
                               (classify :client-is-gone)
                               (setf model (remove timer model)))
                              (t
                               (if (member timer pending)
                                   (classify :still-waiting)
                                   (setf pending (append pending (list timer))))
                               (if (model-timer-repeat timer)
                                   (setf (model-timer-deadline timer)
                                         (+ now (model-timer-repeat timer))
                                         (model-timer-number timer) (incf order))
                                   (setf model (remove timer model)))))))
                    ;; The events are handled in their order, up to the one
                    ;; whose handler leaves; the others wait.
                    (loop until (or exit-p (null pending))
                          do (let ((timer (pop pending)))
                               (cond ((and (model-timer-zone-p timer) (not attached-p))
                                      (classify :client-is-gone)
                                      (setf model (remove timer model)))
                                     (t
                                      (push (car (model-timer-timer timer)) expected)
                                      (when (minusp (decf calls))
                                        (setf exit-p t))))))
                    (let* ((*calls-until-exit* a)
                           (result (catch 'exit (clim3:process-events port) nil)))
                      (when exit-p (classify :exit))
                      (holds (eq result (if exit-p :exit nil))))
                    (classify (if expected :fired :nothing-due))
                    (holds (equal *fired* expected)))))))))))

(defproperty timers.wake-the-event-loop
    ((milliseconds (gen-integer-in 0 60)))
    (:suite :clim3.properties.timers :cost :window)
  (with-connected-zone (zone port entry '(:empty) 10 10)
    (let ((*fired* '())
          (start (wall-now)))
      (clim3:schedule (make-instance 'timer-client) (/ milliseconds 1000) :port port)
      (loop until *fired*
            do (holds (< (- (wall-now) start) 60))
               (clim3:process-events port :timeout 120))
      (holds (>= (- (wall-now) start) (/ milliseconds 1000))))))
