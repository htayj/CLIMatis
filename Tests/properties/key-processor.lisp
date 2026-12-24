(cl:in-package #:clim3-properties)

;;; Input for a key processor. (:key KEYSTROKE) arrives while an action is
;;; acquired, (:argument-key KEYSTROKE) while an argument is, and (:other)
;;; supplies an action by other means.

(define-generator gen-key-operation () #'consp
  (frequency
   (8 (tuple :key (apply #'gen-member nil '(#\q) *table-keystrokes*)))
   (1 (tuple :argument-key (apply #'gen-member nil *table-keystrokes*)))
   (1 (tuple :other))))

(defvar *unbound*)

(defmethod clim3:unbound-keystrokes ((application probe-application) sequence)
  (push sequence *unbound*))

(defun expected-key-results (bindings operations)
  "The actions, the unbound sequences and how often an argument was given up."
  (let ((prefix '()) (actions '()) (unbound '()) (aborts 0))
    (loop for (kind keystroke) in operations
          for sequence = (append prefix (list keystroke))
          for result = (table-model-lookup bindings sequence)
          do (cond ((eq kind :other)
                    (push :other actions)
                    (setf prefix '()))
                   ((null keystroke))
                   ((eq kind :argument-key)
                    (setf prefix '())
                    (when (equal keystroke '(#\Esc)) (incf aborts)))
                   ((eq result :prefix)
                    (setf prefix sequence))
                   (t
                    (cond (result (push result actions))
                          ((not (and prefix (equal keystroke '(#\Esc))))
                           (push sequence unbound)))
                    (setf prefix '()))))
    (values (reverse actions) (reverse unbound) aborts)))

(clim3:define-command other-action ())

(defproperty key-processor.actions-match-model
    ((tables (gen-tables))
     (operations (list (gen-key-operation))))
    (:suite :clim3.properties.key-processor)
  (multiple-value-bind (models tables) (realize-tables tables)
    (let* ((table (clim3:make-command-table :commands '(other-action)
                                            :inherit-from (last tables)))
           (processor (make-instance 'clim3:standard-key-processor))
           (aborts 0)
           (actions '())
           (*unbound* '())
           (clim3:*application*
             (make-instance 'probe-application :command-table table))
           (clim3:*port*
             (make-instance 'scripted-port
              :script
              (loop for (kind keystroke) in operations
                    collect
                    (let ((kind kind) (keystroke keystroke))
                      (ecase kind
                        (:key (lambda ()
                                (clim3:submit-keystroke processor keystroke)))
                        (:other (supply-action 'other-action))
                        (:argument-key
                         (lambda ()
                           (catch :returned
                             (catch 'clim3:abort
                               (clim3:with-input-context ('integer)
                                 (clim3:submit-keystroke processor keystroke))
                               (throw :returned nil))
                             (incf aborts))))))))))
      (catch 'end-of-script
        (loop (push (clim3:acquire-action clim3:*application*) actions)))
      (multiple-value-bind (expected-actions expected-unbound expected-aborts)
          (expected-key-results (table-model-bindings (first (last models))) operations)
        (dolist (action expected-actions)
          (classify (if (eq action :other) :other :action)))
        (holds (= aborts expected-aborts))
        (holds (equal (reverse actions) (substitute 'other-action :other expected-actions)))
        (holds (equal (reverse *unbound*) expected-unbound))))))

;;; Disabled commands. (:press) presses the button again without moving the
;;; pointer.

(defvar *step*)

(macrolet ((define-step-commands (&rest names)
             `(progn ,@(loop for name in names
                             collect `(clim3:define-command ,name ()
                                        (push (cons *step* ',name) *calls*))))))
  (define-step-commands probe-a probe-b probe-c))

(defparameter *step-commands* '(probe-a probe-b probe-c))

(defclass probe-button (clim3:opaque clim3:action) ())

(defmethod clim3:action ((zone probe-button))
  (clim3:command-name zone))

(defmethod clim3:highlight ((zone probe-button))
  (setf (clim3:color zone) (aref *zone-colors* 1)))

(defmethod clim3:unhighlight ((zone probe-button))
  (setf (clim3:color zone) (aref *zone-colors* 2)))

(define-generator gen-enabling-operation () #'consp
  (frequency
   (4 (tuple (gen-member :click :key :supply :disable :enable)
             (apply #'gen-member *step-commands*)))
   (1 (tuple :press))))

(defun perform-enabling-operation (kind command processor)
  (let ((entry (first (clim3-framebuffer:zone-entries clim3:*port*))))
    (flet ((move (hpos)
             (clim3-framebuffer:handle-pointer-position entry hpos 5))
           (press ()
             (clim3-framebuffer:handle-button-press entry 1 0)))
      ;; A press transfers control, so the release comes with the next operation.
      (clim3-framebuffer:handle-button-release entry 1 0)
      (ecase kind
        (:enable (setf (clim3:command-enabled command clim3:*application*) t))
        (:disable (setf (clim3:command-enabled command clim3:*application*) nil))
        (:supply (throw :accept command))
        (:key (clim3:submit-keystroke
               processor (list (char "abc" (position command *step-commands*)))))
        (:press (press))
        (:click (move -1)
         (move (+ 5 (* 10 (position command *step-commands*))))
         (press))))))

(defproperty key-processor.disabled-commands-do-not-run
    ((operations (list (gen-enabling-operation))))
    (:suite :clim3.properties.key-processor)
  (let* ((processor (make-instance 'clim3:standard-key-processor))
         (*step* nil)
         (zone (clim3:hbox
                (loop for command in *step-commands*
                      collect (clim3:brick 10 10 (make-instance 'probe-button
                                                  :color (aref *zone-colors* 2)
                                                  :command-name command)))))
         (calls (run-command-loop
                 (make-instance 'probe-application
                  :command-table (clim3:make-command-table
                                  :commands *step-commands*
                                  :keystrokes '((((#\a)) probe-a) (((#\b)) probe-b)
                                                (((#\c)) probe-c))))
                 (loop for (kind command) in operations
                       for step from 0
                       collect (let ((kind kind) (command command) (step step))
                                 (lambda ()
                                   (setf *step* step)
                                   (perform-enabling-operation kind command processor))))
                 :zone zone))
         (disabled '()))
    (loop for (kind command) in operations
          for step from 0
          for ran = (cdr (assoc step calls))
          do (case kind
               (:disable (pushnew command disabled))
               (:enable (setf disabled (remove command disabled)))
               (:press (holds (not (member ran (remove nil disabled)))))
               (t (classify (if (member command disabled) :disabled :enabled))
                  (holds (eq ran (if (member command disabled) nil command))))))))
