(cl:in-package #:clim3-properties)

;;; A port the events of which are functions that are given in advance. The
;;; event loop throws to END-OF-SCRIPT when there are none left.

(defclass scripted-port (test-port)
  ((script :initarg :script :initform '() :accessor scripted-port-script)
   (contexts :initform '() :accessor scripted-port-contexts)))

(defmethod clim3:event-loop ((port scripted-port))
  (push clim3-ext:*input-context* (scripted-port-contexts port))
  (loop
    (clim3-framebuffer:update-entries port)
    (when (null (scripted-port-script port))
      (throw 'end-of-script :end-of-script))
    (funcall (pop (scripted-port-script port)))))

(defun supply (object)
  (lambda () (throw :accept object)))

(defclass probe-application (clim3:application clim3:view)
  ((command-table :initarg :command-table :accessor clim3:command-table)))

(defmethod clim3:current-view ((application probe-application))
  application)

(defvar *calls*)

(defun record-call (name &rest arguments)
  (push (cons name (remove :none arguments)) *calls*))

(clim3:define-command probe-none (&optional (x :none) (y :none))
  (record-call 'probe-none x y))

(clim3:define-command probe-one ((a integer) &optional (x :none) (y :none))
  (record-call 'probe-one a x y))

(clim3:define-command probe-three
    ((a integer) (b symbol) c &optional (x :none) (y :none))
  (record-call 'probe-three a b c x y))

(clim3:define-command probe-abort ()
  (record-call 'probe-abort)
  (throw 'clim3:abort nil))

(clim3:define-command probe-error ()
  (record-call 'probe-error)
  (error "This command always fails."))

(defparameter *probe-types*
  '((probe-none) (probe-one integer) (probe-three integer symbol t)
    (probe-abort) (probe-error)))

(defun probe-table (&optional (names (mapcar #'first *probe-types*)))
  (make-instance 'clim3:list-command-table :command-names names))

(defun run-command-loop (application script &key zone)
  "Run the command loop on SCRIPT, with ZONE in a window if it is not NIL. Return
the calls and the input contexts of the event loop, both in order."
  (let* ((clim3:*port* (make-instance 'scripted-port :script script))
         (clim3:*application* application)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (*calls* '()))
    (when zone
      (clim3:connect zone clim3:*port*))
    (catch 'end-of-script
      (clim3:command-loop))
    (values (reverse *calls*) (reverse (scripted-port-contexts clim3:*port*)))))

;;; Arguments of actions. A given argument is :ASK or an integer, and an action
;;; without arguments can be a symbol.

(define-generator gen-probe-name () #'symbolp
  (gen-member 'probe-none 'probe-one 'probe-three))

(define-generator gen-given-argument ()
    (lambda (value) (or (eq value :ask) (integerp value)))
  (frequency (1 (gen-member :ask)) (2 (integer))))

(defproperty command.missing-arguments-are-acquired
    ((name (gen-probe-name))
     (arguments (list (gen-given-argument) :max-length 5))
     (bare (gen-boolean)))
    (:suite :clim3.properties.command)
  (let* ((types (rest (assoc name *probe-types*)))
         (given (subseq arguments 0 (min (length arguments) (+ 2 (length types)))))
         (count (max (length given) (length types)))
         (asked (loop for index below count
                      when (eq (if (< index (length given)) (nth index given) :ask) :ask)
                        collect index))
         (action (if (and bare (null given))
                     name
                     (cons name (substitute 'clim3:? :ask given)))))
    (classify (list (length asked) :of count))
    (multiple-value-bind (calls contexts)
        (run-command-loop
         (make-instance 'probe-application :command-table (probe-table))
         (cons (supply action)
               (loop for index in asked collect (supply (list :acquired index)))))
      (holds (equal calls
                    (list (cons name
                                (loop for index below count
                                      collect (if (member index asked)
                                                  (list :acquired index)
                                                  (nth index given)))))))
      (holds (equal contexts
                    (append '(nil)
                            (loop for index in asked
                                  collect (if (< index (length types))
                                              (nth index types)
                                              t))
                            '(nil)))))))

(defproperty command.loop-continues-after-abort
    ((names (list (gen-member 'probe-none 'probe-abort))))
    (:suite :clim3.properties.command)
  (holds (equal (run-command-loop
                 (make-instance 'probe-application :command-table (probe-table))
                 (mapcar #'supply names))
                (mapcar #'list names))))
