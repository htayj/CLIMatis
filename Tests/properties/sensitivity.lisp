(cl:in-package #:clim3-properties)

;;; Presentations and actions, nested at random. The input context and the
;;; commands that are active change while the pointer rests. An action is always
;;; asked for, and sometimes an argument is, too.
;;;
;;; Descriptors: (:gem object zone), (:action command zone), (:brick w h zone),
;;; (:pile zones), (:empty).

(defvar *highlighted*)

(defclass highlight-recorder (clim3:wrap) ())

(defclass gem-area (highlight-recorder clim3:presentation) ())

(defclass action-area (highlight-recorder clim3:action) ())

(defmethod clim3:action ((zone action-area))
  (list (clim3:command-name zone)))

(defmethod clim3:highlight ((zone highlight-recorder))
  (when (member zone *highlighted*)
    (error "~S was highlighted twice." zone))
  (push zone *highlighted*))

(defmethod clim3:unhighlight ((zone highlight-recorder))
  (unless (member zone *highlighted*)
    (error "~S was not highlighted." zone))
  (setf *highlighted* (remove zone *highlighted*)))

(defun sensitive-descriptor-p (descriptor)
  (and (consp descriptor)
       (destructuring-bind (kind &optional a b c) descriptor
         (ecase kind
           (:empty t)
           (:gem (and (member a '(1 "a")) (sensitive-descriptor-p b)))
           (:action (and (member a '(first-command second-command))
                         (sensitive-descriptor-p b)))
           (:brick (and (integerp a) (integerp b) (sensitive-descriptor-p c)))
           (:pile (every #'sensitive-descriptor-p a))))
       t))

(define-generator gen-sensitive (&optional (depth 4)) #'sensitive-descriptor-p
  (if (zerop depth)
      (generator (tuple :empty))
      (flet ((child () (generator (chain () (gen-sensitive (1- depth))))))
        (generator
         (frequency (1 (tuple :empty))
                    (4 (tuple :gem (gen-member 1 "a") (child)))
                    (4 (tuple :action (gen-member 'first-command 'second-command)
                              (child)))
                    (2 (tuple :brick (gen-integer-in 5 60) (gen-integer-in 5 60)
                              (child)))
                    (1 (tuple :pile (list (child) :max-length 3))))))))

(defun build-sensitive (descriptor)
  (destructuring-bind (kind &optional a b c) descriptor
    (ecase kind
      (:empty (clim3:sponge))
      (:gem (make-instance 'gem-area :gem a :children (build-sensitive b)))
      (:action (make-instance 'action-area :command-name a
                                           :children (build-sensitive b)))
      (:brick (clim3:brick a b (build-sensitive c)))
      (:pile (clim3:pile (mapcar #'build-sensitive a))))))

(defun sensitivity-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:move :leave :context :commands :click))
       t))

(define-generator gen-sensitivity-operation () #'sensitivity-operation-p
  (frequency (3 (tuple :move (gen-integer-in 0 60) (gen-integer-in 0 60)))
             (1 (tuple :leave))
             (3 (tuple :context (gen-member nil 'integer 'string 'list)))
             (3 (tuple :commands (gen-member '() '(first-command) '(second-command)
                                             '(first-command second-command))))
             (3 (tuple :click))))

(defun reference-sensitive (zones context commands)
  (find-if (lambda (zone)
             (etypecase zone
               (gem-area (and context (typep (clim3:gem zone) context) t))
               (action-area (member (clim3:command-name zone) commands))))
           zones))

(defun nested-contexts (type)
  (loop for type in (if type (list type 'clim3:command) '(clim3:command))
        collect (make-instance 'clim3:input-context :type (clim3:ptype type)
                                                    :tag :accept)))

(defproperty sensitivity.follows-the-context
    ((descriptor (gen-sensitive))
     (operations (list (gen-sensitivity-operation))))
    (:suite :clim3.properties.sensitivity)
  (let ((*highlighted* '())
        (clim3-ext:*input-context* (nested-contexts nil))
        (context nil)
        (clim3-ext:*command-table* nil)
        (commands '())
        (position nil))
    (with-connected-zone (zone port entry '(:empty) 60 60)
      (setf (clim3:children zone) (build-sensitive descriptor))
      (clim3-framebuffer:update-entry entry)
      (dolist (operation operations)
        (destructuring-bind (kind &rest arguments) operation
          (flet ((expected ()
                   (reference-sensitive
                    (expected-zones zone 60 60 position)
                    context commands)))
            (ecase kind
              ((:move :leave)
               (setf position (apply-pointer-operation entry operation)))
              (:context
               (setf context (first arguments)
                     clim3-ext:*input-context* (nested-contexts context)))
              (:commands
               (setf commands (first arguments))
               (setf clim3-ext:*command-table*
                     (make-instance 'clim3:list-command-table :command-names commands)))
              (:click
               (let ((zone (expected))
                     (accepted
                       (catch :accept
                         (clim3-framebuffer:handle-button-press entry 1 0)
                         :nothing)))
                 (clim3-framebuffer:handle-button-release entry 1 0)
                 (classify (if zone :accepted :nothing))
                 (holds (equal accepted
                               (etypecase zone
                                 (null :nothing)
                                 (gem-area (clim3:gem zone))
                                 (action-area (clim3:action zone))))))))
            ;; The pointer is refreshed without being moved.
            (if (eq kind :context)
                (clim3-ext:refresh-pointer port)
                (clim3-framebuffer:update-entry entry))
            (let ((zone (expected)))
              (classify (if zone :highlighted :none))
              (holds (equal *highlighted* (and zone (list zone)))))))))
    (holds (null *highlighted*))))
