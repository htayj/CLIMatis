(cl:in-package #:clim3-properties)

;;; What the application is told about the gestures that are possible, while the
;;; pointer moves and the requests change.

(defclass documented-application (probe-application)
  ((notes :initform '() :accessor application-notes)))

(defmethod clim3:note-pointer-documentation
    ((application documented-application) view entries)
  (declare (ignore view))
  (push entries (application-notes application)))

(defun prompted-contexts (type)
  (loop for type in (if type (list type 'clim3:command) '(clim3:command))
        collect (make-instance 'clim3:input-context
                               :type (clim3:ptype type) :tag :accept
                               :prompt (if (eq type 'clim3:command)
                                           nil
                                           (format nil "Give ~(~A~)" type)))))

(defun reference-documentation (zone contexts)
  "The gestures and names of the translators, or the prompt."
  (let* ((presentation (or zone clim3-presentation::*blank-area*))
         (applicable (clim3:applicable-translators presentation contexts))
         (gestures (remove-duplicates
                    (mapcar (lambda (entry)
                              (clim3:translator-gesture (car entry)))
                            applicable)
                    :from-end t)))
    (if applicable
        (loop for gesture in gestures
              collect (list gesture
                            (loop for (translator) in applicable
                                  for its-gesture = (clim3:translator-gesture translator)
                                  when (or (eq gesture its-gesture)
                                           (eq its-gesture t))
                                    return (clim3:translator-name translator))))
        (clim3:input-context-prompt (first contexts)))))

(defun abbreviate-documentation (documentation)
  (if (consp documentation)
      (loop for (gesture string translator) in documentation
            do (holds (stringp string))
            collect (list gesture (clim3:translator-name translator)))
      documentation))

(define-generator gen-documentation-operation () #'consp
  (frequency (4 (tuple :move (gen-integer-in 0 60) (gen-integer-in 0 60)))
             (1 (tuple :leave))
             (3 (tuple :context (gen-member nil 'integer 'string 'list)))
             (1 (tuple :nothing))))

(defproperty pointer-documentation.changes-are-noted-once
    ((descriptor (gen-sensitive))
     (specifications (list (gen-translator) :max-length 4))
     (operations (list (gen-documentation-operation))))
    (:suite :clim3.properties.pointer-documentation)
  (with-translators (specifications)
    (let* ((*highlighted* '())
           (clim3-ext:*command-table*
             (make-instance 'clim3:list-command-table
                            :command-names '(first-command)))
           (clim3-ext:*input-context* (prompted-contexts nil))
           (application (make-instance 'documented-application
                                       :command-table clim3-ext:*command-table*))
           (clim3:*application* application))
      (with-connected-zone (zone port entry '(:empty) 60 60)
        (setf (clim3:children zone) (build-sensitive descriptor))
        (clim3-framebuffer:update-entry entry)
        (let ((before (clim3:pointer-documentation))
              (prompt-before nil))
          (dolist (operation operations)
            (setf (application-notes application) '()
                  prompt-before (clim3:current-prompt))
            (case (first operation)
              ((:move :leave) (apply-pointer-operation entry operation))
              (:context
               (setf clim3-ext:*input-context*
                     (prompted-contexts (second operation)))))
            (clim3-framebuffer:update-entry entry)
            (let ((after (clim3:pointer-documentation)))
              (classify (cond ((consp after) :gestures) (after :prompt) (t :nothing)))
              (holds (equal (clim3:current-prompt)
                            (clim3:input-context-prompt
                             (first clim3-ext:*input-context*))))
              (holds (equal (abbreviate-documentation after)
                            (reference-documentation (first *highlighted*)
                                                     clim3-ext:*input-context*)))
              (holds (equal (application-notes application)
                            (if (and (equal before after)
                                     (equal prompt-before (clim3:current-prompt)))
                                '()
                                (list after))))
              (setf before after))))))))

;;; A gesture on the blank area, but not the wheel.
(5am:test (pointer-documentation.blank-area
           :suite :clim3.properties.pointer-documentation)
  (with-translators ('((clim3:blank-area integer t 0 t 5)))
    (let ((clim3-ext:*input-context* (nested-contexts 'integer)))
      (with-connected-zone (zone port entry '(:empty) 60 60)
        (clim3-framebuffer:handle-pointer-position entry 5 5)
        (flet ((supplied (function)
                 (catch :accept (funcall function) :nothing)))
          (5am:is (eql 5 (supplied (lambda ()
                                     (clim3-framebuffer:handle-button-press
                                      entry 1 0)))))
          (clim3-framebuffer:handle-button-release entry 1 0)
          (5am:is (eq :nothing (supplied (lambda ()
                                           (clim3-framebuffer:handle-scroll
                                            entry 0 1 0))))))))))

;;; An application that only handles events has no view.
(defclass viewless-application () ())

(5am:test (pointer-documentation.application-without-a-view
           :suite :clim3.properties.pointer-documentation)
  (let ((clim3:*application* (make-instance 'viewless-application)))
    (with-connected-zone (zone port entry '(:empty) 60 60)
      (clim3-framebuffer:handle-pointer-position entry 5 5)
      (5am:is (null (clim3:pointer-documentation))))
    (5am:is (string= "5" (clim3:present-to-string 5)))))

;;; Each port has a pointer of its own. Nobody says that a zone is gone when there is no
;;; port, so no zone is remembered then.
(defproperty pointer-documentation.each-port-has-its-own-state
    ((first (gen-member :port :other-port :no-port))
     (second (gen-member :port :other-port :no-port)))
    (:suite :clim3.properties.pointer-documentation)
  (let* ((clim3-ext:*input-context* '())
         (clim3-presentation::*state-without-port* nil)
         (ports (list :port (make-instance 'test-port)
                      :other-port (make-instance 'test-port) :no-port nil))
         (last-zones '()))
    (dolist (name (list first second))
      (let ((clim3:*port* (getf ports name)) (zone (clim3:brick 5 5)))
        (clim3-ext:note-sensitive-zone (list zone) zone '())
        (setf (getf last-zones name) zone)))
    (loop for (name port) on ports by #'cddr
          do (let ((clim3:*port* port))
               (holds (eq (clim3-presentation::pointed-zone
                           (clim3-presentation::pointer-state))
                          (if (null port) nil (getf last-zones name))))))))

(5am:test (pointer-documentation.a-command-is-called-by-its-label
           :suite :clim3.properties.pointer-documentation)
  (flet ((text (action)
           (clim3-presentation::document-result action (clim3:ptype 'clim3:command))))
    (5am:is (string= "First Command" (text 'first-command)))
    (5am:is (string= "First Command" (text '(first-command clim3:?))))
    (5am:is (string= "First Command 5" (text '(first-command 5 clim3:?))))
    (5am:is (string= "First Command ? 5" (text '(first-command clim3:? 5))))
    (5am:is (= 60 (length (text (list 'first-command (make-string 80))))))
    ;; What the user would type is the same as before.
    (5am:is (string= "first-command 5" (clim3:present-to-string
                                        '(first-command 5) 'clim3:command)))))
