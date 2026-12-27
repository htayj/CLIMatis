(cl:in-package #:clim3-properties)

;;; Typed fields that an application puts into its own zones. What the field says about
;;; its object is what reading its contents gives, and the client hears of each object
;;; that the user has typed, once.

(defparameter *typed-field-types*
  `((integer 1 12 99)
    (typed-name ,@*typed-persons*)
    (typed-span (1 . 5) (2 . 2))
    ((or :types (integer typed-name)) 7 ,(fifth *typed-persons*) ,(sixth *typed-persons*))))

(defun typed-field-choice (index)
  (elt *typed-field-types* (mod index (length *typed-field-types*))))

(defun read-field-objects (field)
  "A list of the object that the contents of FIELD stand for, or NIL."
  (let ((reading (clim3-presentation::read-contents
                  (clim3-application::field-type field)
                  (clim3-gadgets:text-elements field))))
    (if (null (clim3-presentation::failure reading))
        (list (clim3-presentation::object reading))
        '())))

(defun field-contents (field)
  "The text, the places of the objects, the caret, and what is marked as wrong."
  (list (clim3-gadgets:value field)
        (rest (buffer-state (clim3-gadgets::buffer field)))
        (clim3-gadgets:caret-index field)
        (clim3-gadgets:wrong-range field)))

(defun field-step-p (step)
  (and (consp step)
       (member (first step) '(:type :key :give :give-back :change-type))
       t))

(define-generator gen-field-step () #'field-step-p
  (frequency (10 (tuple :type (gen-integer-in 0 (1- (length *typed-pieces*)))))
             (6 (tuple :key (gen-member '(#\Tab) '(#\Backspace) '(:left) '(:home) '(:end)
                                        '(#\z :control) '(#\k :control) '(#\Return))))
             (2 (tuple :give (gen-natural)))
             (4 (tuple :give-back))
             (1 (tuple :change-type (gen-integer-in 0 3)))))

(defproperty typed-fields.the-client-knows-the-object
    ((type (gen-integer-in 0 3)) (value (gen-integer-in -1 6))
     (steps (list (gen-field-step) :max-length 14)))
    (:suite :clim3.properties.typed-fields :cost :stateful)
  (let* ((choice (typed-field-choice type))
         (type (clim3:ptype (first choice)))
         (given (if (>= value 0) (list (elt (rest choice) (mod value (length (rest choice))))) '()))
         (told '())
         (entered '())
         (holder (clim3:wrap)))
    (labels ((make ()
               (apply #'clim3:typed-field type
                      :on-change (lambda (field object)
                                   (holds (equal (list object) (read-field-objects field)))
                                   (push object told)
                                   (setf given (list object)))
                      :on-activate (lambda (field object)
                                     (declare (ignore field))
                                     (push object entered))
                      (if given (list :value (first given)) '())))
             (field () (clim3:child holder)))
      (setf (clim3:child holder) (make))
      (with-window (entry holder 300 40)
        (clim3:focus (field))
        (holds (equal given (read-field-objects (field))))
        (dolist (step steps)
          (let* ((field (field))
                 (before (field-contents field))
                 (objects (read-field-objects field))
                 (given-before given))
            (setf told '() entered '())
            (destructuring-bind (kind &optional argument) step
              (ecase kind
                (:type (clim3-framebuffer:handle-text-input
                        entry (elt *typed-pieces* argument)))
                (:key (type-keystroke entry argument))
                (:give (let ((objects (rest choice)))
                         (setf given (list (elt objects (mod argument (length objects)))))
                         (clim3:update holder (make))))
                (:give-back (clim3:update holder (make)))
                (:change-type
                 (setf choice (typed-field-choice argument)
                       type (clim3:ptype (first choice))
                       given (list (second choice)))
                 (clim3:update holder (make)))))
            (clim3-framebuffer:update-entry entry)
            (holds (eq field (field)))
            (let ((now (read-field-objects field)))
              (classify (list (first step) (if now :right :wrong)))
              (holds (equal now (multiple-value-bind (object object-p)
                                    (clim3:typed-field-object field)
                                  (if object-p (list object) '()))))
              (ecase (first step)
                ((:type :key)
                 ;; Moving the caret does not tell the client anything.
                 (holds (equal told
                               (if (or (equal (first before) (clim3-gadgets:value field))
                                       (equal now objects))
                                   '()
                                   now))
                        "After ~S." step)
                 (holds (equal entered (if (equal step '(:key (#\Return))) now '()))))
                ((:give :change-type)
                 (holds (null told))
                 ;; What the client says again is not new, even if the text is wrong.
                 (if (equal given given-before)
                     (holds (equal (butlast before) (butlast (field-contents field))))
                     (holds (equal now given))))
                (:give-back
                 (holds (null told))
                 (holds (equal before (field-contents field))))))))))))

;;; Every object is in the field that is made for it, also one of two with the same name
;;; and one that has no parser.
(defproperty typed-fields.show-any-object ((type (gen-integer-in 0 3)) (value (gen-natural)))
    (:suite :clim3.properties.typed-fields)
  (let* ((choice (typed-field-choice type))
         (object (elt (rest choice) (mod value (length (rest choice)))))
         (field (clim3:typed-field (first choice) :value object)))
    (multiple-value-bind (found found-p) (clim3:typed-field-object field)
      (holds found-p)
      (holds (eql found object)))
    (holds (null (clim3-gadgets:wrong-range field)))))

(5am:test (typed-fields.refuse-other-objects :suite :clim3.properties.typed-fields)
  (5am:signals error (clim3:typed-field 'integer :value "one")))
