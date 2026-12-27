(cl:in-package #:clim3-properties)

;;; A command dialog can start with text and objects in the same argument.
(clim3:define-command asked-list ((a integer) (b (sequence :element integer)))
  (list a b))

(defproperty input-combinations.a-mixed-argument-keeps-its-characters
    ((first (gen-integer-in 0 99)) (last (gen-integer-in 0 99)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 600 :height 450)
    (let* ((elements (concatenate 'vector "(" (vector (clim3:buffer-object first 'integer))
                                  (format nil ", ~D)" last)))
           (given (list (cons 'a "2") (cons 'b elements)))
           (result (run-script
                    (list (lambda ()
                            (holds (equal (list first last) (clim3:field-value 'b)))
                            (clim3:finish-dialog)))
                    (lambda () (clim3-ext:accept-command 'asked-list :given given)))))
      (holds (equal result (list (list 'asked-list 2 (list first last))))))))

(define-regression input-combinations.a-mixed-argument-keeps-its-characters.last
  input-combinations.a-mixed-argument-keeps-its-characters 7 8)

(define-planted-defect input-combinations.only-the-objects-count
    (:suite :clim3.properties.input-combinations :function clim3-application::put-text-into-entry)
  (lambda (entry text)
    (call-original entry text)
    (unless (stringp text)
      (setf (clim3-application::entry-elements entry)
            (map 'simple-vector #'third (clim3-edit:text-extents text))))))

;;; The outer dialog can still be seen in another window.
(defproperty input-combinations.return-belongs-to-the-inner-dialog
    ((digit (gen-integer-in 2 9)) (return-p (gen-boolean)))
    (:suite :clim3.properties.input-combinations :cost :stateful)
  (with-edges (:width 650 :height 500)
    (setf (clim3-application::port clim3:*application*) clim3:*port*)
    (let* ((text nil)
           (result
             (run-script
              (list (lambda ()
                      (clim3:accepting-values (:place :window)
                        (clim3:field :inner 'string :default "inner")))
                    (lambda ()
                      (clim3-framebuffer:handle-text-input (edge-entry) (princ-to-string digit))
                      (when return-p (press-key #\Return))
                      (holds (equal "inner" (clim3:field-value :inner)))
                      (clim3:cancel-dialog))
                    (lambda ()
                      (settle)
                      (setf text (clim3-gadgets:value (picking-field)))
                      (holds (eql (parse-integer text) (clim3:field-value :outer)))
                      (clim3:finish-dialog)))
              (lambda () (clim3:accepting-values (:place :edge)
                           (clim3:field :outer 'integer :default 1))))))
      (holds (equal (princ-to-string digit) text))
      (holds (equal result (list (list :outer digit) t))))))

(define-regression input-combinations.return-belongs-to-the-inner-dialog.enter
  input-combinations.return-belongs-to-the-inner-dialog 9 t)
(define-regression input-combinations.return-belongs-to-the-inner-dialog.edit
  input-combinations.return-belongs-to-the-inner-dialog 9 nil)
