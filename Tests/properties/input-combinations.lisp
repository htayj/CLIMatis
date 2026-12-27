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
