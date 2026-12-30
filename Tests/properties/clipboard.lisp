(cl:in-package #:clim3-properties)

;;; The clipboard, on ports with and without a clipboard of the system. Contents
;;; are described by (:string . characters), (:object number) or (:nothing).

(defclass clipboard-port (test-port)
  ((texts :initarg :texts :reader clipboard-port-texts)))

(defmethod clim3-ext:system-clipboard-text ((port clipboard-port) selection)
  (gethash selection (clipboard-port-texts port)))

(defmethod (setf clim3-ext:system-clipboard-text) (text (port clipboard-port) selection)
  (setf (gethash selection (clipboard-port-texts port)) text))

(defstruct (copied-object (:print-function
                           (lambda (object stream depth)
                             (declare (ignore depth))
                             (format stream "object ~d" (copied-object-number object)))))
  number)

(defun contents-descriptor-p (descriptor)
  (and (consp descriptor) (member (first descriptor) '(:string :object :nothing)) t))

(define-generator gen-contents () #'contents-descriptor-p
  (frequency
   (4 (map (lambda (characters) (cons :string characters))
           ;; A surrogate is a character on SBCL but not on Clozure CL.
           (list (apply #'gen-member #\a #\b #\Space #\Newline
                        (remove nil (mapcar #'code-char '(0 #xe9 #x4e2d #x1f600 #xd800))))
                 :max-length 6)))
   (3 (tuple :object (gen-integer-in 0 3)))
   (1 (tuple :nothing))))

(defun build-contents (descriptor)
  (ecase (first descriptor)
    (:string (coerce (rest descriptor) 'string))
    (:object (make-copied-object :number (second descriptor)))
    (:nothing nil)))

(defun expected-clipboard-text (contents)
  (etypecase contents
    (null nil)
    (copied-object (format nil "object ~d" (copied-object-number contents)))
    (string contents)))

(defun check-clipboard (port selection contents)
  (multiple-value-bind (object kind) (clim3:clipboard port :selection selection)
    (holds (eq kind (etypecase contents
                      (null nil)
                      (string :text)
                      (copied-object :object))))
    (holds (if (stringp contents) (equal object contents) (eq object contents))))
  (holds (equal (clim3:clipboard-text port :selection selection)
                (expected-clipboard-text contents))))

(defun clear-clipboard (port)
  (setf (clim3:clipboard port) nil
        (clim3:clipboard port :selection :primary) nil))

(defun clipboard-operation-p (operation)
  (and (consp operation) (member (first operation) '(:copy :other-program)) t))

(define-generator gen-clipboard-operation () #'clipboard-operation-p
  (frequency (3 (tuple :copy (gen-member :clipboard :primary) (gen-integer-in 0 1)
                       (gen-contents)))
             (1 (tuple :other-program (gen-member :clipboard :primary)
                       (gen-member nil "" "x" "object 9")))))

(defproperty clipboard.has-what-was-copied-last
    ((system-p (gen-boolean))
     (operations (list (gen-clipboard-operation))))
    (:suite :clim3.properties.clipboard)
  (let* ((texts (make-hash-table))
         (ports (loop repeat 2
                      collect (if system-p
                                  (make-instance 'clipboard-port :texts texts)
                                  (make-instance 'test-port))))
         (model (list :clipboard nil :primary nil)))
    (clear-clipboard (first ports))
    (loop for (kind selection a b) in operations
          do (ecase kind
               (:copy
                (let ((contents (build-contents b)))
                  (setf (clim3:clipboard (nth a ports) :selection selection) contents
                        (getf model selection) contents)))
               (:other-program
                (when system-p
                  (classify :other-program)
                  (setf (gethash selection texts) a)
                  ;; An empty text can not be told from no text.
                  (unless (and (member a '(nil "") :test #'equal)
                               (stringp (getf model selection))
                               (string= "" (remove (code-char 0)
                                                   (getf model selection))))
                    (setf (getf model selection) (if (equal a "") nil a))))))
             (dolist (port ports)
               (check-clipboard port :clipboard (getf model :clipboard))
               (check-clipboard port :primary (getf model :primary))))
    (clear-clipboard (first ports))))
