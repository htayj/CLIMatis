(cl:in-package #:clim3-properties)

;;; Exercise the Listener through its window, including acquisition and
;;; execution of commands.  Each string is a line followed by Return.

(defun listener-script (&rest events)
  (flet ((step-for (event)
           (if (stringp event)
               (lambda ()
                 (unless (zerop (length event))
                   (clim3-framebuffer:handle-text-input (typing-entry) event))
                 (type-keystroke (typing-entry) '(#\Return)))
               event)))
    (let ((port (make-instance 'scripted-port
                  :script (mapcar #'step-for (append events '("quit"))))))
      (holds (null (catch 'end-of-script (clim3-listener:listener :port port))))
      (holds (null (scripted-port-script port)))
      (holds (null (clim3-framebuffer:zone-entries port))))))

(defun listener-window ()
  (clim3-framebuffer:zone (typing-entry)))

(defun listener-transcript ()
  (first (zones-in 'clim3:transcript (clim3:find-pane 'clim3-listener::results))))

(defun listener-inspector ()
  (clim3-listener::inspector clim3:*application*))

(defun listener-text ()
  (clim3-ext:zone-copy-text (listener-transcript)))

(defun listener-presentations (zone)
  (zones-in 'clim3:presentation zone))

(defun press-listener-object (where object)
  (lambda ()
    (let ((zone (find object (listener-presentations (funcall where))
                      :key #'clim3:gem :test #'equal)))
      (holds (not (null zone)) "No presentation of ~S in ~S." object where)
      (multiple-value-bind (x y) (zone-origin zone)
        (clim3-framebuffer:handle-pointer-position (typing-entry) (+ x 2) (+ y 2)))
      (clim3-framebuffer:handle-button-press (typing-entry) 1 0))))

(defun release-listener-button ()
  (clim3-framebuffer:handle-button-release (typing-entry) 1 0))

(defun listener-type (text)
  (lambda () (clim3-framebuffer:handle-text-input (typing-entry) text)))

(defclass listener-record ()
  ((value :initarg :value) (empty)))

(defvar *listener-record*)

(defproperty listener.a-slot-keeps-its-object
    ((a (gen-integer-in 0 99)) (b (gen-integer-in 0 99)))
    (:suite :clim3.properties.listener :cost :window)
  (let* ((pair (cons a b))
         (*listener-record* (make-instance 'listener-record :value pair)))
    (listener-script
     "clim3-properties::*listener-record*"
     (press-listener-object #'listener-transcript *listener-record*)
     #'release-listener-button
     (lambda ()
       (let ((pane (listener-inspector)))
         (holds (search "<unbound>" (clim3-ext:zone-copy-text pane)))
         (holds (find pair (listener-presentations pane) :key #'clim3:gem))))
     (listener-type "(identity ")
     (press-listener-object #'listener-inspector pair)
     #'release-listener-button
     ")"
     (lambda ()
       (let ((result (car (last (listener-presentations (listener-transcript))))))
         (holds (eq pair (clim3:gem result)) "Transcript: ~A" (listener-text))))
     (press-listener-object #'listener-inspector pair)
     #'release-listener-button
     (lambda ()
       (holds (equal (list pair (class-of pair) a b)
                     (mapcar #'clim3:gem (listener-presentations (listener-inspector)))))))))

(defproperty listener.errors-do-not-end-the-session
    ((package (gen-member "cl" "cl-user" "clim3-properties"))
     (number (gen-integer-in 1 200)))
    (:suite :clim3.properties.listener :cost :window)
  (let ((caller *package*) (expected (find-package (string-upcase package))))
    (listener-script
     (format nil "set-package ~A" package)
     "(let ((*standard-output* (make-broadcast-stream))) (error \"trouble\"))"
     (format nil "(values *package* (+ ~D 1) nil)" number)
     (lambda ()
       (holds (search "Error: trouble" (listener-text)))
       (holds (search "set-package" (clim3-ext:zone-copy-text
                                     (clim3:find-pane 'clim3-listener::input))))
       (holds (not (search "set-package" (listener-text))))
       (holds (search (format nil "Package: ~A" (package-name expected))
                      (clim3-ext:zone-copy-text (listener-window))))
       (holds (equal (list expected (1+ number) nil)
                     (last (mapcar #'clim3:gem (listener-presentations (listener-transcript)))
                           3)))))
    (holds (eq caller *package*))))

(5am:test (listener.descriptions :suite :clim3.properties.listener)
  (flet ((check-object (object)
           (lambda ()
             (let ((pane (listener-inspector)))
               (5am:is (not (search "Error:" (listener-text))))
               (5am:is (equal object (clim3:gem (first (listener-presentations pane)))))))))
    (listener-script
     "describe-object (1 2 3)" (check-object '(1 2 3))
     "describe-function car" (check-object #'car)
     "describe-class integer" (check-object (find-class 'integer))
     "describe-package cl" (check-object (find-package '#:cl))
     "(in-package :clim3-properties)"
     "(symbol-package 'listener-record)"
     (lambda ()
       (5am:is (eq (find-package '#:clim3-properties)
                   (clim3:gem (car (last (listener-presentations (listener-transcript)))))))))))

(5am:test (listener.files-and-copy :suite :clim3.properties.listener)
  (let* ((directory (uiop:ensure-directory-pathname
                     (uiop:with-temporary-file (:pathname file) (namestring file))))
         (file (merge-pathnames "some text.txt" directory))
         (text (with-output-to-string (stream)
                 (loop for i from 1 to 80 do (format stream "Line ~D~%" i))))
         (clim3-port::*selections* nil))
    (ensure-directories-exist file)
    (unwind-protect
         (progn
           (with-open-file (stream file :direction :output) (write-string text stream))
           (listener-script
            (format nil "list-directory ~S" (namestring directory))
            (lambda ()
              (let* ((path (find (truename file) (listener-presentations (listener-transcript))
                                 :key #'clim3:gem :test #'equal))
                     (row (clim3-ext:parent path)))
                (5am:is (> (length (clim3-ext:paragraph-lines row 48)) 1))))
            (listener-type "show-file ")
            (press-listener-object #'listener-transcript (truename file))
            #'release-listener-button
            ""
            (lambda ()
              (let ((focus (clim3:focused-zone (listener-window)))
                    (surface (clim3-ext:parent (listener-transcript))))
                (5am:is (clim3:focus surface))
                (type-keystroke (typing-entry) '(#\a :meta))
                (type-keystroke (typing-entry) '(#\c :control))
                (5am:is (search text (clim3:clipboard-text clim3:*port*)))
                (clim3:focus focus))))
           (5am:is (string= text (uiop:read-file-string file))))
      (uiop:delete-directory-tree directory :validate t))))
