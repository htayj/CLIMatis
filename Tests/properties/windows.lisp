(cl:in-package #:clim3-properties)

;;; An application with several windows, on a script, against a model. A window of
;;; the model is a list of its zone, its title, its icon, and true if the
;;; application refuses to close it. The main window is the first one.

(defclass watched-zone (clim3:opaque)
  ()
  (:default-initargs :color (clim3:make-color 0.2 0.4 0.6)))

(defvar *closed-windows*)
(defvar *model-windows*)

(defmethod clim3:handle-event ((zone watched-zone) event)
  (holds (not (member (clim3:event-window event) *closed-windows*)))
  nil)

(defclass windowed-application (clim3:standard-application)
  ((main :initform (clim3:window (make-instance 'watched-zone) :title "Main")
         :reader windowed-main)
   (answers :initform 0 :accessor windowed-answers))
  (:default-initargs
   :command-table (clim3:make-command-table :commands '(window-ask clim3:quit))))

(clim3:define-command window-ask ((number integer))
  (declare (ignore number))
  (incf (windowed-answers clim3:*application*)))

(defmethod clim3:make-application-window ((application windowed-application))
  (windowed-main application))

(defmethod clim3:window-close-requested :around
    ((application windowed-application) window)
  (holds (eq application clim3:*application*))
  (let ((model (assoc window *model-windows*)))
    (holds model)
    (unless (fourth model)
      (call-next-method))))

(define-generator gen-window-title () #'stringp
  (gen-member "" "Main" "a" "Ångström – 窓"))

(define-generator gen-windows-operation () #'consp
  (frequency (4 (tuple :open (gen-boolean) (gen-window-title)))
             (3 (tuple :request (gen-natural)))
             (2 (tuple :close (gen-natural)))
             (3 (tuple :title (gen-natural) (gen-window-title)))
             (2 (tuple :icon (gen-natural) (gen-integer-in 0 3)))
             (2 (tuple :refuse (gen-natural)))
             (1 (tuple :reopen (gen-natural)))
             (2 (tuple :input (gen-natural)))
             (2 (tuple :late-input (gen-natural)))
             (2 (tuple :ask))
             (2 (tuple :answer))))

(defun test-icon (size)
  (if (zerop size)
      nil
      (make-array (list size size) :element-type '(unsigned-byte 32)
                                   :initial-element (+ #xff000000 size))))

(defun handle-posted-events (port)
  (loop while (clim3-framebuffer:call-posted-function port)))

(defun check-windows (port)
  (clim3-framebuffer:update-entries port)
  (let ((entries (clim3-framebuffer:zone-entries port)))
    (holds (null (test-port-problems port)))
    (holds (= (length entries) (length *model-windows*)))
    (loop for (window title icon) in *model-windows*
          for entry = (clim3-framebuffer:find-zone-entry port window)
          do (holds entry)
             (holds (equal (test-entry-title entry) title))
             (holds (equalp (test-entry-icon entry) icon)))
    (loop for window in *closed-windows*
          do (holds (null (clim3-ext:parent window))))))

(defun perform-windows-operation (application operation entries)
  "ENTRIES is a hash table with the last entry of every window."
  (let* ((port clim3:*port*)
         (asking-p (find-if (lambda (context)
                              (typep (clim3:input-context-type context)
                                     'clim3:integer-type))
                            clim3-ext:*input-context*)))
    (destructuring-bind (kind &optional a b) operation
      (classify (list kind (min 3 (length *model-windows*))))
      (flet ((selected ()
               (nth (mod a (length *model-windows*)) *model-windows*))
             (post (window &rest event)
               (clim3-ext:post-event
                port (list* (first event) (gethash window entries) (rest event))))
             (forget (model)
               (setf *model-windows* (remove model *model-windows* :test #'eq))
               (push (first model) *closed-windows*)))
        (ecase kind
          (:open
           (let* ((zone (make-instance 'watched-zone))
                  (window (clim3:open-window
                           application (if a (clim3:window zone :title b) zone))))
             (holds (typep window 'clim3:window))
             (setf *model-windows*
                   (append *model-windows* (list (list window (if a b nil) nil nil))))))
          (:reopen
           (when *closed-windows*
             (let ((window (nth (mod a (length *closed-windows*)) *closed-windows*)))
               (setf *closed-windows* (remove window *closed-windows*))
               (clim3:open-window application window)
               (setf *model-windows*
                     (append *model-windows*
                             (list (list window (clim3:title window)
                                         (clim3:icon window) nil)))))))
          (:request
           (let ((model (selected)))
             ;; Closing the main window ends the script of this property.
             (when (or (not (eq model (first *model-windows*))) (fourth model))
               (post (first model) :close)
               (unless (fourth model)
                 (forget model)
                 ;; The window can only be in the list after the request.
                 (push model *model-windows*)
                 (pop *closed-windows*)
                 (setf *model-windows* (append (rest *model-windows*) (list model)))
                 (handle-posted-events port)
                 (forget model))
               (handle-posted-events port))))
          (:close
           (let ((model (selected)))
             (unless (eq model (first *model-windows*))
               (clim3:close-window application (first model))
               (clim3:close-window application (first model))
               (forget model))))
          (:title
           (let ((model (selected)))
             (setf (clim3:title (first model)) b
                   (second model) b)))
          (:icon
           (let ((model (selected)))
             (setf (clim3:icon (first model)) (test-icon b)
                   (third model) (test-icon b))))
          (:refuse
           (let ((model (selected)))
             (setf (fourth model) (not (fourth model)))))
          (:input
           (post (first (selected)) :motion 3 3)
           (post (first (selected)) :key-press 97 0)
           (handle-posted-events port))
          (:late-input
           (when *closed-windows*
             (let ((window (nth (mod a (length *closed-windows*)) *closed-windows*)))
               (post window :button-press 1 0 3 3 1)
               (post window :close)
               (handle-posted-events port))))
          (:ask (unless asking-p (clim3:supply 'window-ask 'clim3:command)))
          (:answer (when asking-p (clim3:supply 1))))))))

(defproperty windows.agree-with-model
    ((operations (list (gen-windows-operation))))
    (:suite :clim3.properties.windows :cost :stateful)
  (let* ((application (make-instance 'windowed-application))
         (main (windowed-main application))
         (*model-windows* (list (list main "Main" nil nil)))
         (*closed-windows* '())
         (entries (make-hash-table :test #'eq))
         (asking-p nil)
         (answers 0))
    (flet ((note-entries ()
             (dolist (entry (clim3-framebuffer:zone-entries clim3:*port*))
               (setf (gethash (clim3-framebuffer:zone entry) entries) entry))))
      (let* ((steps (loop for operation in operations
                          collect (let ((operation operation))
                                    (lambda ()
                                      (note-entries)
                                      (check-windows clim3:*port*)
                                      (case (first operation)
                                        (:ask (setf asking-p t))
                                        ;; Requests about the main window
                                        ;; abandon the command.
                                        (:request
                                         (let ((model (nth (mod (second operation)
                                                                (length *model-windows*))
                                                           *model-windows*)))
                                           (when (and (eq model (first *model-windows*))
                                                      (fourth model))
                                             (setf asking-p nil))))
                                        (:answer (when asking-p
                                                   (setf asking-p nil)
                                                   (incf answers))))
                                      (perform-windows-operation
                                       application operation entries)))))
             (clim3:*port*
               (make-instance 'scripted-port
                :script (append steps
                                (list (lambda ()
                                        (note-entries)
                                        (check-windows clim3:*port*)
                                        (setf (fourth (first *model-windows*)) nil)
                                        (clim3-framebuffer:handle-close-request
                                         (gethash main entries))))))))
        (holds (null (clim3:run-application application :port clim3:*port*)))
        (holds (= (windowed-answers application) answers))
        (holds (null (clim3-framebuffer:zone-entries clim3:*port*)))
        (holds (null (test-port-problems clim3:*port*)))))))

(defproperty windows.attributes-are-only-sent-when-they-change
    ((titles (list (gen-window-title)))
     (resizes (list (gen-integer-in 1 80) :max-length 5)))
    (:suite :clim3.properties.windows)
  (let* ((port (make-instance 'test-port))
         (window (clim3:window (make-instance 'watched-zone))))
    (clim3:connect window port)
    (let ((entry (clim3-framebuffer:find-zone-entry port window))
          (expected 0)
          (presents nil))
      (holds (= (test-entry-attribute-updates entry) 0))
      (loop with previous = nil
            for title in titles
            do (unless (equal title previous)
                 (incf expected))
               (setf previous title)
               (setf (clim3:title window) title)
               (setf presents (test-port-present-count port))
               (clim3-framebuffer:update-entries port)
               (holds (= (test-port-present-count port) presents)))
      (dolist (size resizes)
        (set-test-entry-size entry size size)
        (clim3-framebuffer:update-entries port))
      (holds (= (test-entry-attribute-updates entry) expected)))))

;;; The window system has closed a window without asking, because no event loop
;;; was running.

(defproperty windows.come-back-if-the-application-refuses
    ((refused-p (gen-boolean)) (title (gen-window-title)))
    (:suite :clim3.properties.windows)
  (let* ((port (make-instance 'test-port))
         (window (clim3:window (make-instance 'watched-zone) :title title)))
    (clim3:connect window port)
    (let ((entry (clim3-framebuffer:find-zone-entry port window)))
      (clim3-framebuffer:destroy-zone-entry port entry)
      (clim3-ext:post-event port (list :closed entry))
      (with-simple-restart (abort "The window is closed.")
        (handler-bind ((clim3:close-requested
                         (lambda (condition)
                           (declare (ignore condition))
                           (when refused-p
                             (invoke-restart 'continue)))))
          (setf (test-entry-alive entry) nil)
          (clim3-framebuffer:call-posted-function port)))
      (clim3-framebuffer:update-entries port)
      (cond (refused-p
             (holds (null (test-port-problems port)))
             (holds (test-entry-alive entry))
             (holds (equal (test-entry-title entry) title))
             (holds (= (length (clim3-framebuffer:zone-entries port)) 1)))
            (t
             (holds (null (clim3-ext:parent window))))))))
