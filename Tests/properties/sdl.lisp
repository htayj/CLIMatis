(cl:in-package #:clim3-properties)

;;; A driver with an SDL queue but no display. Replace only the calls out
;;; to SDL and the handoff to its thread. The real translator, mailbox,
;;; focus and text handlers run on test windows.
(defclass input-test-port (test-port clim3-sdl::sdl-port)
  ((video-driver :initform "wayland" :accessor input-video-driver)
   (calls :initform '() :accessor input-calls)))

(defmethod clim3-ext:set-text-input ((port input-test-port) window kind area)
  (clim3-sdl::post-text-input port window kind area nil))

(defclass input-test-entry (test-entry clim3-sdl::sdl-zone-entry) ())

(defmethod clim3-framebuffer:present-damage
    ((port input-test-port) (entry input-test-entry) pixels damage)
  (declare (ignore damage))
  (clim3-framebuffer:present port entry pixels))

(defmethod clim3-framebuffer:make-zone-entry :around ((port input-test-port) zone)
  (let* ((entry (change-class (call-next-method) 'input-test-entry))
         (windows (clim3-sdl::driver-windows clim3-sdl::*driver*))
         (id (1+ (hash-table-count windows))))
    (setf (clim3-sdl::native entry)
          (clim3-sdl::make-native-window :id id :pointer id :entry entry
                                         :mailbox (clim3-ext:event-queue port))
          (gethash id windows) (clim3-sdl::native entry))
    entry))

(defun call-with-input-driver (function)
  (let* ((driver (clim3-sdl::make-driver :wake-type #x8000))
         (clim3-sdl::*driver* driver)
         (port (make-instance 'input-test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (active '())
         (pending '())
         (wrapped '()))
    (labels ((replace-call (name replacement)
               (wrap-function name 'input-test
                              (lambda (original &rest args)
                                (if (eq clim3-sdl::*driver* driver)
                                    (apply replacement args)
                                    (apply original args))))
               (push name wrapped))
             (read-event (event count action first last)
               (cond ((and (= action 1) (zerop count)) (length pending))
                     ((= action 1)
                      (loop for write in pending
                            do (funcall write event)
                            when (<= first (clim3-sdl::event-type event) last) return 1
                            finally (return 0)))
                     ((null pending) 0)
                     (t (funcall (pop pending) event) 1)))
             (enqueue (writer) (setf pending (append pending (list writer))))
             (drain ()
               (clim3-sdl::with-zeroed-event (event)
                 (loop while (plusp (read-event event 1 2 0 65535))
                       do (clim3-sdl::translate-event driver event)))))
      (unwind-protect
           (progn
             (replace-call 'clim3-sdl::sdl-peep-events #'read-event)
             (replace-call 'clim3-sdl::post-to-driver (lambda (f) (funcall f driver)))
             (replace-call 'clim3-sdl::sdl-push-event
                           (lambda (event)
                             (let ((type (clim3-sdl::event-type event)))
                               (enqueue (lambda (next)
                                          (setf (cffi:mem-ref next :uint32 0) type
                                                (cffi:mem-ref next :uint32 16) 0))))
                             t))
             (replace-call 'clim3-sdl::sdl-start-text-input
                           (lambda (window)
                             (push :start (input-calls port))
                             (pushnew window active) t))
             (replace-call 'clim3-sdl::sdl-create-properties (lambda () (list nil)))
             (replace-call 'clim3-sdl::sdl-destroy-properties (constantly nil))
             (replace-call 'clim3-sdl::sdl-set-number-property
                           (lambda (props name value)
                             (declare (ignore name)) (setf (car props) value)))
             (replace-call 'clim3-sdl::sdl-start-text-input-with-properties
                           (lambda (window props)
                             (push (car props) (input-calls port))
                             (pushnew window active) t))
             (replace-call 'clim3-sdl::sdl-stop-text-input
                           (lambda (window)
                             (push :stop (input-calls port))
                             (setf active (remove window active)) t))
             (replace-call 'clim3-sdl::sdl-set-text-input-area (constantly t))
             (replace-call 'clim3-sdl::sdl-text-input-active
                           (lambda (window) (member window active)))
             (replace-call 'clim3-sdl::sdl-clear-composition
                           (lambda (window)
                             (declare (ignore window))
                             (push :clear (input-calls port))
                             (equal (input-video-driver port) "x11")))
             (replace-call 'clim3-sdl::sdl-get-current-video-driver
                           (lambda () (input-video-driver port)))
             (replace-call 'clim3-sdl::sdl-get-key-from-scancode (constantly 97))
             (funcall function port #'enqueue #'drain))
        (unwind-protect (clim3:destroy-port port)
          (dolist (name wrapped) (unwrap-function name 'input-test)))))))

;;; PROCESS-EVENTS can stop part way through a batch.
(defun finish-input (port)
  (holds (loop repeat 20 thereis (zerop (clim3:process-events port)))))

(defun input-event-writer (entry type &optional text repeat-p (modifiers 0))
  (lambda (event)
    (loop for i below clim3-sdl::+event-size+ do (setf (cffi:mem-aref event :uint8 i) 0))
    (setf (cffi:mem-ref event :uint32 0) type
          (cffi:mem-ref event :uint32 16)
          (clim3-sdl::native-window-id (clim3-sdl::native entry)))
    (if text
        (setf (cffi:mem-ref event :pointer 24) text)
        (setf (cffi:mem-ref event :int 24) 4
              (cffi:mem-ref event :uint32 28) 97
              (cffi:mem-ref event :uint16 32) modifiers
              (cffi:mem-ref event :uint8 37) (if repeat-p 1 0)))))

(defproperty sdl.a-press-keeps-the-state-in-which-it-was-pumped
    ((way (gen-member :start :stop :repeat :modified :wake :after)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (let ((field (clim3-gadgets:text-field)))
       (clim3:connect field port)
       (clim3:focus field)
       (let ((entry (clim3-framebuffer:find-zone-entry port field)))
         (cffi:with-foreign-string (a "a")
           (when (member way '(:stop :after))
             (clim3-sdl::post-text-input port field t nil nil))
           (funcall enqueue (input-event-writer entry clim3-sdl::+event-key-down+))
           (when (member way '(:stop :after))
             (funcall enqueue (input-event-writer entry clim3-sdl::+event-text-input+ a)))
           (clim3-sdl::post-text-input port field (not (eq way :stop)) nil nil)
           (when (member way '(:repeat :modified :wake))
             (funcall enqueue (input-event-writer entry clim3-sdl::+event-key-down+ nil t)))
           (when (eq way :wake) (clim3-sdl::wake clim3-sdl::*driver*))
           (when (member way '(:modified :wake))
             (funcall enqueue (input-event-writer entry clim3-sdl::+event-text-input+ a)))
           (funcall enqueue (input-event-writer entry clim3-sdl::+event-key-up+))
           (funcall drain)
           (finish-input port)
           (holds (string= (clim3-gadgets:value field)
                           (if (member way '(:repeat :modified :wake)) "aa" "a")))))))))

;;; A command in the batch submits work for the next batch, just before
;;; a text transition consumes the queued wake events. No sleep is needed.
(defproperty sdl.a-drain-leaves-one-wake-for-the-next-batch
    ((more (gen-integer-in 1 4)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (declare (ignore enqueue))
     (let ((driver clim3-sdl::*driver*) (field (clim3-gadgets:text-field)) (done 0))
       (clim3:connect field port)
       (clim3-sdl::submit-command
        driver (lambda (d)
                 (loop repeat more
                       do (clim3-sdl::submit-command d (lambda (d)
                                                         (declare (ignore d))
                                                         (incf done))))))
       (clim3-sdl::submit-command
        driver (lambda (d) (declare (ignore d))
                 (clim3-sdl::post-text-input port field t nil nil)))
       (funcall drain)
       (clim3-sdl::run-commands driver)
       (holds (zerop done))
       (holds (= more (length (clim3-sdl::driver-commands driver))))
       (holds (= 1 (clim3-sdl::sdl-peep-events (cffi:null-pointer) 0 1 0 #xffff)))
       (clim3-sdl::with-zeroed-event (event)
         (holds (= 1 (clim3-sdl::sdl-peep-events event 1 2 0 #xffff)))
         (holds (= (clim3-sdl::event-type event) (clim3-sdl::driver-wake-type driver))))
       (clim3-sdl::run-commands driver)
       (holds (= more done))))))

(defproperty sdl.a-cancellation-reaches-the-input-method
    ((backend (gen-member "wayland" "x11")) (hidden-p (gen-boolean))
     (sequence (gen-member nil :open :ended :preedit-commit :commit-preedit)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (setf (input-video-driver port) backend)
     (let* ((old (clim3-gadgets:text-field :hidden-p hidden-p))
            (new (clim3-gadgets:text-field :hidden-p hidden-p))
            (root (clim3:vbox* old new)))
       (clim3:connect root port)
       (clim3:focus old)
       (finish-input port)
       (let ((entry (clim3-framebuffer:find-zone-entry port root)))
         (flet ((send (type string)
                  (cffi:with-foreign-string (text string)
                    (funcall enqueue (input-event-writer entry type text))
                    (funcall drain))))
           (when (eq sequence :commit-preedit)
             (send clim3-sdl::+event-text-input+ "a"))
           (when sequence (send clim3-sdl::+event-text-editing+ "n"))
           (when (member sequence '(:ended :preedit-commit))
             (send clim3-sdl::+event-text-input+ "a"))
           (when (eq sequence :ended)
             (send clim3-sdl::+event-text-editing+ ""))))
       (finish-input port)
       (setf (input-calls port) nil)
       (clim3:focus new)
       (finish-input port)
       (holds (equal (reverse (input-calls port))
                     (cond ((equal backend "x11") '(:clear))
                           ((member sequence '(nil :ended)) '())
                           (hidden-p (list :stop clim3-sdl::+text-input-type-password-hidden+))
                           (t '(:stop :start)))))))))

(defproperty sdl.a-removed-read-only-field-is-forgotten
    ((initial (gen-member "" "abc")))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (declare (ignore enqueue drain))
     (let* ((field (clim3-gadgets:text-field :value initial :editable-p nil))
            (root (clim3:wrap field)))
       (clim3:connect root port)
       (clim3:focus field)
       (finish-input port)
       (setf (clim3:child root) nil)
       (finish-input port)
       (let ((entry (clim3-framebuffer:find-zone-entry port root)))
         (holds (null (clim3-sdl::text-address entry)))
         (holds (null (clim3-sdl::native-window-text-address (clim3-sdl::native entry)))))))))

(defproperty sdl.a-commit-is-not-a-command-but-a-key-can-be
    ((way (gen-member :read-only :no-focus :new-focus :accent :compose)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (let* ((old (clim3-gadgets:text-field))
            (new (clim3-gadgets:text-field))
            (root (clim3:vbox* old new))
            (*noted-keys* '())
            (clim3:*key-handler* (make-instance 'noting-key-handler)))
       (clim3:connect root port)
       (clim3:focus old)
       (finish-input port)
       (let ((entry (clim3-framebuffer:find-zone-entry port root))
             (text (case way (:accent "é") (:compose "æ") (:read-only "日本") (t "a"))))
         (case way
           (:read-only (setf (clim3-gadgets::editable-p old) nil))
           ((:no-focus :new-focus) (setf (clim3:focused-zone root) nil))
           (t (clim3-ext:post-event port (list :call entry
                                               (lambda () (type-keystroke entry '(#\Tab)))))))
         (unless (eq way :read-only)
           (funcall enqueue (input-event-writer entry clim3-sdl::+event-key-down+))
           (funcall drain))
         (when (eq way :new-focus)
           (clim3-ext:post-event port (list :call entry (lambda () (clim3:focus new)))))
         (cffi:with-foreign-string (string text :encoding :utf-8)
           (funcall enqueue (input-event-writer entry clim3-sdl::+event-text-input+ string))
           (funcall drain))
         ;; A display update would already have stopped text input and
         ;; retired the address. Dispatch the commit before that update.
         (when (eq way :read-only)
           (clim3-framebuffer::handle-next-event port))
         (finish-input port)
         (holds (string= "" (clim3-gadgets:value old)))
         (holds (string= (if (member way '(:read-only :no-focus)) "" text)
                         (clim3-gadgets:value new)))
         (holds (equal *noted-keys* (if (eq way :no-focus) '(97) '()))))))))

;;; Reading one event adds another. Only the original prefix may pass
;;; through the translator, and no client code runs during the transition.
(defproperty sdl.the-drain-is-bounded-by-the-pumped-prefix
    ((count (gen-integer-in 1 6)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (let ((field (clim3-gadgets:text-field))
           (seen '()))
       (clim3:connect field port)
       (clim3:focus field)
       (let* ((entry (clim3-framebuffer:find-zone-entry port field))
              (press (input-event-writer entry clim3-sdl::+event-key-down+)))
         (loop for i below count
               do (let ((n i))
                    (funcall enqueue (lambda (event)
                                       (push n seen)
                                       (funcall enqueue (lambda (next)
                                                          (push :later seen)
                                                          (funcall press next)))
                                       (funcall press event)))))
         (clim3-sdl::post-text-input port field t nil nil)
         (holds (equal seen (loop for i downfrom (1- count) to 0 collect i)))
         (holds (string= "" (clim3-gadgets:value field)))
         (funcall drain)
         (finish-input port)
         (holds (string= (make-string count :initial-element #\a)
                         (clim3-gadgets:value field))))))))

(defproperty sdl.a-commit-belongs-to-the-field-that-was-composing
    ((way (gen-member :queued :pumped :read-only :removed :preedit :back)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (let* ((old (clim3-gadgets:text-field))
            (new (clim3-gadgets:text-field :value "abc"))
            (holder (clim3:wrap old))
            (root (clim3:vbox* holder new))
            (other (clim3-gadgets:text-field)))
       (clim3:connect root port)
       (clim3:connect other port)
       (clim3:focus old)
       (clim3:focus other)
       (let ((entry (clim3-framebuffer:find-zone-entry port root))
             (second (clim3-framebuffer:find-zone-entry port other)))
         (cffi:with-foreign-string (text "日本" :encoding :utf-8)
           (funcall enqueue (input-event-writer entry
                              (if (member way '(:preedit :back))
                                  clim3-sdl::+event-text-editing+
                                  clim3-sdl::+event-text-input+) text))
           (funcall enqueue (input-event-writer second clim3-sdl::+event-text-input+ text))
           (unless (eq way :pumped) (funcall drain))
           (clim3:focus new)
           (type-keystroke entry (first (command-keystrokes :select-all)))
           (holds (not (null (clim3-gadgets::selection new))))
           (when (eq way :removed) (setf (clim3:children holder) nil))
           (when (eq way :back) (clim3:focus old))
           (when (eq way :read-only) (setf (clim3-gadgets::editable-p old) nil))
           (let ((caret (clim3-gadgets::caret-position new))
                 (selection (clim3-gadgets::selection new)))
             (funcall drain)
             (finish-input port)
             (holds (eq (clim3:focused-zone root) (if (eq way :back) old new)))
             (holds (equal caret (clim3-gadgets::caret-position new)))
             (holds (equal selection (clim3-gadgets::selection new)))
             (holds (string= "日本" (clim3-gadgets:value other)))
             (holds (string= "abc" (clim3-gadgets:value new)))
             (holds (null (clim3-gadgets::composition new)))
             (holds (null (clim3-gadgets::composition old)))
             (holds (string= (if (member way '(:queued :pumped)) "日本" "")
                             (clim3-gadgets:value old))))))))))

;;; A command on a letter moves focus, but does not insert that letter.
(defclass input-command-field (clim3-gadgets:text-field) ())
(defmethod clim3:handle-event ((field input-command-field) (event clim3:key-press-event))
  (clim3:focus-next (clim3-ext:root-zone field))
  t)

(defproperty sdl.the-text-of-a-key-goes-where-the-key-went
    ((way (gen-member :tab :click :between :both :command :removed)))
    (:suite :clim3.properties.sdl)
  (call-with-input-driver
   (lambda (port enqueue drain)
     (let* ((old (clim3-gadgets:text-field))
            (new (clim3-gadgets:text-field))
            (holder (clim3:wrap old))
            (root (clim3:vbox* holder new))
            (other (clim3-gadgets:text-field)))
       (when (eq way :command) (change-class old 'input-command-field))
       (clim3:connect root port)
       (clim3:connect other port)
       (clim3:focus old)
       (clim3:focus other)
       (let ((entry (clim3-framebuffer:find-zone-entry port root))
             (second (clim3-framebuffer:find-zone-entry port other)))
         (clim3-sdl::post-text-input port root t nil nil)
         (cffi:with-foreign-string (a "a")
           (flet ((press (modifiers)
                    (funcall enqueue (input-event-writer entry clim3-sdl::+event-key-down+
                                                         nil nil modifiers)))
                  (text (whose)
                    (funcall enqueue (input-event-writer whose clim3-sdl::+event-text-input+ a))))
             (case way
               (:both (press 0) (text entry))
               ((:between :removed) (press 0))
               (:command (press clim3-sdl::+mod-gui+)))
             (funcall drain)
             (unless (eq way :command)
               (clim3-ext:post-event
                port (list :call entry
                           (lambda ()
                             (case way
                               (:click
                                (multiple-value-bind (x y) (zone-origin new)
                                  (clim3-framebuffer:handle-pointer-position entry (+ x 5) (+ y 5))
                                  (clim3-framebuffer:handle-button-press entry 1 0)
                                  (clim3-framebuffer:handle-button-release entry 1 0)))
                               ((:between :removed)
                                (clim3:focus new)
                                (when (eq way :removed) (setf (clim3:children holder) nil)))
                               (t (type-keystroke entry '(#\Tab))))))))
             (when (member way '(:tab :click :both)) (press 0))
             (text second)
             (text entry)
             (funcall drain)
             (finish-input port)
             (holds (eq (clim3:focused-zone root) new))
             (holds (string= "a" (clim3-gadgets:value other)))
             (holds (string= (if (member way '(:both :between)) "a" "")
                             (clim3-gadgets:value old)))
             (holds (string= (if (member way '(:tab :click :both)) "a" "")
                             (clim3-gadgets:value new))))))))))

;;; Properties of the SDL backend with real windows. They need a display, so
;;; scripts/properties runs them under a headless compositor.

(defun sdl-skip-reason ()
  (flet ((set-p (name)
           (let ((value (uiop:getenv name)))
             (and value (string/= value "")))))
    (cond ((not (or (set-p "WAYLAND_DISPLAY") (set-p "DISPLAY")))
           "there is no display")
          ((not (ignore-errors (clim3-sdl::load-sdl-library)))
           "the SDL library is not available"))))

(defun sdl-settle (port &optional (quiet-rounds 3))
  "Handle events until none has arrived for a while."
  (loop with quiet = 0
        repeat 200
        until (>= quiet quiet-rounds)
        do (if (zerop (clim3:process-events port :timeout 1/50))
               (incf quiet)
               (setf quiet 0))))

(defun driver-backtrace ()
  "What the driver thread is doing, as a string."
  (let ((thread (find "CLIM3 SDL driver" (bt:all-threads)
                      :key #'bt:thread-name :test #'equal))
        (text nil))
    (when thread
      (bt:interrupt-thread
       thread
       (lambda ()
         (setf text (with-output-to-string (stream)
                      (sb-debug:print-backtrace :stream stream :count 40)))))
      (loop repeat 500 until text do (sleep 1/100)))
    (or text "There is no answer from the driver thread.")))

(defmacro with-driver-diagnosis (() &body body)
  "If the driver does not answer during BODY, or BODY takes too long, show where
the driver and this thread are."
  `(handler-bind (((or clim3-sdl:driver-unresponsive time-limit-exceeded)
                    (lambda (condition)
                      (format t "~&DRIVER-UNRESPONSIVE ~A~%~A~%~A~%This thread:~%"
                              condition (clim3-sdl::describe-activity)
                              (driver-backtrace))
                      (sb-debug:print-backtrace :stream *standard-output* :count 40)
                      (terpri))))
     ,@body))

(defmacro with-sdl-window ((zone port entry descriptor) &body body)
  `(with-zone-registry ()
     (let* ((,port (clim3:make-port :sdl))
            (,zone (build-zone (list :slot ,descriptor)))
            (clim3:*port* ,port)
            (clim3:*key-handler* clim3:*null-key-handler*)
            (clim3:*button-handler* clim3:*null-button-handler*))
       (with-driver-diagnosis ()
         (clim3:connect ,zone ,port)
         (let ((,entry (clim3-framebuffer:find-zone-entry ,port ,zone)))
           (declare (ignorable ,entry))
           (unwind-protect (progn (sdl-settle ,port) ,@body)
             (clim3:disconnect ,zone ,port)))))))

;;; Exercise SDL's own type filter and the SDL port's SET-TEXT-INPUT,
;;; independently of the simulated queue above.
(defproperty sdl.the-real-queue-skips-wakes-but-not-keys
    ((another-key-p (gen-boolean)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry '(:brick 60 60 (:empty)))
    (let ((native (clim3-sdl::native entry)))
      (holds
       (eq (not another-key-p)
           (clim3-sdl::call-in-driver
            (lambda (driver)
              (flet ((send (type)
                       (clim3-sdl::with-zeroed-event (event)
                         (setf (cffi:mem-ref event :uint32 0) type
                               (cffi:mem-ref event :uint32 16)
                               (clim3-sdl::native-window-id native))
                         (unless (clim3-sdl::sdl-push-event event)
                           (clim3-sdl::sdl-failure "SDL_PushEvent")))))
                (clim3-sdl::drain-input-events driver)
                (clim3-sdl::wake driver)
                (when another-key-p (send clim3-sdl::+event-key-up+))
                (send clim3-sdl::+event-text-input+)
                (clim3-sdl::queued-text-p native)))))))))

(defproperty sdl.the-port-releases-an-inactive-address
    ((initial (gen-member "" "abc")))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (let* ((port (clim3:make-port :sdl))
         (clim3:*port* port)
         (field (clim3-gadgets:text-field :value initial :editable-p nil))
         (holder (clim3:wrap field))
         (root (clim3:window holder)))
    (unwind-protect
         (progn
           (clim3:connect root port)
           (clim3:focus field)
           (sdl-settle port)
           (setf (clim3:child holder) nil)
           (sdl-settle port)
           (let ((entry (clim3-framebuffer:find-zone-entry port root)))
             (holds (null (clim3-sdl::text-address entry)))
             (holds (null (clim3-sdl::call-in-driver
                           (lambda (driver)
                             (declare (ignore driver))
                             (clim3-sdl::native-window-text-address
                              (clim3-sdl::native entry))))))))
      (clim3:destroy-port port))))

(defun sdl-window-difference (zone port entry)
  "NIL if the window shows what the reference renderer paints."
  (let ((width (clim3-framebuffer:width entry))
        (height (clim3-framebuffer:height entry)))
    (or (first-difference (shown-pixels entry) (reference-render zone width height))
        (first-difference (clim3-sdl:read-window-pixels zone port)
                          (shown-pixels entry)))))

(defun sdl-statistic (name)
  "A statistic of the driver, 0 if it has not been started."
  (getf (clim3-sdl:driver-statistics) name 0))

(defun sdl-errors ()
  (sdl-statistic :errors))

(defproperty sdl.window-shows-the-hierarchy
    ((descriptor (gen-zone)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (let ((errors (sdl-errors)))
    (with-sdl-window (zone port entry (list :brick 60 60 descriptor))
      (holds (null (sdl-window-difference zone port entry))))
    (holds (eql (sdl-errors) errors))))

(defproperty sdl.window-follows-resizing
    ((descriptor (gen-zone))
     (sizes (list (tuple (gen-integer-in 1 200) (gen-integer-in 1 200))
                  :max-length 4)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry (list :brick 60 60 descriptor))
    (loop for (width height) in sizes
          do (clim3-sdl:resize-window zone port width height)
             (sdl-settle port)
             (classify (if (and (= width (clim3-framebuffer:width entry))
                                (= height (clim3-framebuffer:height entry)))
                           :size-granted
                           :size-not-granted))
             (holds (null (sdl-window-difference zone port entry))))))

(defproperty sdl.window-follows-the-hierarchy
    ((descriptor (gen-zone))
     (operations (list (frequency
                        (4 (tuple :set-slot (gen-natural) (chain () (gen-zone 2))))
                        (1 (tuple :clear-slot (gen-natural)))
                        (3 (tuple :place (gen-natural) (gen-integer-in -30 70)
                                  (gen-integer-in -30 70))))
                       :max-length 6)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry (list :brick 60 60 descriptor))
    (let ((state (make-window-state :zone zone :port port :entry entry)))
      (dolist (operation operations)
        (apply-window-operation state operation)
        (clim3:process-events port)
        (holds (null (sdl-window-difference zone port entry)))))))

(defun compositor-titles ()
  "The titles of the windows that the compositor has."
  (loop with tree = (uiop:run-program '("swaymsg" "-r" "-t" "get_tree")
                                      :output 'string :external-format :utf-8)
        with start = 0
        for position = (search "\"name\": \"" tree :start2 start)
        while position
        collect (subseq tree (+ position 9)
                        (setf start (position #\" tree :start (+ position 9))))))

(defproperty sdl.titles-reach-the-compositor
    ((titles (list (gen-member "one" "two" "Ångström 窓" nil) :min-length 1 :max-length 3))
     (icon-size (gen-integer-in 0 20)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-zone-registry ()
    (let* ((port (clim3:make-port :sdl))
           (clim3:*port* port)
           (errors (sdl-errors))
           (window (clim3:window (build-zone '(:brick 40 40 (:opaque 0)))
                                 :title "first" :icon (test-icon icon-size))))
      (with-driver-diagnosis ()
        (clim3:connect window port)
        (unwind-protect
             (progn
               (sdl-settle port)
               (holds (member "first" (compositor-titles) :test #'string=))
               (dolist (title titles)
                 (setf (clim3:title window) title)
                 (sdl-settle port)
                 (holds (member (or title "CLIM3") (compositor-titles)
                                :test #'string=)))
               (holds (eql (sdl-errors) errors)))
          (clim3:disconnect window port))))))

;;; The driver closes a window by itself if no event loop is running.

(defproperty sdl.a-window-that-is-wanted-comes-back
    ((descriptor (gen-zone)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry (list :brick 60 60 descriptor))
    (let ((windows (sdl-statistic :windows)))
      (setf (clim3-framebuffer::last-poll port) 0)
      (clim3-sdl:inject-event zone port :close)
      (loop repeat 200
            until (< (sdl-statistic :windows) windows)
            do (sleep 1/100))
      (holds (= (sdl-statistic :windows) (1- windows)))
      (handler-bind ((clim3:close-requested
                       (lambda (condition)
                         (declare (ignore condition))
                         (invoke-restart 'continue))))
        (sdl-settle port))
      (holds (= (sdl-statistic :windows) windows))
      (holds (null (sdl-window-difference zone port entry))))))

(5am:def-test sdl.a-window-that-comes-back-accepts-text (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (clim3:with-port (port :sdl)
        (let* ((field (clim3-gadgets:text-field))
               (root (clim3:window field)))
          (clim3:connect root port)
          (clim3:focus field)
          (sdl-settle port)
          (let* ((entry (clim3-framebuffer:find-zone-entry port root))
                 (native (clim3-sdl::native entry))
                 (before (multiple-value-list (clim3-sdl::window-text-input root port))))
            (5am:is-true (first before))
            (setf (clim3-framebuffer::last-poll port) 0)
            (clim3-sdl:inject-event root port :close)
            (loop repeat 200 while (clim3-sdl::native-window-alive-p native)
                  do (sleep 1/100))
            (5am:is-false (clim3-sdl::native-window-alive-p native))
            (handler-bind ((clim3:close-requested
                             (lambda (condition)
                               (declare (ignore condition))
                               (invoke-restart 'continue))))
              (sdl-settle port))
            (5am:is (not (eq native (clim3-sdl::native entry))))
            (5am:is (equal before (multiple-value-list
                                  (clim3-sdl::window-text-input root port)))))))))

;;; The driver has just opened the window, and the caller is interrupted before it knows.
(defproperty sdl.window-of-an-interrupted-caller-is-closed
    ((reopening-p (gen-boolean)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (let ((port (clim3:make-port :sdl))
        (root (clim3:brick 40 40 (clim3:opaque (clim3:make-color 0 0 1))))
        (windows (sdl-statistic :windows))
        (opened (sb-thread:make-semaphore))
        (continue (sb-thread:make-semaphore)))
    (when reopening-p
      (clim3:connect root port)
      (sdl-settle port)
      (setf (clim3-framebuffer::last-poll port) 0)
      (clim3-sdl:inject-event root port :close)
      (loop repeat 200
            until (= (sdl-statistic :windows) windows)
            do (sleep 1/100)))
    (call-with-replaced
     'clim3-sdl::create-native-window
     (lambda (original &rest arguments)
       (multiple-value-prog1 (apply original arguments)
         (sb-thread:signal-semaphore opened)
         (sb-thread:wait-on-semaphore continue :timeout 10)))
     (lambda ()
       (let ((caller (bt:make-thread
                      (lambda ()
                        (catch 'left
                          (handler-bind ((clim3:close-requested
                                           (lambda (condition)
                                             (declare (ignore condition))
                                             (invoke-restart 'continue))))
                            (if reopening-p
                                (clim3:process-events port)
                                (clim3:connect root port)))
                          :not-interrupted))
                      :name "interrupted caller")))
         (holds (sb-thread:wait-on-semaphore opened :timeout 10))
         (bt:interrupt-thread caller (lambda () (throw 'left :interrupted)))
         (holds (eq (bt:join-thread caller) :interrupted))
         (sb-thread:signal-semaphore continue))))
    ;; The driver has done everything that it was asked to do before this.
    (clim3-sdl::call-in-driver #'identity)
    (holds (= (sdl-statistic :windows) windows))
    (clim3:disconnect root port)
    (holds (= (sdl-statistic :windows) windows))))

(defproperty sdl.windows-are-released
    ((descriptors (list (gen-zone 1) :max-length 3))
     (order (list (gen-natural) :max-length 3)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-zone-registry ()
    (let* ((port (clim3:make-port :sdl))
           (clim3:*port* port)
           (windows (sdl-statistic :windows))
           (errors (sdl-errors))
           (zones (loop for descriptor in descriptors
                        collect (build-zone (list :brick 40 40 descriptor)))))
      (unwind-protect
           (progn
             (dolist (zone zones)
               (clim3:connect zone port))
             (sdl-settle port 1)
             (holds (= (sdl-statistic :windows)
                       (+ windows (length zones))))
             (dolist (index order)
               (when zones
                 (clim3:disconnect (nth (mod index (length zones)) zones) port))))
        (dolist (zone zones)
          (clim3:disconnect zone port)))
      (holds (= (sdl-statistic :windows) windows))
      (holds (eql (sdl-errors) errors)))))

;;; Every event of SDL gives one event object with the same contents.

(defun sdl-event-p (event)
  (and (consp event)
       (member (first event) '(:motion :button-press :button-release :key-press
                               :key-release :wheel))
       t))

(define-generator gen-sdl-event () #'sdl-event-p
  (frequency
   (2 (tuple :motion (gen-integer-in 0 59) (gen-integer-in 0 59)))
   (2 (tuple :button-press (gen-integer-in 1 5) (gen-integer-in 1 3)
             (gen-integer-in 0 59) (gen-integer-in 0 59)))
   (2 (tuple :button-release (gen-integer-in 1 5) (gen-integer-in 1 3)
             (gen-integer-in 0 59) (gen-integer-in 0 59)))
   (1 (tuple :key-press (gen-integer-in 4 29) (gen-boolean)))
   (1 (tuple :key-release (gen-integer-in 4 29)))
   (3 (tuple :wheel (gen-integer-in -8 8) (gen-integer-in -8 8)))))

(defun inject-sdl-event (zone port event)
  (destructuring-bind (kind a &optional b hpos vpos) event
    (ecase kind
      (:motion (clim3-sdl:inject-event zone port kind :hpos a :vpos b))
      ((:button-press :button-release)
       (clim3-sdl:inject-event zone port kind :button a :click-count b
                                              :hpos hpos :vpos vpos))
      (:key-press (clim3-sdl:inject-event zone port kind :scancode a :repeat-p b))
      (:key-release (clim3-sdl:inject-event zone port kind :scancode a))
      ;; Quarters of a step.
      (:wheel (clim3-sdl:inject-event zone port kind
                                      :horizontal-ticks (/ a 4) :ticks (/ b 4)
                                      :hpos 1 :vpos 1)))))

(defun sdl-event-contents (event)
  (flet ((button () (parse-integer (symbol-name (clim3:event-button event)) :start 7))
         (place () (list (clim3:event-hpos event) (clim3:event-vpos event)))
         (scancode () (+ 4 (- (char-code (first (clim3:event-keystroke event)))
                              (char-code #\a)))))
    (etypecase event
      (clim3:motion-event '())
      (clim3:button-event
       (list* (if (typep event 'clim3:button-press-event) :button-press :button-release)
              (let ((button (button))) (if (> button 3) (- button 4) button))
              (clim3:event-click-count event) (place)))
      (clim3:key-press-event
       (list :key-press (scancode) (clim3:event-repeat-p event)))
      (clim3:key-release-event (list :key-release (scancode)))
      (clim3:scroll-event
       (list :wheel (* 4 (clim3:event-dx event)) (* -4 (clim3:event-dy event))))
      ((or clim3:window-event clim3:capture-lost-event) '()))))

(defun expected-sdl-events (events)
  "EVENTS without motion, and without the releases that no press precedes."
  (let ((down '()))
    (loop for event in events
          for (kind button) = event
          when (ecase kind
                 (:motion nil)
                 (:button-press (pushnew button down))
                 (:button-release (prog1 down (setf down (remove button down))))
                 ((:key-press :key-release :wheel) t))
            collect event)))

(defproperty sdl.events-keep-their-contents
    ((events (list (gen-sdl-event))))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
    (setf *zone-log* '())
    (dolist (event events)
      (inject-sdl-event zone port event))
    ;; The return key marks the end.  The escape key is not reported while a
    ;; button is down.
    (clim3-sdl:inject-event zone port :key-press :scancode 40)
    (flet ((logged () (mapcar #'second (logged-events *zone-log*))))
      (progv '(clim3:*application*) (list (make-instance 'recording-application))
        (loop repeat 250
              until (find-if (lambda (event)
                               (and (typep event 'clim3:key-press-event)
                                    (equal (clim3:event-keystroke event) '(#\Return))))
                             (logged))
              do (clim3:process-events port :timeout 1/50)))
      (holds (equalp (delete '() (mapcar #'sdl-event-contents (butlast (logged))))
                     (expected-sdl-events events))))))

;;; Input. Events are pushed onto the queue of SDL and must come out of the
;;; event loop in the same order, with only pointer motion left out.

(defun sdl-input-p (input)
  (and (consp input)
       (member (first input) '(:motion :button-press :button-release :key-press
                               :key-release :wheel))
       t))

(define-generator gen-sdl-input () #'sdl-input-p
  (frequency
   (5 (tuple :motion (gen-integer-in 0 59) (gen-integer-in 0 59)))
   (2 (tuple :button-press (gen-integer-in 1 3)))
   (2 (tuple :button-release (gen-integer-in 1 3)))
   (2 (tuple :key-press (gen-integer-in 4 29)))
   (2 (tuple :key-release (gen-integer-in 4 29)))
   (1 (tuple :wheel (gen-member 1 -1 2 -3)))))

(defun expected-sdl-log (inputs)
  "What the handlers record for INPUTS, oldest first, pointer motion left out."
  (flet ((letter (scancode)
           (list (code-char (+ (char-code #\a) (- scancode 4))))))
    (loop for (kind argument) in inputs
          append (ecase kind
                   (:motion '())
                   ((:button-press :button-release)
                    (list (list kind (clim3-sdl:decode-button argument 0))))
                   ((:key-press :key-release)
                    (list (list kind (letter argument))))
                   (:wheel
                    (loop with button = (if (plusp argument) '(:button-4) '(:button-5))
                          repeat (abs argument)
                          collect (list :button-press button)
                          collect (list :button-release button)))))))

(defproperty sdl.input-arrives-in-order
    ((inputs (list (gen-sdl-input))))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry '(:brick 60 60 (:pile ((:opaque 3) (:motion 0)))))
    (let ((clim3:*key-handler* (make-instance 'recording-key-handler))
          (clim3:*button-handler* (make-instance 'recording-button-handler))
          (last-motion nil))
      (setf *zone-log* '())
      (dolist (input inputs)
        (destructuring-bind (kind &rest arguments) input
          (ecase kind
            (:motion
             (setf last-motion arguments)
             (clim3-sdl:inject-event zone port :motion :hpos (first arguments)
                                                       :vpos (second arguments)))
            ((:button-press :button-release)
             (clim3-sdl:inject-event zone port kind :button (first arguments)
                                                    :hpos (or (first last-motion) 0)
                                                    :vpos (or (second last-motion) 0)))
            ((:key-press :key-release)
             (clim3-sdl:inject-event zone port kind :scancode (first arguments)))
            (:wheel
             (clim3-sdl:inject-event zone port :wheel :ticks (first arguments)
                                                      :hpos (or (first last-motion) 0)
                                                      :vpos (or (second last-motion) 0))))))
      ;; The escape key marks the end.
      (clim3-sdl:inject-event zone port :key-press :scancode 41)
      (loop repeat 250
            until (equal (first *zone-log*) '(:key-press (#\Escape)))
            do (clim3:process-events port :timeout 1/50))
      (let* ((log (reverse *zone-log*))
             (motions (remove :motion log :key #'first :test-not #'eq)))
        (holds (equal (remove :motion log :key #'first)
                      (append (expected-sdl-log inputs) '((:key-press (#\Escape))))))
        (when last-motion
          (holds (equal (rest (rest (first (last motions)))) last-motion)))))))

;;; The key Hyper.

(defun injected-key-p (operation)
  (and (consp operation) (member (first operation) '(:hyper :key :click :wheel)) t))

(define-generator gen-injected-key () #'injected-key-p
  (frequency (3 (tuple :hyper (gen-integer-in 0 1) (gen-boolean)))
             (1 (tuple :key))
             (1 (tuple :click))
             (1 (tuple :wheel))))

(defun run-until-return (port)
  "Handle events until the return key has been reported to the application, and
return all events, oldest first."
  (flet ((logged () (mapcar #'second (logged-events *zone-log*))))
    (progv '(clim3:*application*) (list (make-instance 'recording-application))
      (loop repeat 250
            until (find-if (lambda (event)
                             (and (typep event 'clim3:key-press-event)
                                  (eql (first (clim3:event-keystroke event)) #\Return)))
                           (logged))
            do (clim3:process-events port :timeout 1/50)))
    (logged)))

(defproperty sdl.every-event-knows-about-hyper
    ((operations (list (gen-injected-key))))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
    (setf *zone-log* '())
    (let ((down '())
          (expected '()))
      (flet ((inject (kind &rest arguments)
               (apply #'clim3-sdl:inject-event zone port kind arguments))
             (expect (kind)
               (push (cons kind (if down '(:hyper) '())) expected))
             (hyper (side down-p)
               (setf down (if down-p (adjoin side down) (remove side down)))
               ;; The scancodes of Caps Lock and of the right Control key.
               (clim3-sdl:inject-event zone port (if down-p :key-press :key-release)
                                       :key (+ #x20000006 side)
                                       :scancode (nth side '(57 228)))))
        (loop for (kind side down-p) in operations
              do (ecase kind
                   (:hyper (hyper side down-p))
                   (:key (inject :key-press :scancode 4)
                    (expect #\a))
                   (:click (inject :button-press)
                    (inject :button-release)
                    (expect :button-press)
                    (expect :button-release))
                   (:wheel (inject :wheel)
                    (expect :wheel))))
        (loop for side in (copy-list down)
              do (hyper side nil))
        (inject :key-press :scancode 40))
      (holds (equal (loop for event in (run-until-return port)
                          for contents
                            = (typecase event
                                (clim3:key-press-event (clim3:event-keystroke event))
                                (clim3:button-press-event
                                 (cons :button-press (clim3:event-modifiers event)))
                                (clim3:button-release-event
                                 (cons :button-release (clim3:event-modifiers event)))
                                (clim3:scroll-event
                                 (cons :wheel (clim3:event-modifiers event))))
                          when contents collect contents)
                    (append (reverse expected) '((#\Return))))))))

;;; What SDL makes of a real keymap.

(defparameter *virtual-keys*
  '((#\a 30) (#\2 3) (:home 71) (:f1 59) (#\Tab 15) (:left 105)))

(defun wait-for-focus (port zone)
  (loop repeat 250
        until (clim3-ext:window-focused-p port zone)
        do (clim3:process-events port :timeout 1/50))
  (clim3-ext:window-focused-p port zone))

(defun virtual-hyper (keysym modifier)
  "The symbols of a keymap in which Caps Lock is KEYSYM, and sets MODIFIER."
  (format nil "replace key <CAPS> { [ ~A ] }; modifier_map ~A { <CAPS> };"
          keysym modifier))

(defun tap-virtual-key (keyboard code)
  (send-virtual-key keyboard code t)
  (send-virtual-key keyboard code nil))

(defun pressed-keystrokes (events)
  (loop for event in events
        when (and (typep event 'clim3:key-press-event) (clim3:event-keystroke event))
          collect it))

;;; If text input is active, a character comes as text, which nobody accepts
;;; here, so that it is reported as a key after all. A key that is reported twice
;;; would have put its character into a text field.

(defproperty sdl.hyper-of-a-real-keymap
    ((keysym (gen-member "Hyper_L" "Hyper_R"))
     (modifier (gen-member "Mod2" "Mod3" "Mod4"))
     (text-p (gen-boolean))
     (keys (list (tuple (gen-integer-in 0 5) (gen-boolean)) :max-length 8)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (screen-skip-reason))
  (with-virtual-keyboard (keyboard (virtual-hyper keysym modifier))
    (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
      (holds (wait-for-focus port zone))
      (when text-p
        (clim3-ext:set-text-input port zone :text '(0 0 1 1))
        (sdl-settle port))
      (setf *zone-log* '())
      (loop with mask = (ash 1 (cdr (assoc modifier '(("Mod2" . 4) ("Mod3" . 5)
                                                       ("Mod4" . 6))
                                           :test #'string=)))
            for (number hyper-p) in keys
            for code = (second (nth number *virtual-keys*))
            do (when hyper-p (send-virtual-key keyboard 58 t mask))
               (tap-virtual-key keyboard code)
               (when hyper-p (send-virtual-key keyboard 58 nil 0)))
      (tap-virtual-key keyboard 28)
      (holds (equal (pressed-keystrokes (run-until-return port))
                    (append (loop for (number hyper-p) in keys
                                  collect (cons (first (nth number *virtual-keys*))
                                                (if hyper-p '(:hyper) '())))
                            '((#\Return))))))))

;;; The keypad.

(defparameter *keypad-codes* '(82 79 80 81 75 76 77 71 72 73 83)
  "The codes of evdev for the keys in the order of KEYPAD-KEYSTROKE.")

(defproperty sdl.keypad-of-a-real-keymap
    ((text-p (gen-boolean))
     (keys (list (tuple (gen-integer-in 0 10) (gen-boolean) (gen-boolean))
                 :max-length 8)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (screen-skip-reason))
  (with-virtual-keyboard (keyboard "")
    (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
      (holds (wait-for-focus port zone))
      (when text-p
        (clim3-ext:set-text-input port zone :text '(0 0 1 1))
        (sdl-settle port))
      (setf *zone-log* '())
      (loop for (number num-lock-p shift-p) in keys
            for locked = (if num-lock-p 16 0)
            do (send-virtual-modifiers keyboard 0 locked)
               (when shift-p
                 (send-virtual-key keyboard 42 t)
                 (send-virtual-modifiers keyboard 1 locked))
               (tap-virtual-key keyboard (nth number *keypad-codes*))
               (when shift-p
                 (send-virtual-key keyboard 42 nil)
                 (send-virtual-modifiers keyboard 0 locked)))
      (send-virtual-modifiers keyboard 0)
      (tap-virtual-key keyboard 28)
      (holds (equal (pressed-keystrokes (run-until-return port))
                    (append (loop for (number num-lock-p shift-p) in keys
                                  for keystroke
                                    ;; The text of a digit says nothing about Shift.
                                    = (keypad-keystroke
                                       number num-lock-p
                                       (if (and shift-p (not (and text-p num-lock-p)))
                                           '(:shift)
                                           '()))
                                  when keystroke collect keystroke)
                            '((#\Return))))))))

;;; Caps Lock. The numbers of a modifier are the code of evdev for its key and its bit.

(defparameter *virtual-modifiers*
  '((:control 29 4) (:meta 56 8) (:super 125 64)))

(defproperty sdl.caps-lock-of-a-real-keymap
    ((text-p (gen-boolean))
     (keys (list (tuple (gen-member :none :none :control :meta :super)
                        (gen-boolean) (gen-boolean))
                 :max-length 8)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (screen-skip-reason))
  (with-virtual-keyboard (keyboard "")
    (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
      (holds (wait-for-focus port zone))
      (when text-p
        (clim3-ext:set-text-input port zone :text '(0 0 1 1))
        (sdl-settle port))
      (setf *zone-log* '())
      (loop for (name shift-p caps-lock-p) in keys
            for (code bit) = (rest (assoc name *virtual-modifiers*))
            for locked = (if caps-lock-p 2 0)
            for shift = (if shift-p 1 0)
            do (send-virtual-modifiers keyboard 0 locked)
               (when shift-p
                 (send-virtual-key keyboard 42 t)
                 (send-virtual-modifiers keyboard shift locked))
               (when code
                 (send-virtual-key keyboard code t)
                 (send-virtual-modifiers keyboard (logior shift bit) locked))
               (tap-virtual-key keyboard 44)
               (when code
                 (send-virtual-key keyboard code nil)
                 (send-virtual-modifiers keyboard shift locked))
               (when shift-p
                 (send-virtual-key keyboard 42 nil)
                 (send-virtual-modifiers keyboard 0 locked)))
      (send-virtual-modifiers keyboard 0)
      (tap-virtual-key keyboard 28)
      (holds (equal (pressed-keystrokes (run-until-return port))
                    (append (loop for (name shift-p caps-lock-p) in keys
                                  for typed-p = (eq name :none)
                                  collect (cond ((not typed-p)
                                                 (list (if shift-p #\Z #\z) name))
                                                ((not (eq shift-p caps-lock-p))
                                                 '(#\Z))
                                                ;; For SDL, Shift does not turn Caps
                                                ;; Lock around, but the text is right.
                                                ((and shift-p (not text-p))
                                                 '(#\Z))
                                                (t
                                                 '(#\z))))
                            '((#\Return))))))))

(5am:def-test sdl.keypad-in-a-text-field (:suite :clim3.properties.sdl)
  (if (screen-skip-reason)
      (5am:skip (screen-skip-reason))
      (with-virtual-keyboard (keyboard "")
        (let* ((field (clim3-gadgets:text-field :value "ab"))
               (port (clim3:make-port :sdl))
               (clim3:*port* port))
          (with-driver-diagnosis ()
            (clim3:connect field port)
            (unwind-protect
                 (progn
                   (5am:is-true (wait-for-focus port field))
                   (clim3:focus field)
                   (sdl-settle port)
                   ;; Home, 7, right, 8, Home, Delete.
                   (loop for (code locked) in '((71 0) (71 16) (77 0) (72 16) (71 0)
                                                (83 0))
                         do (send-virtual-modifiers keyboard 0 locked)
                            (tap-virtual-key keyboard code))
                   (send-virtual-modifiers keyboard 0)
                   (sdl-settle port 10)
                   (5am:is (string= "a8b" (clim3-gadgets:value field))))
              (clim3:disconnect field port)))))))

(5am:def-test sdl.super-gives-no-text (:suite :clim3.properties.sdl)
  (if (screen-skip-reason)
      (5am:skip (screen-skip-reason))
      (with-virtual-keyboard (keyboard "")
        (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
          (5am:is-true (wait-for-focus port zone))
          (clim3-ext:set-text-input port zone :text '(0 0 1 1))
          (sdl-settle port)
          (setf *zone-log* '())
          (send-virtual-key keyboard 125 t 64)
          (tap-virtual-key keyboard 30)
          (send-virtual-key keyboard 125 nil 0)
          (tap-virtual-key keyboard 30)
          (tap-virtual-key keyboard 28)
          (5am:is (equal '((#\a :super) (#\a) (#\Return))
                         (pressed-keystrokes (run-until-return port))))))))

;;; The key is released while another window has the focus, or while there is no
;;; window any more.
(5am:def-test sdl.hyper-does-not-stay-down (:suite :clim3.properties.sdl)
  (if (screen-skip-reason)
      (5am:skip (screen-skip-reason))
      (with-virtual-keyboard (keyboard (virtual-hyper "Hyper_L" "Mod2"))
        (flet ((keystrokes (port)
                 (setf *zone-log* '())
                 (tap-virtual-key keyboard 30)
                 (tap-virtual-key keyboard 28)
                 (pressed-keystrokes (run-until-return port))))
          (let ((contents '(:area 0 :all :all (:brick 60 60 (:empty)))))
            (with-sdl-window (zone port entry contents)
              (5am:is-true (wait-for-focus port zone))
              (send-virtual-key keyboard 58 t 16)
              (5am:is (equal '((#\a :hyper) (#\Return :hyper)) (keystrokes port)))
              (with-sdl-window (other other-port other-entry contents)
                (5am:is-true (wait-for-focus other-port other))
                (send-virtual-key keyboard 58 nil 0)
                (5am:is (equal '((#\a) (#\Return)) (keystrokes other-port))))
              (sdl-settle port)
              (5am:is-true (wait-for-focus port zone))
              (5am:is (equal '((#\a) (#\Return)) (keystrokes port)))
              (send-virtual-key keyboard 58 t 16)
              (5am:is (equal '((#\a :hyper) (#\Return :hyper)) (keystrokes port))))
            (send-virtual-key keyboard 58 nil 0)
            (with-sdl-window (zone port entry contents)
              (5am:is-true (wait-for-focus port zone))
              (5am:is (equal '((#\a) (#\Return)) (keystrokes port)))))))))

;;; The entire process is stopped while the driver executes a command, for
;;; longer than the driver may take to answer.
(5am:def-test sdl.stopped-process-is-not-an-unresponsive-driver
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (let ((clim3-sdl::*command-timeout* 3/2)
            (shell (uiop:launch-program
                    (format nil "sleep 0.3; kill -STOP ~d; sleep 3; kill -CONT ~:*~d"
                            (sb-posix:getpid)))))
        (unwind-protect
             (5am:is (eq :done
                         (clim3-sdl::call-in-driver
                          (lambda (driver)
                            (declare (ignore driver))
                            (loop repeat 10 do (sleep 1/10))
                            :done))))
          (uiop:wait-process shell)))))

;;; A driver that does not answer can not be examined later, so the error says
;;; what it was doing.
(5am:def-test sdl.unresponsive-driver-says-what-it-does
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (let* ((clim3-sdl::*command-timeout* 1/2)
             (backtrace nil)
             (message (handler-case
                          (handler-bind
                              ((clim3-sdl:driver-unresponsive
                                 (lambda (condition)
                                   (declare (ignore condition))
                                   (setf backtrace (driver-backtrace)))))
                            (clim3-sdl::call-in-driver
                             (lambda (driver)
                               (declare (ignore driver))
                               (sleep 2))))
                        (clim3-sdl:driver-unresponsive (condition)
                          (princ-to-string condition)))))
        (5am:is (search "it has been executing (LAMBDA (DRIVER)" message))
        (5am:is (search "SLEEP" backtrace)))))

;;; The debugger may be active for as long as the user likes after the driver
;;; was too slow, and the driver must go on meanwhile.
(5am:def-test sdl.driver-goes-on-while-its-slowness-is-reported
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (let ((clim3-sdl::*command-timeout* 1/2)
            (went-on-p nil))
        (handler-case
            (handler-bind
                ((clim3-sdl:driver-unresponsive
                   (lambda (condition)
                     (declare (ignore condition))
                     (clim3-sdl::post-to-driver
                      (lambda (driver)
                        (declare (ignore driver))
                        (setf went-on-p t)))
                     (loop repeat 100 until went-on-p do (sleep 1/20)))))
              (clim3-sdl::call-in-driver
               (lambda (driver)
                 (declare (ignore driver))
                 (sleep 3/2))))
          (clim3-sdl:driver-unresponsive () nil))
        (5am:is-true went-on-p))))

;;; SDL locks its queue of events while it adds one.  A thread that leaves SDL
;;; with a non-local exit then would keep that lock for ever.
(5am:def-test sdl.aborted-callers-do-not-stop-the-driver
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (let ((inside-p nil)
            (stop-p nil)
            (aborted 0)
            (answered-p nil))
        (clim3-sdl::call-in-driver #'identity)
        (let ((caller (bt:make-thread
                       (lambda ()
                         (loop until stop-p
                               do (catch 'aborted
                                    (setf inside-p t)
                                    (loop until stop-p
                                          do (clim3-sdl::post-to-driver #'identity))
                                    (setf inside-p nil))))
                       :name "aborted caller")))
          (loop repeat 1500
                do (sb-thread:interrupt-thread
                    caller
                    (lambda ()
                      (when inside-p
                        (setf inside-p nil)
                        (incf aborted)
                        (throw 'aborted nil))))
                   (sleep 1/2000))
          (setf stop-p t))
        (bt:make-thread
         (lambda ()
           (setf answered-p (clim3-sdl::call-in-driver (constantly t))))
         :name "caller after the aborted one")
        (loop repeat 200 until answered-p do (sleep 1/20))
        (5am:is (> aborted 100))
        (5am:is-true answered-p))))

(5am:def-test sdl.aborted-injections-do-not-stop-the-driver
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (with-sdl-window (zone port entry '(:brick 80 60 (:empty)))
        (let* ((inside-p nil) (stop-p nil) (aborted 0) (answered-p nil)
               (caller (bt:make-thread
                        (lambda ()
                          (loop until stop-p
                                do (catch 'aborted
                                     (setf inside-p t)
                                     ;; The queue of SDL can get full.
                                     (loop until stop-p
                                           do (handler-case
                                                  (clim3-sdl:inject-event
                                                   zone port :motion :hpos 1 :vpos 1)
                                                (clim3-sdl:sdl-error ()
                                                  (sleep 1/100))))
                                     (setf inside-p nil))))
                        :name "aborted caller of INJECT-EVENT")))
          (loop repeat 1000
                do (sb-thread:interrupt-thread
                    caller
                    (lambda ()
                      (when inside-p
                        (setf inside-p nil)
                        (incf aborted)
                        (throw 'aborted nil))))
                   (sleep 1/2000))
          (setf stop-p t)
          (bt:make-thread
           (lambda ()
             (setf answered-p (clim3-sdl::call-in-driver (constantly t))))
           :name "caller after the aborted injections")
          (loop repeat 200 until answered-p do (sleep 1/20))
          (5am:is (> aborted 100))
          (5am:is-true answered-p)))))

(defproperty sdl.every-cursor-can-be-shown
    ((names (list (gen-member :default :text :pointer :wait :progress :crosshair :move
                              :not-allowed :ew-resize :ns-resize :nwse-resize
                              :nesw-resize :unknown))))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-driver-diagnosis ()
    (let ((port (clim3:make-port :sdl))
          (errors (sdl-errors)))
      (dolist (name names)
        (clim3-ext:set-cursor port nil name)
        (holds (clim3-sdl::call-in-driver
                (lambda (driver)
                  (cffi:pointer-eq
                   (clim3-sdl::sdl-get-cursor)
                   (clim3-sdl::find-native-cursor driver name))))))
      (holds (eql (sdl-errors) errors)))))

(defproperty sdl.clipboard-keeps-what-is-copied
    ((selection (gen-member :clipboard :primary))
     (descriptors (list (gen-contents) :max-length 3)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-sdl-window (zone port entry '(:brick 20 20 (:empty)))
    (dolist (descriptor descriptors)
      (let ((contents (build-contents descriptor)))
        (setf (clim3:clipboard port :selection selection) contents)
        (check-clipboard port selection contents)
        (when contents
          (holds (equal (clim3-ext:system-clipboard-text port selection)
                        (clim3-port::transferable-text contents))))
        (clim3-sdl::call-in-driver
         (lambda (driver)
           (declare (ignore driver))
           (clim3-sdl::write-selection selection "from elsewhere")))
        (check-clipboard port selection "from elsewhere")))
    (clear-clipboard port)))

;;; What is on the screen. The compositor makes a picture of it.

(defun screen-skip-reason ()
  (or (sdl-skip-reason)
      (when (string= (or (uiop:getenv "SWAYSOCK") "") "")
        "the compositor is not the one of scripts/headless")))

(defun screen-pixels (left top width height)
  "The pixels of a part of the screen."
  (let* ((bytes (uiop:run-program
                 (list "grim" "-t" "ppm" "-g"
                       (format nil "~D,~D ~Dx~D" left top width height) "-")
                 :element-type '(unsigned-byte 8)
                 :output (lambda (stream)
                           (alexandria:read-stream-content-into-byte-vector stream))))
         (start (- (length bytes) (* 3 width height)))
         (pixels (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (index (* width height) pixels)
      (setf (row-major-aref pixels index)
            (loop with pixel = 0
                  for offset from (+ start (* 3 index)) repeat 3
                  do (setf pixel (+ (* 256 pixel) (aref bytes offset)))
                  finally (return pixel))))))

(defun move-window-to-corner ()
  (uiop:run-program '("swaymsg" "[app_id=\"clim3\"] move absolute position 0 0")))

(defun screen-difference (pixels)
  "NIL if the screen shows PIXELS in its corner, possibly after a while."
  (destructuring-bind (height width) (array-dimensions pixels)
    (loop with end = (+ (wall-now) 3)
          for difference = (first-difference (screen-pixels 0 0 width height) pixels)
          while (and difference (< (wall-now) end))
          do (sleep 1/50)
          finally (return difference))))

(defun native-of (entry)
  (clim3-sdl::native entry))

(defun call-with-sdl-window (entry function)
  (clim3-sdl::call-in-driver
   (lambda (driver)
     (declare (ignore driver))
     (funcall function (clim3-sdl::native-window-pointer (native-of entry))))))

(defun screen-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:present :resize :hide :show :expose :pause))
       t))

(define-generator gen-screen-operation () #'screen-operation-p
  (frequency
   (8 (tuple :present (gen-integer-in 1 200)))
   (2 (tuple :resize (gen-integer-in 60 200) (gen-integer-in 60 200)))
   (1 (tuple :hide))
   (2 (tuple :show))
   (1 (tuple :expose))
   (2 (tuple :pause (gen-integer-in 0 30)))))

(defproperty sdl.screen-shows-the-last-pixels
    ((operations (list (gen-screen-operation) :max-length 25)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (screen-skip-reason))
  (let ((errors (sdl-errors)))
    (with-sdl-window (zone port entry '(:brick 90 70 (:opaque 1)))
      (loop with (width height) = '(90 70)
            for (kind a b) in operations
            do (ecase kind
                 (:present
                  (clim3-framebuffer:present port entry (numbered-pixels a width height)))
                 (:resize (setf width a height b)
                  (clim3-sdl:resize-window zone port a b))
                 (:hide (call-with-sdl-window entry #'clim3-sdl::sdl-hide-window))
                 (:show (call-with-sdl-window entry #'clim3-sdl::sdl-show-window))
                 (:expose (clim3-sdl:inject-event zone port :exposed))
                 (:pause (sleep (/ a 1000)))))
      (call-with-sdl-window entry #'clim3-sdl::sdl-show-window)
      (sdl-settle port)
      (move-window-to-corner)
      (let ((pixels (numbered-pixels 77 (clim3-framebuffer:width entry)
                                     (clim3-framebuffer:height entry))))
        (dolist (number '(75 76 77))
          (clim3-framebuffer:present
           port entry (numbered-pixels number (clim3-framebuffer:width entry)
                                       (clim3-framebuffer:height entry))))
        (holds (null (first-difference (clim3-sdl:read-window-pixels zone port) pixels)))
        (holds (null (screen-difference pixels)))))
    (holds (eql (sdl-errors) errors))))

;;; Windows leave nothing behind.

(defun directory-size (name)
  (length (uiop:run-program (list "ls" (format nil "/proc/~D/~A" (sb-posix:getpid) name))
                            :output :lines)))

(defun shared-mapping-count ()
  (with-open-file (stream "/proc/self/maps" :external-format :latin-1)
    (loop for line = (read-line stream nil)
          while line
          count (search "memfd:clim3" line))))

(defun open-files ()
  "What each descriptor of this process stands for, as strings."
  (loop for link in (directory "/proc/self/fd/*" :resolve-symlinks nil)
        for name = (namestring link)
        for target = (handler-case (sb-posix:readlink name)
                       (sb-posix:syscall-error () nil))
        when target
          collect (format nil "~A ~A" (file-namestring name) target)))

(defun used-resources ()
  (list (open-files) (directory-size "task") (shared-mapping-count)))

(defun resource-difference (before after)
  "NIL if AFTER has as many resources of each kind as BEFORE."
  (destructuring-bind (files threads mappings) before
    (destructuring-bind (files-now threads-now mappings-now) after
      (unless (and (= (length files) (length files-now))
                   (= threads threads-now) (= mappings mappings-now))
        (list :new-files (set-difference files-now files :test #'string=)
              :closed-files (set-difference files files-now :test #'string=)
              :threads (list threads threads-now)
              :mappings (list mappings mappings-now))))))

(defproperty sdl.many-windows-leave-nothing
    ((count (gen-integer-in 4 12)) (width (gen-integer-in 1 300))
     (height (gen-integer-in 1 300)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (flet ((use-window (width height)
           (with-sdl-window (zone port entry (list :brick width height '(:opaque 2)))
             (dotimes (number 5)
               (clim3-framebuffer:present
                port entry (numbered-pixels number (clim3-framebuffer:width entry)
                                            (clim3-framebuffer:height entry)))))))
    (use-window 50 50)
    (let ((before (used-resources)))
      (loop for number below count
            do (use-window (+ width (* 7 number)) (+ height (* 5 number))))
      ;; Something that is only closed late is not left behind, but it is shown.
      (let ((difference (resource-difference before (used-resources))))
        (when difference
          (format t "~&RESOURCES-AT-FIRST ~S~%" difference)
          (loop repeat 40
                while (resource-difference before (used-resources))
                do (sleep 1/20)))
        (classify (if difference :closed-late :closed-at-once)))
      (holds (null (resource-difference before (used-resources)))))
    (holds (zerop (shared-mapping-count)))))

;;; Without shared memory there are still windows. The renderer is not loaded
;;; here, because that takes a lot of memory.
(5am:def-test sdl.presentation-is-chosen
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (let ((port (clim3:make-port :sdl))
            (windows (sdl-statistic :windows))
            (original #'clim3-sdl::make-renderer-output)
            (chosen (or (uiop:getenv "CLIM3_SDL_PRESENTATION") ""))
            (renderer-count 0))
        (flet ((open-one (presentation connection)
                 (let ((saved (clim3-sdl::driver-connection clim3-sdl::*driver*))
                       (zone (clim3:brick 20 20 (clim3:wrap))))
                   (setf (clim3-sdl::driver-connection clim3-sdl::*driver*) connection)
                   (unwind-protect
                        (let ((clim3-sdl:*presentation* presentation))
                          (handler-case (progn (clim3:connect zone port)
                                               (clim3:disconnect zone port)
                                               :opened)
                            (clim3-sdl:sdl-error () :refused)))
                     (setf (clim3-sdl::driver-connection clim3-sdl::*driver*) saved)))))
          (sb-posix:setenv "CLIM3_SDL_PRESENTATION" "" 1)
          (setf (fdefinition 'clim3-sdl::make-renderer-output)
                (lambda (window)
                  (declare (ignore window))
                  (incf renderer-count)
                  (error 'clim3-sdl:sdl-error :message "no renderer in this test")))
          (unwind-protect
               (progn
                 (5am:is (eq :refused (open-one :shared-memory nil)))
                 (5am:is (= renderer-count 0))
                 (5am:is (eq :refused (open-one :automatic nil)))
                 (5am:is (= renderer-count 1))
                 (5am:is (= (sdl-statistic :windows) windows)))
            (sb-posix:setenv "CLIM3_SDL_PRESENTATION" chosen 1)
            (setf (fdefinition 'clim3-sdl::make-renderer-output) original))))))

;;; The driver also wakes itself up, when the compositor wants a frame while
;;; newer pixels wait. Callers are aborted meanwhile.
(5am:def-test sdl.aborted-callers-do-not-stop-the-frames
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (with-sdl-window (zone port entry '(:brick 100 80 (:opaque 1)))
        (let* ((inside-p nil) (stop-p nil) (aborted 0) (waited 0)
               (native (native-of entry))
               (pixels (loop for number below 8 collect (numbered-pixels number 100 80)))
               (caller (bt:make-thread
                        (lambda ()
                          (loop until stop-p
                                do (catch 'aborted
                                     (setf inside-p t)
                                     (loop until stop-p
                                           do (let ((array (alexandria:random-elt pixels)))
                                                (clim3-sdl::post-to-driver
                                                 (lambda (driver)
                                                   (clim3-sdl::present-pixels
                                                    driver native array)
                                                   (unless (clim3-sdl::settled-p
                                                            (clim3-sdl::native-window-output
                                                             native))
                                                     (incf waited)))))
                                              (sleep 1/5000))
                                     (setf inside-p nil))))
                        :name "aborted caller of frames")))
          (loop repeat 1500
                do (sb-thread:interrupt-thread
                    caller
                    (lambda ()
                      (when inside-p
                        (setf inside-p nil)
                        (incf aborted)
                        (throw 'aborted nil))))
                   (sleep 1/2000))
          (setf stop-p t)
          (bt:join-thread caller)
          (clim3-framebuffer:present port entry (numbered-pixels 99 100 80))
          (5am:is (> aborted 100))
          (when (typep (clim3-sdl::native-window-output native)
                       'clim3-sdl::buffered-output)
            (5am:is (plusp waited)))
          (5am:is (null (first-difference (clim3-sdl:read-window-pixels zone port)
                                          (numbered-pixels 99 100 80))))))))

(defun sdl-child-output (&rest arguments)
  (uiop:run-program (list* "timeout" "-k" "3" "45" (namestring sb-ext:*runtime-pathname*)
                           arguments)
                    :output :string :error-output :output :ignore-error-status t))

(defun sdl-image-child (form)
  (sdl-child-output
   "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
   "--eval" "(require :asdf)"
   "--eval" (format nil "(asdf:initialize-source-registry '(:source-registry (:tree ~S) :inherit-configuration))"
                    (namestring (asdf:system-relative-pathname "clim3-properties" "../../")))
   "--eval" "(asdf:load-system \"clim3-sdl\")" "--eval" "(asdf:load-system \"clim3-layout\")"
   "--load" (namestring (asdf:system-relative-pathname "clim3-properties" "sdl-image.lisp"))
   "--eval" form))

(5am:def-test sdl.loading-includes-resolution (:suite :clim3.properties.sdl)
  (let ((output (sdl-image-child "(clim3-sdl::check-loading)")))
    (5am:is (search "SDL-LOADED-ONCE" output) "~A" output)))

(5am:def-test sdl.an-image-forgets-native-windows (:suite :clim3.properties.sdl)
  (uiop:with-temporary-file (:pathname core :type "core")
    (let ((output (sdl-image-child
                   (format nil "(progn (clim3-sdl::prepare-image) (sb-ext:save-lisp-and-die ~S :toplevel #'clim3-sdl::check-image))"
                           (namestring core)))))
      (5am:is (uiop:file-exists-p core) "~A" output)
      (let ((restart (sdl-child-output "--core" (namestring core) "--noinform" "--non-interactive")))
        (5am:is (search "SDL-IMAGE-OK" restart) "~A~%~A" output restart)))))

;;; The end of the process. Lisp ends every thread before it calls the function
;;; exit of C, which needs locks that the driver may have at that time. Another
;;; Lisp process is told to end, as when a user logs out.

(5am:def-test sdl.font-programs-stop-before-the-driver (:suite :clim3.properties.sdl)
  ;; The last hook may abort the process instead of returning.
  (5am:is (< (position 'clim3-fonts::stop-questions sb-ext:*exit-hooks*)
             (position 'clim3-sdl::stop-driver-at-exit sb-ext:*exit-hooks*))))

(defun lisp-ends-p (form ready &optional (seconds 8) (send-term-p t))
  "Have another Lisp evaluate FORM. After READY, optionally send SIGTERM and
return whether it ends within SECONDS, what it printed and its exit status."
  (uiop:with-temporary-file (:pathname output)
    (let ((process
            (uiop:launch-program
             (list sb-ext:*runtime-pathname* "--noinform" "--no-sysinit" "--no-userinit"
                   "--non-interactive"
                   "--eval" "(require :asdf)"
                   "--eval" (format nil "(asdf:initialize-source-registry '(:source-registry (:tree ~S) :inherit-configuration))"
                                    (namestring (asdf:system-relative-pathname
                                                 "clim3-properties" "../../")))
                   "--eval" "(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream))) (handler-bind ((warning #'muffle-warning)) (asdf:load-system \"clim3-sdl\") (asdf:load-system \"clim3-layout\")))"
                   "--eval" form)
             :output output :error-output output)))
      (flet ((printed ()
               (uiop:read-file-string output)))
        (unwind-protect
             (progn
               (unless (wait-until (lambda () (search ready (printed))) 30)
                 (error "The other Lisp did not get ready: ~A" (printed)))
               (when send-term-p
                 (sb-posix:kill (uiop:process-info-pid process) sb-posix:sigterm))
               (let ((ended-p (wait-until
                               (lambda () (not (uiop:process-alive-p process)))
                               seconds)))
                 (values ended-p (printed) (when ended-p (uiop:wait-process process)))))
          (when (uiop:process-alive-p process)
            (sb-posix:kill (uiop:process-info-pid process) sb-posix:sigkill))
          (uiop:wait-process process))))))

(defparameter *open-a-window*
  "(defun show () (let ((port (clim3:make-port :sdl)) (zone (clim3:brick 90 90 (clim3:wrap)))) (clim3:connect zone port) (clim3-sdl:process-events port) port))
   (defun ready () (format t \"READY~%\") (finish-output))")

(defun ends-after-p (form &optional (seconds 8))
  (lisp-ends-p (format nil "(progn ~A ~A)" *open-a-window* form) "READY" seconds))

(5am:def-test sdl.exit-from-the-driver-keeps-its-status (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (dolist (mode '(:idle :waiting #+linux :signal))
        ;; One client is idle in the event loop. The other cannot accept
        ;; an interruption until the driver answers the command.
        (multiple-value-bind (ended-p output status)
            (lisp-ends-p
             (format nil "(progn ~A
  (let ((port (show)))
    (flet ((leave-driver (driver)
             (declare (ignore driver))
             (ready)
             (write-string \"EXIT-FROM-DRIVER\")
             ~A))
      (unwind-protect
           ~A
        (write-line \"MAIN-UNWOUND\") (finish-output))))
  (sb-ext:exit :code 33))"
                     *open-a-window*
                     (if (eq mode :signal)
                         "(cffi:foreign-funcall \"tgkill\" :int (cffi:foreign-funcall \"getpid\" :int)
                            :int (sb-thread:thread-os-tid sb-thread:*current-thread*)
                            :int sb-unix:sigterm :int)"
                         "(sb-ext:exit :code 17)")
                     (if (eq mode :idle)
                         "(progn (clim3:call-in-event-loop port
                                   (lambda () (clim3-sdl::post-to-driver #'leave-driver)))
                                 (clim3:event-loop port))"
                         "(clim3-runtime:without-leaving (clim3-sdl::call-in-driver #'leave-driver))"))
             "READY" 4 nil)
          (5am:is (and ended-p (eql status (if (eq mode :signal) 0 17))
                       (search "EXIT-FROM-DRIVER" output)
                       (not (search "attempt to join the current thread" output)))
                  "~S, status ~S: ~A" mode status output)))))

(5am:def-test sdl.lisp-ends-when-it-is-told-to
    (:suite :clim3.properties.sdl)
  (if (sdl-skip-reason)
      (5am:skip (sdl-skip-reason))
      (progn
        ;; Nothing happens.
        (5am:is-true (ends-after-p "(let ((port (show))) (ready) (loop (clim3-sdl:process-events port :timeout 1)))"))
        ;; The driver is in a function that is not written in Lisp. It is not
        ;; interrupted there.
        (multiple-value-bind (ended-p output)
            (ends-after-p "(progn (show) (clim3-sdl::call-in-driver (lambda (driver) (ready) (cffi:foreign-funcall \"usleep\" :int 900000 :int) (format t \"FINISHED~%\") (finish-output))))")
          (5am:is-true ended-p)
          (5am:is (search "FINISHED" output)))
        ;; That function takes too long, and it has a lock that EXIT needs.
        (5am:is-true
         (ends-after-p "(progn (show) (clim3-sdl::call-in-driver (lambda (driver) (cffi:foreign-funcall \"flockfile\" :pointer (cffi:mem-ref (cffi:foreign-symbol-pointer \"stdout\") :pointer) :void) (ready) (cffi:foreign-funcall \"sleep\" :int 60 :int))))"))
        ;; A window opens.
        (dolist (delay '(0 20 60))
          (5am:is-true
           (ends-after-p
            (format nil "(progn (sb-thread:make-thread (lambda () (loop until (functionp (car clim3-sdl::*activity*))) (sleep ~D/1000) (ready))) (show) (sleep 60))" delay)))))))

;;; Text. The events are pushed onto the queue of SDL, as an input method and the
;;; compositor would make SDL do.

(defun settle-until (port function)
  "Handle events until FUNCTION returns true, and return what it returned."
  (loop repeat 250
        thereis (funcall function)
        do (clim3:process-events port :timeout 1/50)))

(defproperty sdl.typed-characters-reach-a-field-once
    ((inputs (list (frequency (4 (tuple :key (gen-integer-in 0 25)))
                              (2 (tuple :composed (gen-integer-in 0 3)))
                              (1 (tuple :focus (gen-boolean)))))))
    (:suite :clim3.properties.sdl :cost :window :skip-when (sdl-skip-reason))
  (with-driver-diagnosis ()
    (let* ((port (clim3:make-port :sdl))
           (clim3:*port* port)
           (clim3:*key-handler* clim3:*null-key-handler*)
           (field (clim3-gadgets:text-field))
           (hidden (clim3-gadgets:text-field :hidden-p t))
           (toggle (clim3-gadgets:toggle "a"))
           (root (clim3:vbox* field hidden toggle))
           (texts '("é" "日本" "ß" "a b"))
           (errors (sdl-errors))
           (focus field)
           (expected (list field "" hidden "")))
      (clim3:connect root port)
      (unwind-protect
           (progn
             (sdl-settle port)
             (flet ((focus (gadget)
                      (setf focus gadget)
                      (clim3:focus gadget)
                      (clim3:process-events port)
                      (holds (eq (clim3-sdl::window-text-input root port)
                                 (cond ((eq gadget field) t)
                                       ((eq gadget hidden) :hidden)
                                       (t nil))))))
               (focus field)
               (dolist (input inputs)
                 (destructuring-bind (kind argument) input
                   (ecase kind
                     (:key
                      ;; SDL makes both events for such a key.
                      (let ((char (code-char (+ argument (char-code #\a)))))
                        (clim3-sdl:inject-event root port :key-press
                                                :scancode (+ 4 argument))
                        (clim3-sdl:inject-event root port :text :text (string char))
                        (setf (getf expected focus)
                              (concatenate 'string (getf expected focus)
                                           (string char)))))
                     (:composed
                      (let ((text (nth argument texts)))
                        (clim3-sdl:inject-event root port :composition
                                                :text text :cursor 1)
                        (settle-until port (lambda ()
                                             (equal (clim3-gadgets::composition focus)
                                                    (cons text 1))))
                        (holds (equal (clim3-gadgets::composition focus) (cons text 1)))
                        (clim3-sdl:inject-event root port :composition)
                        (clim3-sdl:inject-event root port :text :text text)
                        (setf (getf expected focus)
                              (concatenate 'string (getf expected focus) text))))
                     (:focus
                      (settle-until port (lambda ()
                                           (string= (getf expected focus)
                                                    (clim3-gadgets:value focus))))
                      (focus (if argument field hidden))))))
               (settle-until port (lambda ()
                                    (string= (getf expected focus)
                                             (clim3-gadgets:value focus))))
               (sdl-settle port)
               (holds (string= (getf expected field) (clim3-gadgets:value field)))
               (holds (string= (getf expected hidden) (clim3-gadgets:value hidden)))
               ;; The window of the input method goes to the caret.
               (multiple-value-bind (kind area) (clim3-sdl::window-text-input root port)
                 (declare (ignore kind))
                 (multiple-value-bind (hpos vpos width height)
                     (clim3:text-cursor-area focus)
                   (multiple-value-bind (left top) (zone-origin focus)
                     (holds (equal area (list (+ left hpos) (+ top vpos) width height))))))
               (focus toggle)))
        (clim3:disconnect root port))
      (holds (eql (sdl-errors) errors)))))

;;; What a key event says beyond its keystroke.

(defun key-facts (event)
  (list (if (typep event 'clim3:key-press-event) :press :release)
        (clim3-ext:event-physical-key event) (clim3-ext:event-base-key event)
        (clim3-ext:event-shifted-key event)
        (sort (copy-list (clim3-ext:event-held-modifiers event)) #'string<)))

(5am:def-test sdl.what-is-known-about-a-key (:suite :clim3.properties.sdl)
  (loop for (arguments physical-key base-key shifted-key held)
          in '(((40 13 13 0) 40 #\Return #\Return ())
               ((88 #x40000058 #x40000058 0) 88 #\Return nil ())
               ((89 #x40000059 #x40000059 #x1000) 89 :end nil (:num-lock))
               ((30 49 33 1) 30 #\1 #\! (:shift))
               ((225 #x400000e1 #x400000e1 1) 225 :shift nil (:shift))
               ((229 #x400000e5 #x400000e5 2) 229 :shift nil (:shift))
               ((230 #x400000e6 #x400000e6 #x200) 230 :meta nil (:meta))
               ((226 #x20000004 #x20000004 #x100) 226 :meta nil (:meta))
               ((230 #x40000101 #x40000101 #x4000) 230 :level-3-shift nil
                (:level-3-shift))
               ((57 #x20000006 #x20000006 #x12004) 57 :hyper nil
                (:hyper :level-5-shift :caps-lock))
               ((400 228 196 0) nil #\LATIN_SMALL_LETTER_A_WITH_DIAERESIS
                #\LATIN_CAPITAL_LETTER_A_WITH_DIAERESIS ())
               ((0 0 0 0) nil nil nil ()))
        do (5am:is (equal (list :physical-key physical-key :base-key base-key
                                :shifted-key shifted-key :held-modifiers held)
                          (apply #'clim3-sdl::key-data arguments)))))

(defparameter *told-keys*
  '((30 4 #\a #\A) (3 31 #\2 #\@) (79 89 :end nil) (105 80 :left nil)
    (83 99 #\Rubout nil))
  "The code of evdev, the number of USB, the base key, and the shifted key.")

(defparameter *told-modifiers*
  '((:shift 42 1 225) (:level-3-shift 100 128 230) (:control 29 4 224)
    (:meta 56 8 226) (:super 125 64 227) (:hyper 127 0 101)
    (:level-5-shift 126 32 231))
  "The name, the code of evdev, the bit, and the number of USB.")

(defparameter *european-keys*
  "replace key <RALT> { [ ISO_Level3_Shift ] }; modifier_map Mod5 { <RALT> };
   replace key <COMP> { [ Hyper_L ] };
   replace key <RWIN> { [ ISO_Level5_Shift ] }; modifier_map Mod3 { <RWIN> };
   replace key <AC01> { type = \"EIGHT_LEVEL\",
     [ a, A, ae, AE, questiondown, questiondown, questiondown, questiondown ] };
   replace key <KPDL> { [ KP_Delete, KP_Separator ] };")

(defproperty sdl.a-real-keymap-tells-everything
    ((text-p (gen-boolean))
     (keys (list (tuple (gen-integer-in 0 4) (gen-boolean) (gen-boolean)
                        (gen-member nil nil :control :meta :super :hyper
                                    :level-5-shift)
                        (gen-boolean) (gen-boolean))
                 :max-length 6)))
    (:suite :clim3.properties.sdl :cost :window :skip-when (screen-skip-reason))
  (with-virtual-keyboard (keyboard *european-keys*)
    (with-sdl-window (zone port entry '(:area 0 :all :all (:brick 60 60 (:empty))))
      (holds (wait-for-focus port zone))
      (when text-p
        (clim3-ext:set-text-input port zone :text '(0 0 1 1))
        (sdl-settle port))
      (setf *zone-log* '())
      (let ((expected '()))
        (loop for (number shift-p level-3-p other caps-lock-p num-lock-p) in keys
              for (code usage base shifted) = (nth number *told-keys*)
              for locks = (append (and caps-lock-p '(:caps-lock))
                                  (and num-lock-p '(:num-lock)))
              for locked = (+ (if caps-lock-p 2 0) (if num-lock-p 16 0))
              for modifiers = (append (and shift-p '(:shift))
                                      (and level-3-p '(:level-3-shift))
                                      (and other (list other)))
              do (let ((down '()) (mask 0))
                   (labels ((expect (kind usage base shifted)
                              (push (list kind usage base shifted
                                          (sort (copy-list (append down locks)) #'string<))
                                    expected))
                            (modifier (name down-p)
                              (destructuring-bind (code bit usage)
                                  (rest (assoc name *told-modifiers*))
                                (setf down (if down-p (cons name down) (remove name down))
                                      mask (logxor mask bit))
                                (send-virtual-key keyboard code down-p)
                                (send-virtual-modifiers keyboard mask locked)
                                (expect (if down-p :press :release) usage name nil))))
                     (send-virtual-modifiers keyboard 0 locked)
                     (dolist (name modifiers)
                       (modifier name t))
                     (tap-virtual-key keyboard code)
                     (expect :press usage base shifted)
                     (expect :release usage base shifted)
                     (dolist (name modifiers)
                       (modifier name nil)))))
        (send-virtual-modifiers keyboard 0)
        (tap-virtual-key keyboard 28)
        (let ((facts (loop for event in (remove-if-not
                                       (lambda (event) (typep event 'clim3:key-event))
                                       (run-until-return port))
                           until (eql 40 (clim3-ext:event-physical-key event))
                           collect (key-facts event))))
          (holds (equal facts (reverse expected))
                 "~S instead of ~S." facts (reverse expected)))))))
