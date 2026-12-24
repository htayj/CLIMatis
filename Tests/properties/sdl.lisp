(cl:in-package #:clim3-properties)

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
    (clim3-sdl:inject-event zone port :key-press :scancode 41)
    (flet ((logged () (mapcar #'second (logged-events *zone-log*))))
      (progv '(clim3:*application*) (list (make-instance 'recording-application))
        (loop repeat 250
              until (find-if (lambda (event)
                               (and (typep event 'clim3:key-press-event)
                                    (equal (clim3:event-keystroke event) '(#\Escape))))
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
