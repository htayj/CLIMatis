;;; Run under scripts/headless, never on a desktop display.
(require :asdf)
(assert (equal (uiop:getenv "CLIM3_HEADLESS") "1"))
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :inherit-configuration))
(asdf:load-system "clim3-sdl")
(asdf:load-system "clim3-layout")

(defclass probe (clim3:wrap clim3:visit) ())
(defvar *events* nil)

(defmethod clim3-ext:accepts-press-p ((zone probe) event)
  (declare (ignore event))
  t)

(defmethod clim3:handle-event ((zone probe) event)
  (push event *events*)
  t)

(defun wait-for (port predicate)
  (assert (loop repeat 250 thereis (funcall predicate)
                do (clim3:process-events port :timeout 1/50))))

(defun check-pixels (zone port width height)
  (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
    (wait-for port (lambda () (and (= width (clim3-framebuffer:width entry))
                                   (= height (clim3-framebuffer:height entry)))))
    (let ((pixels (clim3-sdl:read-window-pixels zone port)))
      (assert (equal (array-dimensions pixels) (list height width)))
      (assert (equalp pixels (clim3-framebuffer:pixel-array entry))))
    (let ((pattern (make-array (list height width) :element-type '(unsigned-byte 32))))
      (dotimes (index (* width height))
        (setf (row-major-aref pattern index) (+ #x123400 index)))
      (clim3-framebuffer:present port entry pattern)
      (assert (equalp pattern (clim3-sdl:read-window-pixels zone port))))))

;;; Transfer control out of a client waiting for a frame. The cleanup of
;;; the wait must own the promise lock even if interrupted while releasing it.
(defvar *presenting* nil)

(defun interrupt-presentations (zone port)
  (let* ((entry (clim3-framebuffer:find-zone-entry port zone))
         (pixels (clim3-framebuffer:pixel-array entry))
         (ready (bt:make-semaphore)) (answered (bt:make-semaphore))
         (stop nil) (left 0) (problem nil)
         (client (bt:make-thread
                  (lambda ()
                    (handler-case
                        (progn
                          (clim3-framebuffer:present port entry pixels)
                          (bt:signal-semaphore ready)
                          (loop until stop do
                            (catch 'leave
                              (let ((*presenting* t))
                                (loop until stop do (clim3-framebuffer:present port entry pixels))))))
                      (error (condition) (setf problem condition)))))))
    (unwind-protect
         (progn
           (assert (bt:wait-on-semaphore ready :timeout 3))
           (loop repeat 1500 do
             (ccl:process-interrupt client (lambda ()
                                             (bt:signal-semaphore answered)
                                             (when *presenting* (incf left) (throw 'leave nil))))
             (assert (bt:wait-on-semaphore answered :timeout 2))
             (sleep (/ (random 8) 4000))))
      (setf stop t)
      (bt:join-thread client)
      (when problem (error problem)))
    (assert (plusp left))
    (assert (equalp pixels (clim3-sdl:read-window-pixels zone port)))
    (format t "~&Interrupted ~D presentations.~%" left)))

(let* ((port (clim3:make-port :sdl))
       (zone (make-instance 'probe :child (clim3:brick 96 64 (clim3:wrap))))
       (clim3:*port* port)
       (clim3:*key-handler* clim3:*null-key-handler*)
       (clim3:*button-handler* clim3:*null-button-handler*))
  (clim3:connect zone port)
  (check-pixels zone port 96 64)
  (clim3-sdl:inject-event zone port :motion :hpos 12 :vpos 18)
  (clim3-sdl:inject-event zone port :key-press :scancode 40)
  (clim3-sdl:inject-event zone port :key-release :scancode 40)
  (dolist (kind '(:button-press :button-release))
    (clim3-sdl:inject-event zone port kind :button 1 :hpos 12 :vpos 18))
  (wait-for port (lambda () (find-if (lambda (event) (typep event 'clim3:button-release-event))
                                     *events*)))
  (assert (equal '(#\Return) (clim3:event-keystroke (find-if (lambda (event)
                                                                (typep event 'clim3:key-press-event))
                                                              *events*))))
  (let ((press (find-if (lambda (event) (typep event 'clim3:button-press-event)) *events*)))
    (assert (and (= 12 (clim3:event-hpos press)) (= 18 (clim3:event-vpos press)))))
  (clim3-sdl:resize-window zone port 128 80)
  (check-pixels zone port 128 80)
  (clim3:disconnect zone port)
  (assert (not (clim3-framebuffer:find-zone-entry port zone)))
  (clim3:connect zone port)
  (assert (clim3-sdl:read-window-pixels zone port))
  (when (uiop:getenvp "CLIM3_TEST_QUIT_THREAD")
    (handler-bind ((clim3:connection-lost
                     (lambda (condition)
                       (declare (ignore condition))
                       (write-line "UNEXPECTED-CONNECTION-LOSS")
                       (finish-output))))
      (clim3:call-in-event-loop
       port (lambda ()
              (bt:make-thread (lambda ()
                                (write-line "SDL-CCL-QUIT: requesting status 4")
                                (finish-output)
                                (ccl:quit 4)))))
      (clim3:event-loop port)))
  (interrupt-presentations zone port)
  (write-line "SDL-CCL-OK: quitting with an open window")
  (finish-output)
  (ccl:quit 0))
