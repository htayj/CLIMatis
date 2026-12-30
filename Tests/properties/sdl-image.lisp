(cl:in-package #:clim3-sdl)

;;; Loaded only in the child that saves the image. No native window or thread
;;; survives the save. A client can nevertheless keep a zone and its old port.
(defvar *old-port* (make-instance 'sdl-port))
(defvar *old-zone* (clim3:brick 20 20 (clim3:wrap)))
(defvar *old-entry* (clim3-framebuffer:make-zone-entry *old-port* *old-zone*))
(push *old-entry* (clim3-framebuffer:zone-entries *old-port*))
(setf (native *old-entry*) (make-native-window :id 42 :entry *old-entry* :output :old))

(defun image-pointers ()
  (loop for name being the hash-keys of *resolvers*
        collect (find-symbol (format nil "*~A-POINTER*" name) :clim3-sdl)))

;;; Even while the caller examines the failure, another thread must be
;;; able to try again. Do not rely on the lock being non-recursive.
(defun check-failed-load ()
  (let ((*resolvers* (make-hash-table)) (free nil))
    (setf (gethash 'missing *resolvers*)
          (lambda () (error 'sdl-error :message "Missing test function")))
    (handler-case
        (handler-bind ((sdl-error
                         (lambda (condition)
                           (declare (ignore condition))
                           (setf free
                                 (bt:join-thread
                                  (bt:make-thread
                                   (lambda ()
                                     (when (bt:acquire-lock *library-lock* nil)
                                       (bt:release-lock *library-lock*)
                                       t))))))))
          (load-sdl-library))
      (sdl-error () nil))
    (assert (and free (null *library*)))))

;;; A display availability probe must wait for the very last resolution.
(defun check-loading ()
  (check-failed-load)
  (let ((started (bt:make-semaphore)) (resume (bt:make-semaphore))
        (probing (bt:make-semaphore)) (done (bt:make-semaphore))
        (resolver (first (alexandria:hash-table-keys *resolvers*))))
    (let ((original (gethash resolver *resolvers*)))
      (setf (gethash resolver *resolvers*)
            (lambda (&rest arguments)
              (bt:signal-semaphore started)
              (bt:wait-on-semaphore resume :timeout 5)
              (apply original arguments))))
    (let ((loader (bt:make-thread #'load-sdl-library)))
      (assert (bt:wait-on-semaphore started :timeout 5))
      (let ((probe (bt:make-thread (lambda ()
                                     (bt:signal-semaphore probing)
                                     (prog1 (library-available-p)
                                       (bt:signal-semaphore done))))))
        (assert (bt:wait-on-semaphore probing :timeout 5))
        (let ((early (bt:wait-on-semaphore done :timeout 1/4)))
          (bt:signal-semaphore resume)
          (assert (bt:join-thread loader))
          (assert (bt:join-thread probe))
          (assert (not early)))))
    (write-line "SDL-LOADED-ONCE")))

(defun prepare-image ()
  (load-sdl-library)
  (assert (every #'symbol-value (image-pointers)))
  ;; The thread saving the image could itself be inside the loader.
  (assert (bt:acquire-lock *library-lock* nil))
  (setf *wayland-library* :old
        (gethash "old" *wayland-symbols*) :old
        (gethash 42 *event-functions*) :old))

(defvar *old-calls* 0)

(cffi:defcallback count-push :uint8 ((event :pointer))
  (declare (ignore event))
  (incf *old-calls*)
  1)

(defmethod settled-p ((output (eql :old)))
  (incf *old-calls*)
  t)

(defmethod read-output-pixels ((output (eql :old)))
  (incf *old-calls*))

(defun check-old-entry (driver)
  ;; Bind a new, known callback even when the implementation under test
  ;; forgot to clear the pointer. Never call an address from the image.
  (let ((*driver* driver)
        (*sdl-push-event-pointer* (cffi:callback count-push))
        (*old-calls* 0))
    (flet ((refused (function)
             (handler-case (progn (funcall function) nil)
               (sdl-error () t))))
      (let ((push-p (refused (lambda () (inject-event *old-zone* *old-port* :motion))))
            (read-p (refused (lambda () (read-window-pixels *old-zone* *old-port*)))))
        (format t "~&Old entry: push refused ~S, read refused ~S, calls ~D~%"
                push-p read-p *old-calls*)
        (and push-p read-p (zerop *old-calls*))))))

(defun check-image ()
  (let ((clear-p (and (null *driver*) (null *latest-driver*) (null *library*)
                      (null *wayland-library*) (zerop (hash-table-count *wayland-symbols*))
                      (zerop (hash-table-count *event-functions*))
                      (plusp (hash-table-count *resolvers*))
                      (every (lambda (symbol) (null (symbol-value symbol))) (image-pointers))))
        (driver (make-driver :thread (bt:current-thread))))
    (format t "~&Caches clear: ~S~%" clear-p)
    (setf (gethash 42 (driver-windows driver)) (make-native-window :id 42 :output :new))
    ;; Even ENSURE-DRIVER is a counting stub: a stale read must not start SDL.
    (let ((original #'ensure-driver))
      (unwind-protect
           (progn
             (setf (fdefinition 'ensure-driver)
                   (lambda ()
                     (when (or (null *driver*) (driver-finished-p *driver*))
                       (incf *old-calls*))
                     driver))
             (let ((empty-p (check-old-entry nil))
                   (reused-p (check-old-entry driver)))
               (assert (and clear-p empty-p reused-p)))
             ;; After a lost connection *DRIVER* still names the finished
             ;; driver. Neither operation may ask for a replacement.
             (setf (driver-finished-p driver) t
                   (native-window-alive-p (native *old-entry*)) nil)
             (assert (check-old-entry driver)))
        (setf (fdefinition 'ensure-driver) original)))
    (assert (bt:acquire-lock *library-lock* nil))
    (bt:release-lock *library-lock*)
    (load-sdl-library)
    (assert (every #'symbol-value (image-pointers)))
    (write-line "SDL-IMAGE-OK")
    (finish-output)
    (uiop:quit 0)))
