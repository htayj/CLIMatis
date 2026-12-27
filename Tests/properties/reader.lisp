(cl:in-package #:clim3-properties)

;;; The reader thread of the CLX backend, with a script in the place of the X
;;; server. The number of an X window is the number of its slot, so a window
;;; that is opened again has the number of the one before it.

(defclass scripted-reader-port (clim3-clx-framebuffer::clx-framebuffer-port)
  (;; What the server has sent and nobody has read: functions, which are called
   ;; with the lock, and :END.
   (wire :initform '() :accessor reader-wire)
   (shut-p :initform nil :accessor reader-shut-p)
   (closed-count :initform 0 :accessor reader-closed-count)
   (keymap :initform 0 :accessor reader-keymap)
   (guard :initform (bt:make-lock "script") :reader reader-guard)
   (arrival :initform (bt:make-condition-variable) :reader reader-arrival)))

(defmethod clim3-clx-framebuffer::wait-for-input ((port scripted-reader-port))
  (bt:with-lock-held ((reader-guard port))
    (loop until (or (reader-wire port) (reader-shut-p port))
          do (bt:condition-wait (reader-arrival port) (reader-guard port)))))

(defmethod clim3-clx-framebuffer::read-events ((port scripted-reader-port))
  (loop
    (let ((item (bt:with-lock-held ((reader-guard port))
                  (pop (reader-wire port)))))
      (cond ((null item) (return (not (reader-shut-p port))))
            ((eq item :end) (return nil))
            (t (funcall item))))))

(defmethod clim3-clx-framebuffer::shut-down ((port scripted-reader-port))
  (bt:with-lock-held ((reader-guard port))
    (setf (reader-shut-p port) t)
    (bt:condition-notify (reader-arrival port))))

(defmethod clim3-clx-framebuffer::close-connection ((port scripted-reader-port))
  (incf (reader-closed-count port)))

(defmethod clim3-clx-framebuffer::change-keymap ((port scripted-reader-port) request start count)
  (declare (ignore start count))
  (setf (reader-keymap port) request))

(defun reader-send (port item)
  (bt:with-lock-held ((reader-guard port))
    (setf (reader-wire port) (append (reader-wire port) (list item)))
    (bt:condition-notify (reader-arrival port))))

(defun reader-eventually (function)
  (loop repeat 2000
        thereis (funcall function)
        do (sleep 1/1000)))

(defun reader-settle (port)
  "Wait until everything that the server has sent is in the mailbox."
  (holds (reader-eventually (lambda () (null (reader-wire port)))))
  (clim3-clx-framebuffer::with-connection (port) t))

(defun open-reader-window (port slot)
  (let ((entry (clim3-framebuffer:make-zone-entry port (clim3:brick 10 10 (clim3:wrap)))))
    (setf (clim3-clx-framebuffer::generation entry)
          (clim3-clx-framebuffer::with-connection (port)
            (clim3-clx-framebuffer::add-window port slot)))
    (push entry (clim3-framebuffer:zone-entries port))
    entry))

(defun close-reader-window (port entry)
  (setf (clim3-framebuffer:zone-entries port)
        (remove entry (clim3-framebuffer:zone-entries port)))
  (clim3-clx-framebuffer::with-connection (port)
    (clim3-clx-framebuffer::remove-window
     port (clim3-clx-framebuffer::generation entry))))

(defmacro with-reader-port ((port) &body body)
  `(let ((,port (make-instance 'scripted-reader-port)))
     (clim3-clx-framebuffer::start-reader ,port)
     (unwind-protect (progn ,@body)
       (clim3-framebuffer:close-port ,port))))

;;; A key is queued before or after a change of the keymap, its window is closed
;;; before it is handled, and another one gets the same number.
(defproperty reader.events-reach-the-window-that-they-were-for
    ((operations (list (frequency (4 (tuple :key (gen-integer-in 0 2)))
                                  (2 (tuple :keymap (gen-integer-in 1 9)))
                                  (2 (tuple :open (gen-integer-in 0 2)))
                                  (2 (tuple :close (gen-integer-in 0 2)))
                                  (3 (tuple :take (gen-integer-in 1 3))))))
     (by-writer-p (gen-boolean)))
    (:suite :clim3.properties.reader)
  (with-reader-port (port)
    (let ((windows (make-array 3 :initial-element nil))
          (model '())
          (keymap 0)
          (serial 0))
      (flet ((send (item)
               ;; A thread that writes gets the event with its reply, or the
               ;; reader gets it.
               (if by-writer-p
                   (clim3-clx-framebuffer::with-connection (port)
                     (reader-send port item))
                   (reader-send port item))
               (reader-settle port))
             (take ()
               (let ((expected
                       (loop while model
                             do (destructuring-bind (kind argument &optional code) (pop model)
                                  (cond ((eq kind :keymap)
                                         (setf keymap argument))
                                        ((member argument (clim3-framebuffer:zone-entries port))
                                         (return (list :key-press argument code 0))))))))
                 (holds (equal (clim3-ext:next-event port) expected))
                 (holds (= (reader-keymap port) keymap)))))
        (loop for (kind argument) in operations
              do (ecase kind
                   (:open
                    (unless (aref windows argument)
                      (setf (aref windows argument)
                            (open-reader-window port argument))))
                   (:close
                    (when (aref windows argument)
                      (close-reader-window port (shiftf (aref windows argument) nil))))
                   (:key
                    (let ((slot argument) (code (incf serial)))
                      (send (lambda ()
                              (clim3-clx-framebuffer::queue-event port :key-press slot code 0)))
                      (when (aref windows slot)
                        (setf model (append model (list (list :key (aref windows slot) code)))))))
                   (:keymap
                    (send (lambda () (clim3-ext:post-event port (list :mapping nil argument 0 0))))
                    (setf model (append model (list (list :keymap argument)))))
                   (:take
                    (loop repeat argument do (take)))))
        (loop while model do (take))
        (holds (= (length (clim3-clx-framebuffer::generations port))
                  (count nil windows :test-not #'eq)))
        (holds (null (clim3-ext:next-event port)))))))

(define-condition reader-test-failure (error) ())

(defun reader-ends (port how)
  "Have the reader of PORT end, and return true if its connection is lost then."
  (flet ((close-it () (clim3-framebuffer:close-port port)))
    (ecase how
      (:end (reader-send port :end) t)
      (:kill (sb-thread:terminate-thread (clim3-clx-framebuffer::reader port)) t)
      (:failure (reader-send port (lambda () (error 'reader-test-failure))) t)
      (:close (close-it) nil)
      (:close-twice (close-it) (close-it) nil)
      (:close-by-the-reader (reader-send port #'close-it) nil)
      (:close-with-the-lock
       (clim3-clx-framebuffer::with-connection (port) (close-it) (close-it))
       nil)
      (:close-by-a-killed-thread
       (let ((thread (bt:make-thread #'close-it)))
         (sb-thread:terminate-thread thread)
         (sb-thread:join-thread thread :default nil))
       (close-it)
       nil))))

(defproperty reader.every-end-is-noticed
    ((how (gen-member :end :kill :failure :close :close-twice :close-by-the-reader
                      :close-with-the-lock :close-by-a-killed-thread))
     (window-count (gen-integer-in 0 3)))
    (:suite :clim3.properties.reader)
  (let* ((port (make-instance 'scripted-reader-port))
         (entries (loop for slot below window-count
                        collect (open-reader-window port slot)))
         (reader (clim3-clx-framebuffer::start-reader port))
         (lost-p (reader-ends port how)))
    (holds (reader-eventually (lambda () (not (bt:thread-alive-p reader)))))
    (when lost-p
      (holds (= (reader-closed-count port) 0))
      (let* ((failures 0)
             (events (handler-bind ((clim3-clx-framebuffer::late-x-error
                                      (lambda (condition)
                                        (incf failures)
                                        (continue condition))))
                       (loop for event = (clim3-ext:next-event port)
                             while event collect event))))
        ;; What went wrong in the reader is told in the event loop.
        (holds (= failures (if (eq how :failure) 1 0)))
        (holds (null (set-exclusive-or (remove :lost events :key #'first :test-not #'eq)
                                       (loop for entry in entries collect (list :lost entry))
                                       :test #'equal))))
      (loop for entry in entries do (holds (clim3-framebuffer:lost-p entry)))
      ;; Nothing is done any more, and nothing fails.
      (holds (null (clim3-clx-framebuffer::with-connection (port) (error "called"))))
      (clim3-framebuffer:close-port port))
    (holds (= (reader-closed-count port) 1))
    (holds (null (clim3-ext:next-event port)))))

(defun reader-x-error (asynchronous-p)
  (make-condition 'xlib:window-error
                  :display nil :error-key 'xlib:window-error :major 0 :minor 0 :sequence 0
                  :current-sequence 0 :asynchronous asynchronous-p :resource-id 0))

;;; Something goes wrong between the two halves of a request.
(defproperty reader.requests-are-complete
    ((trouble (gen-member :none :kill :answer :late-answer :failure)))
    (:suite :clim3.properties.reader)
  (with-reader-port (port)
    (let ((entry (open-reader-window port 0))
          (halves '())
          (started (sb-thread:make-semaphore))
          (held-when-signaled-p :never))
      (let ((thread
              (bt:make-thread
               (lambda ()
                 (handler-case
                     (clim3-clx-framebuffer::with-connection (port)
                       (push 1 halves)
                       (sb-thread:signal-semaphore started)
                       (ecase trouble
                         (:none)
                         (:kill (sleep 1/50))
                         (:answer (error (reader-x-error nil)))
                         (:late-answer (cerror "Go on" (reader-x-error t)))
                         (:failure (error 'reader-test-failure)))
                       (push 2 halves))
                   (error ()
                     (setf held-when-signaled-p
                           (sb-thread:holding-mutex-p
                            (clim3-clx-framebuffer::connection-lock port)))))))))
        (sb-thread:wait-on-semaphore started)
        (when (eq trouble :kill)
          (sb-thread:terminate-thread thread))
        (sb-thread:join-thread thread :default nil))
      (holds (equal halves (if (member trouble '(:answer :failure)) '(1) '(2 1))))
      (holds (eq held-when-signaled-p
                 (if (member trouble '(:none :kill)) :never nil)))
      (holds (eq (clim3-framebuffer:lost-p entry) (eq trouble :failure)))
      (unless (eq trouble :failure)
        (holds (eql 5 (clim3-clx-framebuffer::with-connection (port) 5)))))))

;;; An X error that the reader meets is no error of the application that runs.
(defproperty reader.late-errors-go-on
    ((count (gen-integer-in 1 3)))
    (:suite :clim3.properties.reader)
  (with-reader-port (port)
    (loop repeat count
          do (reader-send port (lambda () (cerror "Go on" (reader-x-error t)))))
    (reader-settle port)
    (let ((seen 0) (errors 0))
      (handler-bind ((error (lambda (condition) (declare (ignore condition)) (incf errors)))
                     (clim3-clx-framebuffer::late-x-error
                       (lambda (condition) (incf seen) (continue condition))))
        (holds (null (clim3-ext:next-event port))))
      (holds (= seen count))
      (holds (= errors 0)))
    (holds (eq (clim3-clx-framebuffer::state port) :open))))

;;; One thread takes the lock again as soon as it has released it.
(defproperty reader.nobody-is-kept-out
    ((count (gen-integer-in 1 20)))
    (:suite :clim3.properties.reader)
  (with-reader-port (port)
    (let* ((stop nil)
           (greedy (bt:make-thread
                    (lambda ()
                      (loop until stop
                            do (clim3-clx-framebuffer::with-connection (port)
                                 (sleep 1/1000))))))
           (taken 0)
           (modest (bt:make-thread
                    (lambda ()
                      (loop repeat count
                            do (clim3-clx-framebuffer::with-connection (port)
                                 (incf taken)))))))
      (let ((done-p (reader-eventually (lambda () (= taken count)))))
        (setf stop t)
        (sb-thread:join-thread greedy :default nil)
        (sb-thread:join-thread modest :default nil)
        (holds done-p)))))

(defun reader-bad-call (port entry kind)
  (let ((zone (clim3-framebuffer:zone entry)))
    (ecase kind
      (:flat-icon
       (clim3-framebuffer:update-entry-attributes port entry "title" (vector 1 2 3)))
      (:icon-without-pixels
       (clim3-framebuffer:update-entry-attributes
        port entry "title" (make-array '(1 1) :initial-element :red)))
      (:title
       (clim3-framebuffer:update-entry-attributes port entry 5 nil))
      (:size
       (clim3-framebuffer:realize-zone-entry port entry 70000 10))
      (:keycode
       (clim3-ext:standard-key-decoder port 300 0))
      (:cursor-without-a-window
       (slot-makunbound entry 'clim3-clx-framebuffer::%window)
       (clim3-ext:set-cursor port zone :text)))))

;;; What fails before anything is written is an error of the caller alone.
(defproperty reader.bad-arguments-lose-nothing
    ((kind (gen-member :flat-icon :icon-without-pixels :title :size :keycode
                       :cursor-without-a-window)))
    (:suite :clim3.properties.reader)
  (with-reader-port (port)
    (let ((entry (open-reader-window port 0)))
      (setf (clim3-clx-framebuffer::window entry) :window)
      (holds (handler-case (progn (reader-bad-call port entry kind) nil)
               (error () t)))
      (holds (not (clim3-framebuffer:lost-p entry)))
      (holds (eql 5 (clim3-clx-framebuffer::with-connection (port) 5))))))

;;; A thread waits, and the one that has the lock wants it again at once.
(defproperty reader.whoever-waits-comes-next
    ((rounds (gen-integer-in 1 5)))
    (:suite :clim3.properties.reader)
  (with-reader-port (port)
    (loop repeat rounds
          do (let* ((order '())
                    (waiter nil)
                    (waits-p
                      (clim3-clx-framebuffer::with-lock (port)
                        (setf waiter
                              (bt:make-thread
                               (lambda ()
                                 (clim3-clx-framebuffer::with-connection (port)
                                   (push :waiter order)))))
                        (reader-eventually
                         (lambda ()
                           (eq waiter (sb-thread:mutex-owner
                                       (clim3-clx-framebuffer::turnstile port))))))))
               (clim3-clx-framebuffer::with-connection (port)
                 (push :again order))
               (sb-thread:join-thread waiter :default nil)
               (holds waits-p)
               (holds (equal order '(:again :waiter)))))))
