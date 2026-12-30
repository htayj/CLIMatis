(cl:in-package #:clim3-properties)

;;; A port without a window system. Its windows have whatever size the test
;;; sets, and it records what it is asked to present.

(defclass test-port (clim3-framebuffer:framebuffer-port)
  ((presents :initform '() :accessor test-port-presents)
   (problems :initform '() :accessor test-port-problems)
   ;; The arguments of SET-CURSOR, newest first.
   (cursors :initform '() :accessor test-port-cursors)
   ;; Lists of the last two arguments of SET-TEXT-INPUT, newest first.
   (text-inputs :initform '() :accessor test-port-text-inputs)
   ;; The size in units that a window was asked to have, or NIL.
   (requested-size :initform nil :accessor test-port-requested-size)
   ;; The scale of new windows.
   (scale :initform 1 :initarg :scale :reader test-port-scale)
   ;; Every entry that was made for the port.
   (entries :initform '() :accessor test-port-entries)
   ;; The number of calls of DESTROY-ZONE-ENTRY that are still to signal
   ;; an error and destroy nothing.
   (destroy-failures :initform 0 :accessor test-port-destroy-failures)
   ;; The thread for which they signal, or NIL for every thread.
   (failing-thread :initform nil :accessor test-port-failing-thread)
   ;; A function that is called with the entry before anything else of
   ;; DESTROY-ZONE-ENTRY, or NIL.
   (destroy-hook :initform nil :accessor test-port-destroy-hook)
   ;; A function that is called with each event before it is decoded, or
   ;; NIL.  If it returns :DROP, the event is dropped.
   (decode-hook :initform nil :accessor test-port-decode-hook)
   ;; True if the connection of every window counts as lost.
   (lost-p :initform nil :accessor test-port-lost-p)))

;;; A function that is called before the list of the windows of a test
;;; port is written, or NIL.
(defvar *entries-hook* nil)

(defmethod (setf clim3-framebuffer::zone-entries) :before
    (entries (port test-port))
  (declare (ignore entries))
  (unless (null *entries-hook*)
    (funcall *entries-hook*)))

(define-condition native-failure (error) ())

(defun test-port-windows (port)
  "The number of windows of PORT that exist."
  (count-if #'test-entry-alive (test-port-entries port)))

(defmethod clim3-framebuffer:decode-event :around ((port test-port) event)
  (if (and (not (null (test-port-decode-hook port)))
           (eq (funcall (test-port-decode-hook port) event) :drop))
      nil
      (call-next-method)))

(defmethod clim3-ext:set-text-input ((port test-port) window kind area)
  (declare (ignore window))
  (push (list kind area) (test-port-text-inputs port)))

(defmethod clim3-ext:set-cursor ((port test-port) window cursor)
  (push (list window cursor) (test-port-cursors port)))

(defclass test-entry (clim3-framebuffer:zone-entry)
  ((alive :initform nil :accessor test-entry-alive)
   ;; The arguments of UPDATE-ENTRY-ATTRIBUTES.
   (title :initform nil :accessor test-entry-title)
   (icon :initform nil :accessor test-entry-icon)
   (attribute-updates :initform 0 :accessor test-entry-attribute-updates)))

(defmethod clim3-framebuffer:update-entry-attributes
    ((port test-port) (entry test-entry) title icon)
  (unless (test-entry-alive entry)
    (push :attributes-without-window (test-port-problems port)))
  (incf (test-entry-attribute-updates entry))
  (setf (test-entry-title entry) title
        (test-entry-icon entry) icon))

(defmethod clim3-framebuffer::lost-p ((entry test-entry))
  (test-port-lost-p (clim3-framebuffer::port entry)))

(defmethod clim3-framebuffer:make-zone-entry ((port test-port) zone)
  (let ((entry (make-instance 'test-entry :port port :zone zone)))
    (push entry (test-port-entries port))
    entry))

(defmethod clim3-framebuffer:destroy-zone-entry :before
    ((port test-port) (entry test-entry))
  (unless (null (test-port-destroy-hook port))
    (funcall (test-port-destroy-hook port) entry))
  (when (and (plusp (test-port-destroy-failures port))
             (member (test-port-failing-thread port)
                     (list nil (bt:current-thread))))
    (decf (test-port-destroy-failures port))
    (error 'native-failure)))

(defmethod clim3-framebuffer:realize-zone-entry
    ((port test-port) (entry test-entry) width height)
  (let ((scale (test-port-scale port)))
    (setf (test-entry-alive entry) t
          (clim3-framebuffer:width entry) (floor (+ (* scale width) 1/2))
          (clim3-framebuffer:height entry) (floor (+ (* scale height) 1/2)))
    (clim3-framebuffer:change-window-scale entry scale)))

(defmethod clim3-framebuffer:request-window-size
    ((port test-port) (entry test-entry) width height)
  (setf (test-port-requested-size port) (list width height)))

(defmethod clim3-framebuffer:destroy-zone-entry ((port test-port) (entry test-entry))
  (unless (test-entry-alive entry)
    (push :destroyed-twice (test-port-problems port)))
  (setf (test-entry-alive entry) nil))

(defmethod clim3-framebuffer:present ((port test-port) (entry test-entry) pixel-array)
  (let ((height (array-dimension pixel-array 0))
        (width (array-dimension pixel-array 1)))
    (unless (test-entry-alive entry)
      (push :presented-without-window (test-port-problems port)))
    (unless (and (plusp width) (plusp height))
      (push :presented-empty-array (test-port-problems port)))
    (unless (and (= width (clim3-framebuffer:width entry))
                 (= height (clim3-framebuffer:height entry)))
      (push :presented-wrong-size (test-port-problems port)))
    (push (list entry width height) (test-port-presents port))))

(defun handle-due-timers (port)
  "Handle the timers of PORT that are due, and whatever else is in its mailbox
for the current thread."
  (clim3-framebuffer::fire-due-timers port)
  (loop for event = (clim3-ext:next-event port)
        until (null event)
        do (clim3-framebuffer::dispatch-event port event)))

(defun test-port-present-count (port)
  (length (test-port-presents port)))

(defun set-test-entry-size (entry width height)
  (setf (clim3-framebuffer:width entry) width
        (clim3-framebuffer:height entry) height))

(defun call-with-window (zone width height function)
  "Connect ZONE to a new test port and call FUNCTION with the entry of its window,
which has the size WIDTH, HEIGHT."
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (unwind-protect (funcall function entry)
        (clim3:disconnect zone port)))))

(defmacro with-window ((entry zone width height) &body body)
  `(call-with-window ,zone ,width ,height
                     (lambda (,entry) (declare (ignorable ,entry)) ,@body)))

(defun white-background ()
  (let ((zone (clim3:opaque clim3:+white+)))
    (setf (clim3:depth zone) 1000)
    zone))

(defun ink-box (pixels)
  "The left, right, top and bottom edge of what is not white, or NIL."
  (let ((rows '()) (columns '()))
    (dotimes (row (array-dimension pixels 0))
      (dotimes (column (array-dimension pixels 1))
        (unless (= #xffffff (ldb (byte 24 0) (aref pixels row column)))
          (push row rows)
          (push column columns))))
    (if (null rows)
        nil
        (list (reduce #'min columns) (1+ (reduce #'max columns))
              (reduce #'min rows) (1+ (reduce #'max rows))))))
