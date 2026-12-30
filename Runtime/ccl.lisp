(cl:in-package #:clim3-runtime)

;;; CL:DEFGENERIC makes native generic functions, not instances of
;;; CLOSER-MOP:STANDARD-GENERIC-FUNCTION.
(defun methods-using-classes (function classes)
  (ccl:compute-applicable-methods-using-classes function classes))

(defun make-shared-table (test &key weakness)
  (make-hash-table :test test :shared t :weak weakness))

;;; Serialize the lookups that also install a value.
(defvar *table-lock* (bt:make-recursive-lock "CLIM3 tables"))

(defmacro with-locked-table ((table) &body body)
  (declare (ignore table))
  `(bt:with-recursive-lock-held (*table-lock*) ,@body))

(declaim (inline storage-vector))
(defun storage-vector (array)
  (multiple-value-bind (vector offset) (ccl::array-data-and-offset array)
    (assert (zerop offset))
    vector))

;;; Reproducible on this implementation, not the same stream as on SBCL.
(defun seed-random-state (seed)
  (apply #'ccl::initialize-mrg31k3p-state
         (loop repeat 6
               do (setf seed (ldb (byte 64 0) (+ (* 6364136223846793005 seed) 1)))
               collect (1+ (ldb (byte 30 32) seed)))))

(defun on-restart (function)
  (pushnew function ccl:*lisp-startup-functions*))

(defun install-page (pages index page)
  (if (ccl::conditional-store (svref pages index) 0 page)
      page
      (svref pages index)))

;;; See the file for SBCL for what each of the following guarantees.

;;; True inside of WITH-LEAVING-AS-OUTSIDE if the thread could be left where
;;; the outermost stretch began.
(defvar *leaving-as-outside-p* nil)

(defmacro leaving-allowed-p ()
  '(or (>= (ccl::interrupt-level) 0) *leaving-as-outside-p*))

;;; OUTSIDE-P is a lexical variable for the two macros that are used inside.
(defmacro without-leaving (&body body)
  `(let ((outside-p (leaving-allowed-p)))
     (declare (ignorable outside-p))
     (let ((*leaving-as-outside-p* nil))
       (ccl:without-interrupts ,@body))))

(defmacro with-leaving-allowed (&body body)
  `(let ((ccl::*interrupt-level* (if outside-p 0 -1)))
     ,@body))

(defmacro with-leaving-as-outside (&body body)
  `(let ((*leaving-as-outside-p* outside-p))
     ,@body))

;;; This implementation has no deadlines.
(defmacro without-deadline (&body body)
  `(progn ,@body))

;;; The condition variables of BORDEAUX-THREADS are semaphores here, which
;;; can not wake every thread that waits.  WAITERS has a semaphore for each.
(defstruct (waiting-place (:constructor make-waiting-place (name)))
  (name nil :read-only t)
  (waiters '()))

;;; An interruption that arrives just before the system call that waits does
;;; not end that call, so no call lasts longer than this many seconds.
(defconstant +longest-wait+ 1/10)

(defun wait-with-lock (place lock seconds)
  (let ((semaphore (ccl:make-semaphore)))
    (without-leaving
      (push semaphore (waiting-place-waiters place))
      (ccl:release-lock lock)
      (unwind-protect
           (with-leaving-allowed
             (ccl:timed-wait-on-semaphore
              semaphore (max 0 (min seconds +longest-wait+))))
        (ccl:grab-lock lock)
        (setf (waiting-place-waiters place)
              (delete semaphore (waiting-place-waiters place) :test #'eq))))))

(defun wake-all (place)
  (mapc #'ccl:signal-semaphore (waiting-place-waiters place)))

(defmacro debugger-entry-hook ()
  'cl:*debugger-hook*)

;;; BREAK looks only at the second variable.
;;; Lisp calls neither in the batch mode, the option -b, where it exits.
(defmacro with-debugger-entry-hook ((function) &body body)
  `(let* ((cl:*debugger-hook* ,function)
          (ccl::*break-hook* cl:*debugger-hook*))
     ,@body))

(defun on-save (function)
  (pushnew function ccl:*save-exit-functions*))

(defun on-exit (function)
  (pushnew function ccl:*lisp-cleanup-functions*))

(defconstant +open-read-only+ 0)
(defconstant +open-write-only+ 1)
(defconstant +nonblocking-flag+ 2048)
(defconstant +set-descriptor-flags+ 2)
(defconstant +close-on-exec+ 1)
(defconstant +error-interrupted+ 4)
(defconstant +error-try-again+ 11)
(defconstant +kill-signal+ 9)

(defstruct (running-program (:copier nil))
  (lock (ccl:make-lock "program"))
  (pid nil)
  (fd nil)
  (killed-p nil))

(defun start-program (program arguments)
  (let ((strings (cons (if (pathnamep program)
                           (ccl:native-translated-namestring program)
                           (coerce (string program) 'simple-string))
                       (mapcar (lambda (argument)
                                 (coerce (string argument) 'simple-string))
                               arguments)))
        (encoding (ccl::get-character-encoding :utf-8))
        (in-fd nil)
        (out-fd nil)
        (read-fd nil)
        (write-fd nil)
        (handle (make-running-program)))
    (ccl:without-interrupts
      (unwind-protect
           (progn
             (setf in-fd (ccl::fd-open "/dev/null" +open-read-only+)
                   out-fd (ccl::fd-open "/dev/null" +open-write-only+))
             (when (or (< in-fd 0) (< out-fd 0))
               (error "Could not open /dev/null."))
             (multiple-value-setq (read-fd write-fd) (ccl::pipe))
             (when (minusp (ccl::fd-set-flag read-fd +nonblocking-flag+))
               (error "Could not make the program pipe nonblocking."))
             (dolist (fd (list read-fd write-fd))
               (when (minusp (ccl:external-call "fcntl" :int fd :int +set-descriptor-flags+
                                                :int +close-on-exec+ :int))
                 (error "Could not set close-on-exec on the program pipe.")))
             (ccl::with-string-vector (argv strings encoding)
               (let ((child (ccl:external-call "fork" :int)))
                 (cond ((zerop child)
                        (ccl::exec-with-io-redirection
                         in-fd write-fd out-fd argv))
                       ((> child 0)
                        (ccl:external-call "setpgid" :int child :int child :int)
                        (setf (running-program-pid handle) child
                              (running-program-fd handle) read-fd))
                       (t
                        (error "Could not start ~A." program)))))
             handle)
        (when (and in-fd (>= in-fd 0)) (ccl::fd-close in-fd))
        (when (and out-fd (>= out-fd 0)) (ccl::fd-close out-fd))
        (when write-fd (ccl::fd-close write-fd))
        (when (and (null (running-program-pid handle)) read-fd)
          (ccl::fd-close read-fd))))))

(defun program-output (program)
  program)

(defun read-octets (buffer output seconds)
  (check-type buffer (simple-array (unsigned-byte 8) (*)))
  (let ((fd (running-program-fd output))
        (position 0)
        (limit (length buffer))
        (end (+ (get-internal-real-time)
                (ceiling (* seconds internal-time-units-per-second)))))
    (ccl::%stack-block ((chunk 4096))
      (loop while (and (< position limit) (not (running-program-killed-p output)))
            for left = (- end (get-internal-real-time))
            for count = (if (plusp left)
                            (ccl::fd-read fd chunk (min 4096 (- limit position)))
                            (error "There was no answer in time."))
            do (cond ((plusp count)
                      (ccl::%copy-ptr-to-ivector chunk 0 buffer position count)
                      (incf position count))
                     ((zerop count)
                      (return position))
                     ((or (= count (- +error-try-again+))
                          (= count (- +error-interrupted+)))
                      (ccl::fd-input-available-p
                       fd (min 100 (ceiling (* 1000 left) internal-time-units-per-second))))
                     (t
                      (error "Could not read from program output (~D)." (- count))))
            finally (return position)))))

(defun kill-program (program)
  (ccl:with-lock-grabbed ((running-program-lock program))
    (setf (running-program-killed-p program) t)
    (let ((pid (running-program-pid program)))
      (unless (null pid)
        (ccl::int-errno-call
         (ccl:external-call "kill" :int (- pid) :int +kill-signal+ :int))
        (ccl::int-errno-call
         (ccl:external-call "kill" :int pid :int +kill-signal+ :int))))))

(defun end-program (program)
  (kill-program program)
  (let ((wait-pgid nil))
    (ccl:with-lock-grabbed ((running-program-lock program))
      (let ((pid (running-program-pid program)))
        (unless (null pid)
          (ccl:rlet ((status :int))
            (loop for result = (ccl::int-errno-call
                                (ccl:external-call "waitpid"
                                                   :int pid
                                                   :address status
                                                   :int 0
                                                   :int))
                  until (or (= result pid)
                            (and (< result 0)
                                 (/= result (- +error-interrupted+))))))
          (setf (running-program-pid program) nil
                wait-pgid pid)))
      (let ((fd (running-program-fd program)))
        (unless (null fd)
          (setf (running-program-fd program) nil)
          (ccl::fd-close fd))))
    (unless (null wait-pgid)
      (loop repeat 200
            while (zerop (ccl::int-errno-call
                          (ccl:external-call "kill" :int (- wait-pgid) :int 0 :int)))
            do (sleep 1/1000)))))
