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
