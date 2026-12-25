(cl:in-package #:clim3-properties)

;;; Applications that are run on a script, one inside a command of the other.
;;; An operation is a list of its kind and a number that selects one of the
;;; applications that are running.

(defclass nested-application (clim3:standard-application)
  ((window :initform (clim3:opaque (aref *zone-colors* 1)) :reader nested-window)
   ;; How many times the application refuses to exit.
   (vetoes :initarg :vetoes :accessor nested-vetoes)
   (handles-errors-p :initarg :handles-errors-p :reader nested-handles-errors-p))
  (:default-initargs
   :command-table (clim3:make-command-table
                   :commands '(step-run step-fail step-ask step-nest clim3:quit)
                   :keystrokes '((((#\r)) step-run) (((#\f)) step-fail)
                                 (((#\a)) step-ask) (((#\n)) step-nest)
                                 (((#\q)) clim3:quit)))))

(defvar *running*)
(defvar *log*)
(defvar *vetoes*)
(defvar *handles-errors-p*)

(defun log-completion (kind)
  (push (list kind (position clim3:*application* *running*)) *log*))

(defmethod clim3:make-application-window ((application nested-application))
  (nested-window application))

(defmethod clim3:redisplay-application ((application nested-application))
  (log-completion :redisplay))

(defmethod clim3:exit-application :around ((application nested-application))
  (if (plusp (nested-vetoes application))
      (decf (nested-vetoes application))
      (call-next-method)))

(defmethod clim3:handle-command-error ((application nested-application) condition)
  (declare (ignore condition))
  (when (nested-handles-errors-p application)
    (clim3:abort)))

(defun run-nested-application ()
  (let* ((application (make-instance 'nested-application
                                     :vetoes (or (nth (length *running*) *vetoes*) 0)
                                     :handles-errors-p *handles-errors-p*))
         (*running* (append *running* (list application))))
    (clim3:run-application application :port clim3:*port*)))

(clim3:define-command step-run ()
  (log-completion :command))

(clim3:define-command step-fail ()
  (error "This command always fails."))

(clim3:define-command step-ask ((number integer))
  (declare (ignore number))
  (log-completion :command))

(clim3:define-command step-nest ()
  (run-nested-application)
  (log-completion :command))

(define-generator gen-application-operation () #'consp
  (tuple (gen-member :run :run :fail :ask :supply :escape :nest :nest :close :exit :quit)
         (gen-natural)))

(defun selected-application (index)
  (nth (mod index (length *running*)) *running*))

(defun perform-application-operation (kind index)
  (flet ((key (character)
           (clim3:handle-key-press clim3:*key-handler* (char-code character) 0)))
    (ecase kind
      (:run (key #\r))
      (:fail (key #\f))
      (:ask (key #\a))
      (:nest (key #\n))
      (:quit (key #\q))
      (:escape (key #\Esc))
      (:supply (clim3:supply 1))
      (:exit (clim3:exit-application (selected-application index)))
      (:close (clim3-framebuffer:handle-close-request
               (clim3-framebuffer:find-zone-entry
                clim3:*port* (clim3-ext:root-zone
                              (nested-window (selected-application index)))))))))

(defun expected-application-log (operations vetoes)
  "The log, how many times a window was painted, and true if the outermost
application exits. A frame is a list of the vetoes that remain, whether an
argument is being acquired, and whether the window shows a question; the
innermost one is last. A window is painted when it is opened, and when a question
appears or goes away."
  (let ((frames '()) (log '()) (painted 0))
    (labels ((complete ()
               (push (list :command (1- (length frames))) log)
               (push (list :redisplay (1- (length frames))) log))
             (enter ()
               (incf painted)
               (setf frames
                     (append frames
                             (list (list (or (nth (length frames) vetoes) 0) nil nil)))))
             (paint ()
               (dolist (frame frames)
                 (unless (eq (second frame) (third frame))
                   (setf (third frame) (second frame))
                   (incf painted))))
             (leave (index)
               (setf frames (subseq frames 0 index))
               (when frames (complete)))
             (veto-p (frame)
               (when (plusp (first frame))
                 (decf (first frame)))))
      (enter)
      (loop for (kind number) in operations
            while frames
            do (let* ((top (alexandria:lastcar frames))
                      (asking-p (second top))
                      (index (mod number (length frames)))
                      (selected (nth index frames)))
                 (classify (list kind (length frames)))
                 (case kind
                   (:exit (unless (veto-p selected) (leave index)))
                   (:close (cond ((veto-p selected)
                                  (setf frames (subseq frames 0 (1+ index))
                                        (second selected) nil))
                                 (t (leave index))))
                   (:escape (setf (second top) nil))
                   (:supply (when asking-p
                              (setf (second top) nil)
                              (complete)))
                   (t (unless asking-p
                        (ecase kind
                          (:run (complete))
                          (:fail)
                          (:ask (setf (second top) t))
                          (:nest (enter))
                          (:quit (if (veto-p top)
                                     (push (list :redisplay (1- (length frames))) log)
                                     (leave (1- (length frames)))))))))
               (paint))))
    (values (reverse log) painted (null frames))))

(defproperty application.runs-and-exits-like-model
    ((operations (list (gen-application-operation)))
     (vetoes (list (gen-integer-in 0 2) :max-length 3))
     (handles-errors-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (let* ((clim3:*port*
           (make-instance 'scripted-port
            :script (loop for (kind index) in operations
                          collect (let ((kind kind) (index index))
                                    (lambda ()
                                      (perform-application-operation kind index))))))
         (key-handler (make-instance 'clim3:null-key-handler))
         (button-handler (make-instance 'clim3:null-button-handler))
         (clim3:*key-handler* key-handler)
         (clim3:*button-handler* button-handler)
         (*running* '())
         (*log* '())
         (*vetoes* vetoes)
         (*handles-errors-p* handles-errors-p)
         (outcome
           (catch 'end-of-script
             (handler-bind ((error (lambda (condition)
                                     (when (and (typep condition 'simple-error)
                                                (not handles-errors-p))
                                       (invoke-restart (find-restart 'abort))))))
               (run-nested-application))
             :returned)))
    (multiple-value-bind (log painted returned-p)
        (expected-application-log operations vetoes)
      (holds (eq outcome (if returned-p :returned :end-of-script)))
      (holds (equal (reverse *log*) log))
      (holds (= (test-port-present-count clim3:*port*) painted))
      (holds (null (clim3-framebuffer:zone-entries clim3:*port*)))
      (holds (null (test-port-problems clim3:*port*)))
      (holds (eq clim3:*key-handler* key-handler))
      (holds (eq clim3:*button-handler* button-handler)))))

;;; Ports that RUN-APPLICATION makes, and threads.

(defvar *next-script* '())

(defmethod clim3:make-port ((display-server (eql :scripted)))
  (make-instance 'scripted-port :script *next-script*))

(5am:def-test application.new-process (:suite :clim3.properties.application)
  (let ((application (make-instance 'nested-application
                                    :vetoes 0 :handles-errors-p nil))
        (previous (uiop:getenv "CLIM3_DISPLAY_SERVER"))
        (seen nil))
    (setf *next-script*
          (list (lambda ()
                  (setf seen (list (bt:current-thread) clim3:*application*
                                   (type-of clim3:*port*)))
                  (clim3:quit))))
    (unwind-protect
         (progn
           (setf (uiop:getenv "CLIM3_DISPLAY_SERVER") "scripted")
           (let ((thread (clim3:run-application application :new-process t)))
             (bt:join-thread thread)
             (5am:is (equal (list thread application 'scripted-port) seen))))
      (setf (uiop:getenv "CLIM3_DISPLAY_SERVER") (or previous "")
            *next-script* '()))))
