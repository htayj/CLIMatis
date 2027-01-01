(cl:in-package #:clim3-properties)

(clim3:define-rendition sample-heading ()
  :text-style (clim3:make-text-style :fixed nil :larger)
  :underline t)

(clim3:define-rendition sample-title (:inherit sample-heading)
  :text-style (clim3:make-text-style nil :bold :larger)
  :underline nil)

(5am:test (application.partial-renditions :suite :clim3.properties.application)
  (let ((first (clim3-gadgets:make-theme :default))
        (other (clim3-gadgets:make-theme :default))
        (base (clim3:make-text-style :sans :roman 10)))
    (setf (clim3:find-rendition 'sample-heading first)
          (clim3:make-rendition :foreground-ink clim3:+red+
                                :background-ink clim3:+blue+))
    (clim3-gadgets:with-theme (first)
      (let* ((title (clim3-ext:effective-rendition 'sample-title base))
             (style (clim3:rendition-text-style title))
             (inverse (clim3:make-rendition :inverse-video t))
             (marked (clim3-ext:effective-rendition (list 'sample-title inverse) base)))
        (5am:is (eq :fixed (clim3:family style)))
        (5am:is (eq :bold (clim3:face style)))
        (5am:is (= (* 10 6/5 6/5) (clim3:size style)))
        (5am:is (null (clim3:rendition-underline title)))
        (5am:is (eq clim3:+red+ (clim3:rendition-foreground-ink title)))
        (5am:is (eq clim3:+red+ (clim3:rendition-background-ink marked)))
        (5am:is (eq clim3:+blue+ (clim3:rendition-foreground-ink marked)))
        (5am:is (null (clim3:rendition-background-ink
                       (clim3:merge-renditions (clim3:make-rendition :background-ink nil)
                                               title))))))
    (5am:is (null (clim3:rendition-background-ink
                   (clim3:find-rendition 'sample-title other))))
    (setf (clim3:find-rendition 'sample-heading first) nil)
    (5am:is (null (clim3:rendition-foreground-ink
                   (clim3:find-rendition 'sample-title first))))))

(5am:test (application.invalid-rendition-graph :suite :clim3.properties.application)
  (5am:signals clim3:unknown-rendition (clim3:find-rendition (gensym)))
  (5am:signals clim3:rendition-cycle
    (clim3:define-rendition sample-heading (:inherit sample-title)))
  ;; A failed redefinition must leave children usable.
  (5am:is (eq :bold (clim3:face (clim3:rendition-text-style
                                 (clim3:find-rendition 'sample-title))))))

;;; A role edit must change an existing child without changing a separately
;;; themed application's output or re-running its output function.
(defclass themed-sample (clim3:standard-application) ())

(defmethod clim3:make-application-window ((app themed-sample))
  (clim3:frame 100 100 100 40 40 40
               (clim3:pile* (clim3:top-left
                             (clim3:paragraph "Test" :rendition 'sample-title))
                            (clim3:opaque clim3:+white+))))

(5am:test (application.live-rendition :suite :clim3.properties.application)
  (let* ((app (make-instance 'themed-sample))
         (original clim3-gadgets:*theme*)
         (theme (clim3-gadgets:make-theme :default))
         (port (make-instance 'scripted-port))
         (before nil))
    (flet ((pixels () (copy-pixels (first (clim3-framebuffer:zone-entries port)))))
      (setf (scripted-port-script port)
            (list (lambda ()
                    (setf before (pixels))
                    (setf (clim3:find-rendition 'sample-heading theme)
                          (clim3:make-rendition :foreground-ink clim3:+red+)))
                  (lambda ()
                    (5am:is (not (equalp before (pixels))))
                    (clim3:set-application-theme app (clim3-gadgets:make-theme :default)))
                  (lambda ()
                    (5am:is (equalp before (pixels)))
                    (clim3:quit))))
      (clim3-gadgets:with-theme (theme)
        (clim3:run-application app :port port)
        (5am:is (eq theme clim3-gadgets:*theme*)))
      (5am:is (eq original clim3-gadgets:*theme*))
      (5am:is (null (clim3:set-application-theme app theme))))))

(5am:def-test application.nested-themes (:suite :clim3.properties.application)
  ;; The two applications initially share *the same object*.  Changing the
  ;; outer run by a posted callback must not assign to the inner binding.
  (let* ((outer (make-instance 'themed-sample))
         (inner (make-instance 'themed-sample))
         (common (clim3-gadgets:make-theme :default))
         (replacement (clim3-gadgets:make-theme :cadr))
         (port (make-instance 'scripted-port)))
    (setf (scripted-port-script port)
          (list (lambda () (clim3:run-application inner :port port))
                (lambda ()
                  (5am:is (clim3:set-application-theme outer replacement))
                  (handle-posted-events port)
                  (5am:is (eq replacement (clim3:application-theme outer)))
                  (5am:is (eq common (clim3:application-theme inner)))
                  (5am:is (eq common clim3-gadgets:*theme*))
                  (clim3:quit))
                (lambda ()
                  (5am:is (eq replacement clim3-gadgets:*theme*))
                  (clim3:quit))))
    (clim3-gadgets:with-theme (common)
      (clim3:run-application outer :port port)
      (5am:is (eq common clim3-gadgets:*theme*)))))

(defclass marked-output-application (clim3:standard-application)
  ((view :accessor marked-view)
   (surface :accessor marked-surface)))

(defmethod clim3:make-application-window ((app marked-output-application))
  (let* ((output (clim3:transcript :wrap t))
         (stream (clim3:make-text-output-stream output))
         (surface (clim3-gadgets::selectable-output output))
         (view (clim3:vscroll surface)))
    (dotimes (i 30)
      (format stream "line ~D~%" i))
    (setf (marked-surface app) surface (marked-view app) view)
    (clim3:frame 160 160 160 70 70 70 view)))

(5am:def-test application.switch-with-marked-output (:suite :clim3.properties.application)
  (let* ((app (make-instance 'marked-output-application))
         (port (make-instance 'scripted-port)))
    (flet ((entry () (first (clim3-framebuffer:zone-entries port)))
           (selected () (clim3-gadgets::output-selection-string (marked-surface app))))
      (setf (scripted-port-script port)
            (list (lambda ()
                    (5am:is (clim3:focus (marked-surface app)))
                    (type-keystroke (entry) '(:right :shift)))
                  (lambda ()
                    (5am:is (equal "l" (selected)))
                    (clim3:scroll-to (marked-view app) nil 42))
                  (lambda ()
                    (5am:is (= 42 (clim3-ext:scroll-position (marked-view app) :vertical)))
                    (clim3:set-application-theme app (clim3-gadgets:make-theme :genera)))
                  (lambda ()
                    (5am:is (= 42 (clim3-ext:scroll-position (marked-view app) :vertical)))
                    (5am:is (eq (marked-surface app)
                                (clim3:focused-zone (clim3-framebuffer:zone (entry)))))
                    (5am:is (equal "l" (selected)))
                    (type-keystroke (entry) '(:right :shift))
                    (5am:is (equal "li" (selected)))
                    (clim3:quit))))
      (clim3:run-application app :port port))))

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
        (theme (make-instance 'clim3-gadgets-default::theme))
        (seen nil))
    (setf *next-script*
          (list (lambda ()
                  (setf seen (list (bt:current-thread) clim3:*application*
                                   (type-of clim3:*port*) clim3-gadgets:*theme*))
                  (clim3:quit))))
    (unwind-protect
         (progn
           (setf (uiop:getenv "CLIM3_DISPLAY_SERVER") "scripted")
           (let ((thread (clim3-gadgets:with-theme (theme)
                           (clim3:run-application application :new-process t))))
             (bt:join-thread thread)
             (5am:is (equal (list thread application 'scripted-port theme) seen))))
      (setf (uiop:getenv "CLIM3_DISPLAY_SERVER") (or previous "")
            *next-script* '()))))

;;; An application in a new thread: its place is taken before the thread is
;;; made, and the caller goes on when the application can be found.

(defmethod clim3:make-port ((display-server (eql :slow-scripted)))
  (sleep 0.05)
  (make-instance 'scripted-port :script *next-script*))

(defmethod clim3:make-port ((display-server (eql :failing)))
  (error "This display server always fails."))

(defmethod clim3:make-port ((display-server (eql :killing)))
  (end-this-thread))

(defun call-with-claim (replacement function)
  "Call FUNCTION while REPLACEMENT is called in place of CLAIM-ENTRY."
  (let ((original (fdefinition 'clim3-application::claim-entry)))
    (unwind-protect
         (progn
           (setf (fdefinition 'clim3-application::claim-entry) replacement)
           (funcall function))
      (setf (fdefinition 'clim3-application::claim-entry) original))))

(defclass started-application (clim3:standard-application) ())

(defmethod clim3:make-application-window ((application started-application))
  (clim3:sponge))

(defun call-with-display-server (name function)
  (let ((previous (uiop:getenv "CLIM3_DISPLAY_SERVER")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "CLIM3_DISPLAY_SERVER") name)
           (funcall function))
      (setf (uiop:getenv "CLIM3_DISPLAY_SERVER") (or previous "")
            *next-script* '()))))

(defun call-with-thread-start (replacement function)
  "Call FUNCTION while threads of applications are started by REPLACEMENT,
which gets the original function as its first argument."
  (let ((original (fdefinition 'clim3-application::start-thread)))
    (unwind-protect
         (progn
           (setf (fdefinition 'clim3-application::start-thread)
                 (lambda (&rest arguments) (apply replacement original arguments)))
           (funcall function))
      (setf (fdefinition 'clim3-application::start-thread) original))))

(defun signals-error-p (function)
  (nth-value 1 (ignore-errors (funcall function))))

(defvar *checking-reservation-p* nil)

(defun check-reserved (application port)
  "The thread of APPLICATION is being made."
  (let ((entry (clim3-application::find-entry application)))
    (holds (not (null entry)) "The place is not taken before the thread is made.")
    (holds (null (clim3-application::entry-thread entry)))
    (holds (null (clim3:find-application 'started-application)))
    (holds (null (applications-of 'started-application)))
    (holds (null (clim3:call-in-application application (constantly nil)))
           "A function is posted for an application that has no thread yet.")
    (holds (signals-error-p
            (lambda () (clim3:run-application application :port port))))
    (unless (null port)
      (let ((other (make-instance 'started-application)))
        (holds (signals-error-p
                (lambda () (clim3:run-application other :port port :new-process t))))
        (holds (null (clim3-application::find-entry other)))))))

(defproperty application.a-new-thread-has-its-place-first
    ((end (gen-member :runs :no-port :no-thread
                      :killed-at-once :killed-claiming :killed-without-port))
     (given-port-p (gen-boolean)))
    (:suite :clim3.properties.application)
  (let* ((application (make-instance 'started-application))
         (gate (bt:make-semaphore))
         (script (list (lambda ()
                         (bt:wait-on-semaphore gate :timeout 20)
                         (clim3:exit-application application))))
         (port (if given-port-p (make-instance 'scripted-port :script script) nil))
         (end (if (and given-port-p (member end '(:no-port :killed-without-port)))
                  :runs
                  end))
         (thread nil)
         (threads '())
         (nested-p nil))
    (flet ((start ()
             (setf thread (clim3:run-application
                           application :port port :new-process t))))
      (call-with-application-list
       (lambda ()
         (call-with-display-server
          (case end
            (:no-port "failing")
            (:killed-without-port "killing")
            (t "slow-scripted"))
          (lambda ()
            (setf *next-script* script)
            (call-with-thread-start
             (lambda (original function name)
               (when *checking-reservation-p*
                 (setf nested-p t)
                 (error "A thread is started for an application that has no place."))
               (let ((*checking-reservation-p* t))
                 (check-reserved application port))
               ;; A thread that a defect leaves behind must not end the tests.
               (flet ((start-thread (function)
                        (let ((thread (funcall original
                                               (lambda () (ignore-errors (funcall function)))
                                               name)))
                          (push thread threads)
                          thread)))
                 (case end
                   (:no-thread (error "No thread can be made."))
                   (:killed-at-once (start-thread #'end-this-thread))
                   (t (start-thread function)))))
             (lambda ()
               (unwind-protect
                    (cond ((eq end :runs)
                           (start)
                           (holds (eq (clim3:find-application 'started-application)
                                      application)
                                  "The application is not found when its thread is returned.")
                           (holds (not (null (clim3:port application))))
                           (holds (eq (clim3-application::entry-thread
                                       (clim3-application::find-entry application))
                                      thread)))
                          ((eq end :killed-claiming)
                           (call-with-claim
                            (lambda (entry)
                              (declare (ignore entry))
                              (end-this-thread))
                            (lambda ()
                              (holds (signals-error-p #'start)
                                     "A thread that is killed counts as started."))))
                          (t
                           (let ((clim3-application::*start-check-interval* 1/20))
                             (holds (signals-error-p #'start)
                                    "The error of the start is not signaled in the caller."))))
                 (bt:signal-semaphore gate)
                 (dolist (thread threads)
                   (join-thread-quietly thread)))))
            (holds (not nested-p)
                   "A thread is started for an application on a port that is reserved.")
            (holds (null (clim3-application::find-entry application)))
            (holds (null (clim3:port application)))
            (holds (or (null port) (not (clim3-ext:destroyed-p port)))
                   "A port that was given is destroyed."))))))))

(defproperty application.a-new-thread-has-the-variables-of-its-caller
    ((base (gen-integer-in 2 36))
     (keyword-p (gen-boolean)))
    (:suite :clim3.properties.application)
  (let ((application (make-instance 'started-application))
        (output (make-string-output-stream))
        (package (find-package (if keyword-p :keyword :clim3-properties)))
        (seen nil))
    (call-with-application-list
     (lambda ()
       (call-with-display-server
        "scripted"
        (lambda ()
          (setf *next-script*
                (list (lambda ()
                        (setf seen (list *print-base* *read-base* *package*
                                         *standard-output*))
                        (clim3:exit-application application))))
          (let ((*print-base* base)
                (*read-base* base)
                (*package* package)
                (*standard-output* output))
            (bt:join-thread (clim3:run-application application :new-process t)))))))
    (holds (equal seen (list base base package output)))))

;;; The list of running applications. Each thread runs applications inside each
;;; other on a port of its own, and each run ends in one of several ways.

(defclass listed-application (clim3:standard-application)
  ((opened-p :initform nil :accessor opened-p)))

(defclass other-listed-application (listed-application) ())

(defmethod clim3:make-application-window ((application listed-application))
  (setf (opened-p application) t)
  (clim3:sponge))

(defclass exit-on-blur (clim3:wrap clim3:focusable) ())

(defmethod clim3:focus-lost progn ((field exit-on-blur))
  (clim3:exit-application clim3:*application*))

(defproperty application.exit-during-disconnect
    ((others (gen-integer-in 0 3)))
    (:suite :clim3.properties.application :cost :stateful)
  (let ((port (make-instance 'scripted-port))
        (application (make-instance 'listed-application))
        (field (make-instance 'exit-on-blur :child (clim3:brick 50 30))))
    (setf (scripted-port-script port)
          (list (lambda ()
                  (loop repeat others do (clim3:open-window application (clim3:sponge)))
                  (let ((window (clim3:open-window application field)))
                    (clim3:focus field)
                    (holds (eq field (clim3:focused-zone window))))
                  (clim3:exit-application application))))
    (clim3:run-application application :port port)
    (holds (null (clim3-application::windows application)))
    (holds (null (clim3-framebuffer:zone-entries port)))
    (holds (not (clim3-ext:destroyed-p port)))))

(defun applications-of (class)
  (let ((applications '()))
    (clim3:map-over-applications
     (lambda (application)
       (when (typep application class) (push application applications))))
    (reverse applications)))

(defun check-listed (port running)
  "RUNNING has the applications of PORT, innermost one first."
  (holds (equal (remove port (applications-of 'listed-application)
                        :key #'clim3:port :test-not #'eq)
                (reverse running)))
  (holds (eq (clim3:find-application 'listed-application :port port)
             (alexandria:lastcar running)))
  (holds (eq (clim3:find-application 'other-listed-application :port port)
             (find 'other-listed-application running :key #'type-of :from-end t))))

(defproperty application.a-window-has-one-owner
    ((other-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (let ((port (make-instance 'scripted-port))
        (owner (make-instance 'listed-application))
        (other (make-instance 'listed-application))
        (window (clim3:window (clim3:sponge))))
    (flet ((try-again (application)
             (holds (handler-case (progn (clim3:open-window application window) nil)
                      (simple-error () t)))))
      (setf (scripted-port-script port)
            (list (lambda ()
                    (clim3:open-window owner window)
                    (let ((entry (clim3-framebuffer:find-zone-entry port window)))
                      (if other-p
                          (clim3:run-application other :port port)
                          (try-again owner))
                      (holds (eq port (clim3-ext:parent window)))
                      (holds (eq entry (clim3-framebuffer:find-zone-entry port window)))
                      (holds (= 1 (count window (clim3-application::windows owner)))))
                    (clim3:exit-application owner))
                  (lambda ()
                    (try-again other)
                    (clim3:exit-application other))))
      (clim3:run-application owner :port port)
      (holds (null (clim3-framebuffer:zone-entries port))))))

(defproperty application.a-close-is-for-one-opening
    ((reopen-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (let ((port (make-instance 'scripted-port))
        (application (make-instance 'listed-application)))
    (setf (scripted-port-script port)
          (list (lambda ()
                  (let ((other (clim3:open-window application (clim3:sponge)))
                        (window (clim3:open-window application (clim3:sponge))))
                    (clim3-framebuffer:handle-close-request
                     (clim3-framebuffer:find-zone-entry port window))
                    (clim3:close-window application other)
                    (when reopen-p
                      (clim3:close-window application window)
                      (clim3:open-window application window))
                    (handle-posted-events port)
                    (holds (eq reopen-p (eq port (clim3-ext:parent window))))
                    (clim3:exit-application application)))))
    (clim3:run-application application :port port)))

(defun check-calls-in-applications (port running)
  "Functions that are posted for RUNNING are called with the right application."
  (let ((called '()))
    (dolist (application running)
      (holds (clim3:call-in-application
              application (lambda () (push clim3:*application* called)))))
    (handle-posted-events port)
    (holds (equal called (reverse running)))))

(defun run-listed-applications (kinds)
  "Run an application for each one of KINDS, inside each other. Return true if
none of them can be reached afterwards."
  (let ((port (make-instance 'scripted-port)) (late-calls 0))
    (labels ((run (kinds running)
               (destructuring-bind ((other-p end) &rest rest) kinds
                 (let* ((application (make-instance (if other-p
                                                        'other-listed-application
                                                        'listed-application)))
                        (running (cons application running)))
                   (holds (null (clim3:port application)))
                   (setf (scripted-port-script port)
                         (list (lambda ()
                                 (check-listed port running)
                                 (check-calls-in-applications port running)
                                 (holds (nth-value 1 (ignore-errors
                                                      (clim3:run-application
                                                       application :port port))))
                                 (when rest
                                   (run rest running)
                                   (check-listed port running))
                                 (clim3:call-in-application
                                  application (lambda () (incf late-calls)))
                                 (ecase end
                                   (:exit (clim3:exit-application application))
                                   (:throw (throw application nil))
                                   (:error (error "This function always fails."))))))
                   (handler-case (clim3:run-application application :port port)
                     (simple-error () nil))
                   (holds (null (clim3:port application)))
                   (holds (null (member application
                                        (applications-of 'listed-application))))
                   (holds (null (clim3:call-in-application application #'list)))
                   (when (rest running)
                     (handle-posted-events port))))))
      (when kinds
        (run kinds '())))
    (handle-posted-events port)
    (zerop late-calls)))

(defproperty application.running-applications-are-listed
    ((threads (list (list (tuple (gen-boolean) (gen-member :exit :throw :error))
                          :max-length 3)
                    :max-length 4)))
    (:suite :clim3.properties.application :cost :stateful)
  (call-with-application-list
   (lambda ()
     (flet ((start (kinds)
              (bt:make-thread (lambda ()
                                (handler-case (run-listed-applications kinds)
                                  (property-violation (condition) condition)))
                              :name "applications")))
       (let ((results (mapcar #'bt:join-thread (mapcar #'start threads))))
         (holds (every (lambda (result) (eq result t)) results) "~{~A~%~}" results)
         (holds (null (applications-of 'listed-application))))))))

(defproperty application.a-port-belongs-to-one-thread
    ((looping-p (gen-boolean)))
    (:suite :clim3.properties.application)
  (let ((port (make-instance (if looping-p 'test-port 'scripted-port)))
        (first (make-instance 'listed-application))
        (second (make-instance 'listed-application))
        (results '()))
    (flet ((try ()
             (push (bt:join-thread
                    (bt:make-thread
                     (lambda ()
                       (handler-case (clim3:run-application second :port port)
                         (error () :refused)))
                     :name "second application"))
                   results)
             (holds (null (clim3:port second)))
             (holds (not (opened-p second)))
             (holds (= (length (clim3-framebuffer:zone-entries port)) 1))
             (clim3:exit-application first)))
      (cond (looping-p
             (clim3:connect (clim3:wrap) port)
             (clim3:call-in-event-loop port (lambda () (catch first (try)) (throw first nil)))
             (catch first (clim3:event-loop port)))
            (t
             (setf (scripted-port-script port) (list #'try))
             (call-with-application-list
              (lambda () (clim3:run-application first :port port)))))
      (holds (equal results '(:refused))))))

(defproperty application.an-idle-port-forgets-its-application
    ((count (gen-integer-in 1 3)))
    (:suite :clim3.properties.application :cost :stateful)
  (let ((port (make-instance 'scripted-port)))
    (loop repeat count
          for application = (make-instance 'listed-application)
          for inner = (make-instance 'listed-application)
          for state = (clim3-presentation:state-of-port port)
          do (setf (scripted-port-script port)
                   (list (lambda () (clim3:run-application inner :port port))
                         (lambda ()
                           (holds (eq inner (first (clim3-presentation::key state))))
                           (clim3:exit-application inner))
                         (lambda ()
                           (holds (eq application (first (clim3-presentation::key state))))
                           (clim3:exit-application application))))
             (clim3:run-application application :port port)
             (holds (eq state (clim3-presentation:state-of-port port)))
             (holds (null (clim3-presentation::key state))))))

;;; An error is for the application that signals it, although the others are on the stack.

(defclass asked-application (listed-application)
  ((times-asked :initform 0 :accessor times-asked))
  (:default-initargs
   :command-table (clim3:make-command-table :commands '(fail-and-go-on))))

(defmethod clim3:handle-command-error ((application asked-application) condition)
  (declare (ignore condition))
  (incf (times-asked application)))

(clim3:define-command fail-and-go-on ()
  (with-simple-restart (go-on "Go on.")
    (error "This command always fails.")))

(defproperty application.errors-are-for-their-application
    ((count (gen-integer-in 1 4))
     (errors (list (tuple (gen-boolean) (gen-natural)) :max-length 5)))
    (:suite :clim3.properties.application)
  "Each error is one of a command of the innermost application, or one of a function
that was posted for any of them."
  (let* ((port (make-instance 'scripted-port))
         (applications (loop repeat count collect (make-instance 'asked-application)))
         (innermost (alexandria:lastcar applications))
         (expected (make-list count :initial-element 0)))
    (labels ((posted (application)
               (lambda ()
                 (clim3:call-in-application application #'fail-and-go-on)
                 (handle-posted-events port)))
             (run (rest)
               (setf (scripted-port-script port)
                     (if (rest rest)
                         (list (lambda ()
                                 (run (rest rest))
                                 (clim3:exit-application (first rest))))
                         (append (loop for (command-p index) in errors
                                       collect (if command-p
                                                   (supply-action 'fail-and-go-on)
                                                   (posted (nth (mod index count)
                                                                applications))))
                                 (list (lambda ()
                                         (clim3:exit-application innermost))))))
               (clim3:run-application (first rest) :port port)))
      (loop for (command-p index) in errors
            do (incf (nth (if command-p (1- count) (mod index count)) expected)))
      (call-with-application-list
       (lambda ()
         (handler-bind ((simple-error
                          (lambda (condition)
                            (let ((restart (find-restart 'go-on condition)))
                              (unless (null restart)
                                (invoke-restart restart))))))
           (run applications))))
      (holds (equal (mapcar #'times-asked applications) expected)))))

;;; An error in a form that the user has typed is one of the command that evaluates it.

(5am:test (application.an-error-in-a-form-is-for-the-application
           :suite :clim3.properties.application)
  (let ((port (make-instance 'scripted-port))
        (application (make-instance 'asked-application
                                    :command-table (clim3:make-command-table
                                                    :commands '(clim3:evaluate-form))))
        (action (list 'clim3:evaluate-form '(fail-and-go-on))))
    (setf (scripted-port-script port)
          (list (supply-action action) (supply-action action)
                (lambda () (clim3:exit-application application))))
    (call-with-application-list
     (lambda ()
       (handler-bind ((simple-error
                        (lambda (condition)
                          (let ((restart (find-restart 'go-on condition)))
                            (unless (null restart)
                              (invoke-restart restart))))))
         (let ((*standard-output* (make-broadcast-stream)))
           (clim3:run-application application :port port)))))
    (5am:is (= 2 (times-asked application)))))

;;; A function that is called for an application while a command waits for an argument has
;;; nothing to do with that request, and can ask for something itself.

(defclass asking-application (listed-application)
  ((question-type :initarg :question-type :reader question-type)
   (answers :initform '() :accessor answers)
   (numbers :initform '() :accessor numbers))
  (:default-initargs
   :command-table (clim3:make-command-table :commands '(note-number))))

(clim3:define-command note-number ((number integer))
  (push number (numbers clim3:*application*)))

(defproperty application.a-posted-abort-is-local
    ((close-p (gen-boolean)) (exit-p (gen-boolean)) (number (gen-integer-in 0 99)))
    (:suite :clim3.properties.application :cost :stateful)
  (let ((port (make-instance 'scripted-port))
        (outer (make-instance 'asking-application :question-type 'string))
        (inner (make-instance 'asking-application :question-type 'integer))
        (called-p nil)
        (returned-p nil))
    (flet ((posted ()
             (holds (eq outer clim3:*application*))
             (setf called-p t)
             (if exit-p (clim3:exit-application outer) (clim3:abort))))
      (setf (scripted-port-script port)
            (list (lambda ()
                    (clim3:run-application inner :port port)
                    (setf returned-p t)
                    (clim3:exit-application outer))
                  (supply-action 'note-number)
                  (lambda ()
                    (if close-p
                        (let ((window (clim3:open-window outer (clim3:sponge))))
                          (clim3-framebuffer:handle-close-request
                           (clim3-framebuffer:find-zone-entry port window))
                          ;; Abort or exit while the close method asks its question.
                          (push #'posted (scripted-port-script port)))
                        (holds (clim3:call-in-application outer #'posted)))
                    (handle-posted-events port))
                  (supply number)
                  (lambda () (clim3:exit-application inner)))))
    (clim3:run-application outer :port port)
    (holds called-p)
    (holds (eq returned-p (not exit-p)))
    (holds (equal (numbers inner) (unless exit-p (list number))))
    (holds (null (clim3-framebuffer:zone-entries port)))))

(defun ask-question (application)
  (holds (eq clim3:*application* application))
  (holds (eq clim3:*port* (clim3:port application)))
  (holds (null clim3-ext:*input-context*))
  (holds (null clim3-ext:*command-table*))
  (push (nth-value 0 (clim3:with-input-context ((question-type application))
                       (clim3:event-loop clim3:*port*)))
        (answers application)))

(defmethod clim3:window-close-requested ((application asking-application) window)
  (declare (ignore window))
  (ask-question application)
  (call-next-method))

(defproperty application.a-close-asks-about-one-opening
    ((reopen-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (let ((port (make-instance 'scripted-port))
        (application (make-instance 'asking-application :question-type 'integer))
        (window (clim3:window (clim3:sponge))))
    (setf (scripted-port-script port)
          (list (lambda ()
                  (clim3:open-window application window)
                  (clim3-framebuffer:handle-close-request
                   (clim3-framebuffer:find-zone-entry port window))
                  (handle-posted-events port)
                  (holds (equal '(3) (answers application)))
                  (holds (eq reopen-p (eq port (clim3-ext:parent window))))
                  (clim3:exit-application application))
                (lambda ()
                  (when reopen-p
                    (clim3:close-window application window)
                    (clim3:open-window application window))
                  (clim3:supply 3))))
    (clim3:run-application application :port port)))

(defproperty application.a-question-while-a-command-waits
    ((way (gen-member :close :call)) (question-type (gen-member 'integer 'string))
     (inside-p (gen-boolean)) (number (gen-integer-in 0 9)))
    (:suite :clim3.properties.application)
  "If INSIDE-P is true, the question is one of an application that has run another one,
and the command is one of that other one."
  (let* ((port (make-instance 'scripted-port))
         (application (make-instance 'asking-application :question-type question-type))
         (innermost (if inside-p
                        (make-instance 'asking-application :question-type 'integer)
                        application))
         (window (clim3:window (clim3:sponge)))
         (answer (if (eq question-type 'integer) (+ number 10) "answer"))
         (script
           (list (supply-action 'note-number)
                 (lambda ()
                   (clim3:open-window application window)
                   (ecase way
                     (:close (clim3-framebuffer:handle-close-request
                              (clim3-framebuffer:find-zone-entry port window)))
                     (:call (clim3:call-in-application
                             application (lambda () (ask-question application)))))
                   (handle-posted-events port))
                 (lambda ()
                   (when (eq question-type 'string)
                     (holds (null (clim3:supply number))))
                   (holds (null (clim3:supply 'note-number 'clim3:command)))
                   (holds (null (answers application)))
                   (clim3:supply answer))
                 (lambda ()
                   (holds (equal (answers application) (list answer)))
                   (holds (null (numbers innermost)))
                   (holds (eq (null (clim3-framebuffer:find-zone-entry port window))
                              (eq way :close)))
                   (clim3:supply number))
                 (lambda ()
                   (holds (equal (numbers innermost) (list number)))
                   (holds (equal (answers application) (list answer)))
                   (clim3:exit-application innermost)))))
    (setf (scripted-port-script port)
          (if inside-p
              (list (lambda ()
                      (setf (scripted-port-script port) script)
                      (clim3:run-application innermost :port port)
                      (clim3:exit-application application)))
              script))
    (call-with-application-list
     (lambda () (clim3:run-application application :port port)))
    (holds (null (clim3-framebuffer:zone-entries port)))
    (holds (null (test-port-problems port)))))

;;; An application that ends or is killed takes its windows with it, so the
;;; next application on the port does not find them.
(defproperty application.a-killed-application-takes-its-windows-with-it
    ((killed-p (gen-boolean)))
    (:suite :clim3.properties.application)
  (let ((port (clim3:make-port :test))
        (first (make-instance 'listed-application))
        (second (make-instance 'other-listed-application)))
    (flet ((run (application)
             (let ((thread (clim3:run-application
                            application :port port :new-process t)))
               (holds (session-wait-until
                       (lambda ()
                         (and (opened-p application)
                              (not (null (clim3-framebuffer:zone-entries
                                          port)))))
                       5))
               thread))
           (end (application thread killed-p)
             (if killed-p
                 (kill-thread thread)
                 (clim3:call-in-event-loop
                  port (lambda () (clim3:exit-application application))))
             (join-thread-quietly thread 20)))
      (call-with-application-list
       (lambda ()
         ;; A thread that a defect leaves behind must not end the tests.
         (call-with-thread-start
          (lambda (original function name)
            (funcall original
                     (lambda () (ignore-errors (funcall function)))
                     name))
          (lambda ()
            (unwind-protect
                 (progn
                   (end first (run first) killed-p)
                   (holds (null (clim3-framebuffer:zone-entries port))
                          "An application that has ended left a window.")
                   (let ((thread (run second)))
                     (holds (= (length (clim3-framebuffer:zone-entries port))
                               1))
                     (end second thread nil))
                   (holds (null (clim3-framebuffer:zone-entries port))))
              (clim3:destroy-port port)))))))))

;;; The thread that starts an application leaves after the new thread has
;;; been made and before it has noted it.  The new thread has claimed the
;;; place by then, or it has not.  Either the new thread runs the
;;; application and has its place, or it ends and the place is free; never
;;; does a thread run an application that is not listed.
(defproperty application.a-start-that-is-left-leaves-one-owner
    ((claimed-p (gen-boolean)))
    (:suite :clim3.properties.application)
  (let* ((application (make-instance 'started-application))
         (gate (bt:make-semaphore))
         (go-on (bt:make-semaphore))
         (script (list (lambda ()
                         (bt:wait-on-semaphore gate :timeout 20)
                         (clim3:exit-application application))))
         (child nil))
    (flet ((entry ()
             (clim3-application::find-entry application)))
      (call-with-application-list
       (lambda ()
         (call-with-display-server
          "slow-scripted"
          (lambda ()
            (setf *next-script* script)
            (unwind-protect
                 (progn
                   (call-with-thread-start
                    (lambda (original function name)
                      (setf child
                            (funcall original
                                     (lambda ()
                                       (unless claimed-p
                                         (bt:wait-on-semaphore go-on
                                                               :timeout 20))
                                       (ignore-errors (funcall function)))
                                     name))
                      (when claimed-p
                        (session-wait-until
                         (lambda ()
                           (let ((entry (entry)))
                             (and (not (null entry))
                                  (not (null (clim3-application::entry-thread
                                              entry))))))
                         5))
                      (throw 'left nil))
                    (lambda ()
                      (catch 'left
                        (clim3:run-application application :new-process t))))
                   (bt:signal-semaphore go-on)
                   (session-wait-until
                    (lambda ()
                      (or (not (bt:thread-alive-p child))
                          (not (null (clim3:port application)))))
                    5)
                   (cond ((bt:thread-alive-p child)
                          (holds (and (not (null (entry)))
                                      (eq (clim3-application::entry-thread
                                           (entry))
                                          child))
                                 "A thread runs an application that has no ~
                                  place.")
                          (holds (signals-error-p
                                  (lambda ()
                                    (clim3:run-application
                                     application :new-process t)))
                                 "An application that runs is started ~
                                  again."))
                         (t
                          (holds (null (entry))
                                 "The place of an application is kept ~
                                  though no thread runs it."))))
              (bt:signal-semaphore go-on)
              (bt:signal-semaphore gate)
              (unless (null child)
                (join-thread-quietly child 20)))
            (holds (null (entry)))
            (holds (null (clim3:port application))))))))))

;;; Two applications run on one port, each in its thread.  A function that
;;; is posted for one of them is called in its thread, also while that
;;; thread is busy and the other has nothing to do.
(defproperty application.a-call-runs-in-the-thread-of-its-application
    ((calls (gen-integer-in 1 4)))
    (:suite :clim3.properties.application)
  (let ((port (clim3:make-port :test))
        (first (make-instance 'listed-application))
        (second (make-instance 'other-listed-application))
        (several-p clim3-port:*several-runners-p*)
        (gate (bt:make-semaphore))
        (busy (bt:make-semaphore))
        (lock (bt:make-lock "calls"))
        (seen '())
        (threads '()))
    (flet ((run (application)
             (let ((thread (clim3:run-application
                            application :port port :new-process t)))
               (holds (session-wait-until (lambda () (opened-p application)) 5))
               (push thread threads)
               thread)))
      (call-with-application-list
       (lambda ()
         (call-with-thread-start
          (lambda (original function name)
            (funcall original
                     (lambda () (ignore-errors (funcall function)))
                     name))
          (lambda ()
            (unwind-protect
                 (progn
                   (setf clim3-port:*several-runners-p* t)
                   (let ((thread (run first)))
                     (run second)
                     (holds (clim3:call-in-application
                             first
                             (lambda ()
                               (bt:signal-semaphore busy)
                               (bt:wait-on-semaphore gate :timeout 20))))
                     (holds (bt:wait-on-semaphore busy :timeout 20))
                     (dotimes (i calls)
                       (let ((i i))
                         (holds (clim3:call-in-application
                                 first
                                 (lambda ()
                                   (bt:with-lock-held (lock)
                                     (push (cons i (bt:current-thread))
                                           seen)))))))
                     ;; The other thread has time to take what is not its own.
                     (sleep 1/5)
                     (holds (null seen)
                            "A function for an application was called in ~
                             the thread of another.")
                     (bt:signal-semaphore gate)
                     (holds (session-wait-until
                             (lambda () (= (length seen) calls)) 5))
                     (holds (equal (reverse seen)
                                   (loop for i from 0 below calls
                                         collect (cons i thread))))))
              (bt:signal-semaphore gate)
              (dolist (application (list first second))
                (clim3:call-in-application
                 application
                 (lambda () (clim3:exit-application application))))
              (dolist (thread threads)
                (join-thread-quietly thread 20))
              (setf clim3-port:*several-runners-p* several-p)
              (clim3:destroy-port port)))))))))
