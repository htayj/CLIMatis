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

;;; The list of running applications. Each thread runs applications inside each
;;; other on a port of its own, and each run ends in one of several ways.

(defclass listed-application (clim3:standard-application)
  ((opened-p :initform nil :accessor opened-p)))

(defclass other-listed-application (listed-application) ())

(defmethod clim3:make-application-window ((application listed-application))
  (setf (opened-p application) t)
  (clim3:sponge))

(defun call-with-application-list (function)
  "Call FUNCTION, and forget the applications that a defect keeps in the list."
  (unwind-protect (funcall function)
    (setf clim3-application::*entries* '())))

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
