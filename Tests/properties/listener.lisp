(cl:in-package #:clim3-properties)

;;; Exercise the Listener through its window, including acquisition and
;;; execution of commands.  Each string is a line followed by Return.

(defun listener-script (&rest events)
  (flet ((step-for (event)
           (if (stringp event)
               (lambda ()
                 (unless (zerop (length event))
                   (clim3-framebuffer:handle-text-input (typing-entry) event))
                 (type-keystroke (typing-entry) '(#\Return)))
               event)))
    (let ((port (make-instance 'scripted-port
                  :script (mapcar #'step-for (append events '("quit"))))))
      (holds (null (catch 'end-of-script (clim3-listener:listener :port port))))
      (holds (null (scripted-port-script port)))
      (holds (null (clim3-framebuffer:zone-entries port))))))

(defun listener-window ()
  (clim3-framebuffer:zone (typing-entry)))

(defun listener-transcript ()
  (first (zones-in 'clim3:transcript (clim3:find-pane 'clim3-listener::results))))

(defun listener-inspector ()
  (clim3-listener::inspector clim3:*application*))

(defun listener-text ()
  (clim3-ext:zone-copy-text (listener-transcript)))

(defun listener-presentations (zone)
  (zones-in 'clim3:presentation zone))

(defun press-listener-object (where object)
  (lambda ()
    (let ((zone (find object (listener-presentations (funcall where))
                      :key #'clim3:gem :test #'equal)))
      (holds (not (null zone)) "No presentation of ~S in ~S." object where)
      (multiple-value-bind (x y) (zone-origin zone)
        (clim3-framebuffer:handle-pointer-position (typing-entry) (+ x 2) (+ y 2)))
      (clim3-framebuffer:handle-button-press (typing-entry) 1 0))))

(defun release-listener-button ()
  (clim3-framebuffer:handle-button-release (typing-entry) 1 0))

(defun listener-type (text)
  (lambda () (clim3-framebuffer:handle-text-input (typing-entry) text)))

(defclass listener-record ()
  ((value :initarg :value) (empty)))

(defvar *listener-record*)

(defproperty listener.a-slot-keeps-its-object
    ((a (gen-integer-in 0 99)) (b (gen-integer-in 0 99)))
    (:suite :clim3.properties.listener :cost :window)
  (let* ((pair (cons a b))
         (*listener-record* (make-instance 'listener-record :value pair)))
    (listener-script
     "clim3-properties::*listener-record*"
     (press-listener-object #'listener-transcript *listener-record*)
     #'release-listener-button
     (lambda ()
       (let ((pane (listener-inspector)))
         (holds (search "<unbound>" (clim3-ext:zone-copy-text pane)))
         (holds (find pair (listener-presentations pane) :key #'clim3:gem))))
     (listener-type "(identity ")
     (press-listener-object #'listener-inspector pair)
     #'release-listener-button
     ")"
     (lambda ()
       (let ((result (car (last (listener-presentations (listener-transcript))))))
         (holds (eq pair (clim3:gem result)) "Transcript: ~A" (listener-text))))
     (press-listener-object #'listener-inspector pair)
     #'release-listener-button
     (lambda ()
       (holds (equal (list pair (class-of pair) a b)
                     (mapcar #'clim3:gem (listener-presentations (listener-inspector)))))))))

(defproperty listener.errors-do-not-end-the-session
    ((package (gen-member "cl" "cl-user" "clim3-properties"))
     (number (gen-integer-in 1 200)))
    (:suite :clim3.properties.listener :cost :window)
  (let ((caller *package*) (expected (find-package (string-upcase package))))
    (listener-script
     (format nil "set-package ~A" package)
     "(let ((*standard-output* (make-broadcast-stream))) (error \"trouble\"))"
     (format nil "(values *package* (+ ~D 1) nil)" number)
     (lambda ()
       (holds (search "Error: trouble" (listener-text)))
       (holds (search "set-package" (clim3-ext:zone-copy-text
                                     (clim3:find-pane 'clim3-listener::input))))
       (holds (not (search "set-package" (listener-text))))
       (holds (search (format nil "Package: ~A" (package-name expected))
                      (clim3-ext:zone-copy-text (listener-window))))
       (holds (equal (list expected (1+ number) nil)
                     (last (mapcar #'clim3:gem (listener-presentations (listener-transcript)))
                           3)))))
    (holds (eq caller *package*))))

(5am:test (listener.inspect-under-each-profile :suite :clim3.properties.listener)
  (dolist (profile '(:default :cadr :genera :medley))
    (clim3-gadgets:with-theme ((clim3-gadgets:make-theme profile))
      (listener-script
       "(cons 17 23)"
       (press-listener-object #'listener-transcript '(17 . 23))
       #'release-listener-button
       (lambda ()
         (5am:is (eq (clim3:gem (first (listener-presentations (listener-transcript))))
                     (clim3:gem (first (listener-presentations (listener-inspector))))))
         (5am:is (zones-in 'clim3-gadgets:menu-bar (listener-window))))
       (listener-type "(+ 19 ")
       (press-listener-object #'listener-inspector 23)
       #'release-listener-button
       ")"
       (lambda ()
         (5am:is (find 42 (listener-presentations (listener-transcript)) :key #'clim3:gem)))))))

;;; The initial window's frame stops above both system lines. In particular
;;; it is the pointer help, not the package/status line, that is reversed.
(5am:test (listener.initial-window-and-inline-editor :suite :clim3.properties.listener)
  (let ((reference nil))
    (flet ((capture ()
             (let* ((entry (typing-entry))
                    (pixels (shown-pixels entry))
                    (height (array-dimension pixels 0))
                    (pane (clim3:find-pane 'clim3-listener::input))
                    (prompt (clim3-application::prompt-wrap pane))
                    (line (first (zones-in 'clim3-gadgets::edit-line pane))))
               (5am:is (loop for x below 25
                             always (= (aref pixels 100 x)
                                       (if (or (zerop x) (<= 4 x 13) (<= 22 x 24))
                                           0 #xffffff))))
               (5am:is (loop for y from (- height 49) below (- height 16)
                             always (zerop (aref pixels y 0))))
               (5am:is (loop for y from (- height 16) below height
                             always (= #xffffff (aref pixels y 0))))
               (multiple-value-bind (x y) (zone-origin prompt)
                 (multiple-value-bind (left top) (zone-origin line)
                   (5am:is (= y top))
                   (5am:is (= (+ x (* 8 (length "Listener: ")))
                              (+ left (clim3-gadgets::metric :text-margin))))))
               (if reference
                   (5am:is (null (first-difference reference pixels)))
                   (setf reference (copy-pixels entry))))))
      (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :genera))
        (listener-script "(values 17 23)" (listener-type "(+ 1 ") #'capture "2)"))
      (clim3-gadgets:with-theme ((clim3-gadgets:make-theme :default))
        (listener-script "(values 17 23)" (listener-type "(+ 1 ")
                         (lambda () (clim3:set-application-theme
                                     clim3:*application* (clim3-gadgets:make-theme :genera)))
                         #'capture "2)")))))

(5am:test (listener.dark-profile-roundtrip :suite :clim3.properties.listener)
  (loop for (light dark) in '((:cadr :cadr-dark) (:genera :genera-dark) (:medley :medley-dark))
        do (clim3-gadgets:with-theme ((clim3-gadgets:make-theme light))
             (let (reference bounds transcript text focus panel)
               (labels ((pane-bounds ()
                          (loop for name in '(clim3-listener::controls clim3-listener::results
                                              clim3-listener::input clim3-listener::inspection
                                              clim3-listener::mode clim3-listener::hints)
                                for pane = (clim3:find-pane name)
                                collect (multiple-value-bind (x y) (zone-origin pane)
                                          (list x y (clim3:width pane) (clim3:height pane)))))
                        (switch (profile)
                          (clim3:set-application-theme clim3:*application*
                                                       (clim3-gadgets:make-theme profile)))
                        (check (profile)
                          (5am:is (eq profile (clim3-gadgets:theme-profile
                                               (clim3:application-theme clim3:*application*))))
                          (5am:is (equal bounds (pane-bounds)))
                          (5am:is (eq transcript (listener-transcript)))
                          (5am:is (string= text (listener-text)))
                          (5am:is (eq focus (clim3:focused-zone (listener-window))))
                          (5am:is (eq panel (first (open-panels (typing-entry)))))
                          ;; Invert the saved frame once for dark, again for the return trip.
                          (dotimes (i (array-total-size reference))
                            (setf (row-major-aref reference i)
                                  (logxor #xffffff (row-major-aref reference i))))
                          (let ((diff (first-difference reference (shown-pixels (typing-entry)))))
                            (5am:is (null diff) "~S, menu ~S: ~S" profile (not (null panel)) diff)))
                        (to-dark ()
                          (setf reference (copy-pixels (typing-entry))
                                bounds (pane-bounds)
                                transcript (listener-transcript)
                                text (listener-text)
                                focus (clim3:focused-zone (listener-window))
                                panel (first (open-panels (typing-entry))))
                          (5am:is (search "23" text))
                          (switch dark))
                        (to-light () (check dark) (switch light))
                        (restored () (check light)))
                 (listener-script
                  "(values 17 23)" (listener-type "(+ 37 ")
                  #'to-dark #'to-light #'restored
                  (lambda ()
                    (let ((bar (first (zones-in 'clim3-gadgets:menu-bar (listener-window)))))
                      (clim3-gadgets::open-menu (first (clim3-gadgets::headings bar))
                                                :keyboard-p t)))
                  #'to-dark #'to-light #'restored
                  (lambda ()
                    (5am:is (not (null panel)))
                    (type-gadget-key (typing-entry) :escape))
                  "5)"
                  (lambda ()
                    (5am:is (find 42 (listener-presentations (listener-transcript))
                                   :key #'clim3:gem)))))))))

(5am:test (listener.switch-with-unfinished-input :suite :clim3.properties.listener)
  (let* ((*listener-record* (list 0))
         (record *listener-record*)
         (transcript nil) (focus nil) (old-text nil))
    (apply #'listener-script
           "(error \"trouble\")"
           "(progn (incf (car clim3-properties::*listener-record*)) clim3-properties::*listener-record*)"
           (listener-type "(+ 37 ")
           (lambda ()
             (setf transcript (listener-transcript)
                   focus (clim3:focused-zone (listener-window))
                   old-text (listener-text))
             (5am:is (search "Error: trouble" old-text)))
           (append
            (loop for profile in '(:cadr :genera :medley :default)
                  for theme = (clim3-gadgets:make-theme profile)
                  append (let ((theme theme))
                           (list
                            (lambda () (clim3:set-application-theme clim3:*application* theme))
                            (lambda ()
                              (5am:is (eq theme (clim3:application-theme clim3:*application*)))
                              (5am:is (eq transcript (listener-transcript)))
                              (5am:is (eq focus (clim3:focused-zone (listener-window))))
                              (5am:is (string= old-text (listener-text)))
                              (5am:is (find record (listener-presentations transcript)
                                             :key #'clim3:gem))
                              (dolist (name '(clim3-listener::mode clim3-listener::hints))
                                (5am:is (plusp (clim3:height (clim3:find-pane name)))))))))
            (list "5)"
                  (lambda ()
                    (5am:is (equal '(1) record))
                    (5am:is (find 42 (listener-presentations transcript) :key #'clim3:gem))))))))

;;; Repaint a retained diagnostic, then emit an identical one.  Solid paper
;;; is easy to recognize independently of the font's antialiasing.
(5am:test (listener.old-and-new-diagnostics :suite :clim3.properties.listener)
  (let ((theme (clim3-gadgets:make-theme :default))
        (first-count nil))
    (flet ((marked-pixels ()
             (let ((pixels (clim3-framebuffer:pixel-array (typing-entry))))
               (loop for i below (array-total-size pixels)
                     count (= #xff00ff (logand #xffffff (row-major-aref pixels i)))))))
      (listener-script
       "(error \"marker\")"
       (lambda () (clim3:set-application-theme clim3:*application* theme))
       (lambda ()
         (5am:is (zerop (marked-pixels)))
         (setf (clim3:find-rendition 'clim3:error-message theme)
               (clim3:make-rendition :background-ink (clim3:make-color 1 0 1))))
       (lambda ()
         (setf first-count (marked-pixels))
         (5am:is (plusp first-count)))
       "(error \"marker\")"
       (lambda ()
         (5am:is (= (* 2 first-count) (marked-pixels)))
         (setf (clim3:find-rendition 'clim3:error-message theme) nil))
       (lambda () (5am:is (zerop (marked-pixels))))))))

(5am:test (listener.descriptions :suite :clim3.properties.listener)
  (flet ((check-object (object)
           (lambda ()
             (let ((pane (listener-inspector)))
               (5am:is (not (search "Error:" (listener-text))))
               (5am:is (equal object (clim3:gem (first (listener-presentations pane)))))))))
    (listener-script
     "describe-object (1 2 3)" (check-object '(1 2 3))
     "describe-function car" (check-object #'car)
     "describe-class integer" (check-object (find-class 'integer))
     "describe-package cl" (check-object (find-package '#:cl))
     "(in-package :clim3-properties)"
     "(symbol-package 'listener-record)"
     (lambda ()
       (5am:is (eq (find-package '#:clim3-properties)
                   (clim3:gem (car (last (listener-presentations (listener-transcript)))))))))))

(5am:test (listener.files-and-copy :suite :clim3.properties.listener)
  (let* ((directory (uiop:ensure-directory-pathname
                     (uiop:with-temporary-file (:pathname file) (namestring file))))
         (file (merge-pathnames "some text.txt" directory))
         (text (with-output-to-string (stream)
                 (loop for i from 1 to 80 do (format stream "Line ~D~%" i))))
         (clim3-port::*selections* nil))
    (ensure-directories-exist file)
    (unwind-protect
         (progn
           (with-open-file (stream file :direction :output) (write-string text stream))
           (listener-script
            (format nil "list-directory ~S" (namestring directory))
            (lambda ()
              (let* ((path (find (truename file) (listener-presentations (listener-transcript))
                                 :key #'clim3:gem :test #'equal))
                     (row (clim3-ext:parent path)))
                (5am:is (> (length (clim3-ext:paragraph-lines row 48)) 1))))
            (listener-type "show-file ")
            (press-listener-object #'listener-transcript (truename file))
            #'release-listener-button
            ""
            (lambda ()
              (let ((focus (clim3:focused-zone (listener-window)))
                    (surface (clim3-ext:parent (listener-transcript))))
                (5am:is (clim3:focus surface))
                (type-keystroke (typing-entry) '(#\a :meta))
                (type-keystroke (typing-entry) '(#\c :control))
                (5am:is (search text (clim3:clipboard-text clim3:*port*)))
                (clim3:focus focus))))
           (5am:is (string= text (uiop:read-file-string file))))
      (uiop:delete-directory-tree directory :validate t))))
