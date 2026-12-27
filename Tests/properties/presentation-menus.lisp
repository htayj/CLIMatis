(cl:in-package #:clim3-properties)

;;; The menu of a presentation against the reference for translators. Some commands
;;; are in the command table but disabled.

(defun menu-specifications (specifications)
  "The same translators, but none of them is for the gesture :MENU."
  (loop for (from to gesture . rest) in specifications
        collect (list* from to (case gesture (:menu nil) ((t) :describe) (t gesture))
                       rest)))

(defun reference-menu (specifications object label open disabled)
  "A list of the name of each entry, whether it is enabled, and the position of the
request."
  (let ((entries
          (loop for (name index) in (reference-translators
                                     specifications object label open t)
                for (nil type) = (find index open :key #'first)
                for result = (if (eq name :identity)
                                 object
                                 (sixth (nth name specifications)))
                for command = (if (consp result) (first result) result)
                collect (list name
                              (not (and (eq type 'clim3:command)
                                        (member command disabled)))
                              index))))
    (remove-duplicates
     (loop for entry in entries
           collect (or (find-if (lambda (other)
                                  (and (eq (first other) (first entry)) (second other)))
                                entries)
                       entry))
     :key #'first :from-end t)))

(defmacro with-presentation-menu ((zone entry object label specifications disabled)
                                  &body body)
  "ZONE fills a window. The gesture :MENU shows its menu."
  `(with-translators (,specifications (probe-table '(probe-none probe-one)))
     (clim3-ext:add-translator
      (make-instance 'clim3:menu-translator :name :menu :from-type t))
     (let* ((*highlighted* '())
            (,zone (make-instance 'gem-area :gem ,object :type ,label
                                            :children (clim3:sponge)))
            (root (clim3:window ,zone)))
       (progv '(clim3:*application*)
           (list (make-instance 'probe-application
                                :command-table clim3-ext:*command-table*))
         (dolist (command ,disabled)
           (setf (clim3:command-enabled command
                                        (symbol-value 'clim3:*application*))
                 nil))
         (with-window (,entry root 500 500)
           ,@body)))))

(define-generator gen-menu-translator () #'consp
  (frequency (1 (gen-translator))
             (3 (tuple (gen-member t 'integer 'creature) (gen-member 'clim3:command)
                       (gen-member :select :describe) (gen-integer-in 0 2)
                       (gen-member t t t nil)
                       (gen-member 'probe-none 'probe-one :action)))))

(define-generator gen-disabled () #'listp
  (gen-member '() '() '(probe-none) '(probe-one) '(probe-none probe-one)))

(defproperty presentation-menus.agree-with-reference
    ((specifications (list (gen-menu-translator) :max-length 5))
     (inner-requests (list (gen-request) :max-length 3))
     (index (gen-presented-object))
     (disabled (gen-disabled))
     (choice (gen-natural))
     (means (gen-member :click :keys :escape)))
    (:suite :clim3.properties.presentation-menus)
  (destructuring-bind (object label) (nth index *presented-objects*)
    (let* ((specifications (menu-specifications specifications))
           ;; As in an application, the outermost request is for a command.
           (requests (cons '(clim3:command nil) inner-requests))
           (open (open-requests requests))
           (reference (reference-menu specifications object label open disabled))
           ;; The type T does not admit the label COMMAND.
           (offered-p (and (not (eq label 'clim3:command))
                           (some #'second reference) t))
           (choice (and reference (mod choice (length reference))))
           (chosen (and choice (nth choice reference)))
           (shown-p nil))
      (with-presentation-menu (zone entry object label specifications disabled)
        (labels ((operate ()
                   (setf shown-p t)
                   (clim3-framebuffer:handle-button-release entry 3 0)
                   (clim3-framebuffer:update-entry entry)
                   (let* ((panel (first (open-panels entry)))
                          (zones (menu-entry-zones panel))
                          (shown (nth choice zones)))
                     (holds (= (length zones) (length reference)))
                     (loop for zone in zones
                           for (name enabled-p) in reference
                           do (holds (eq enabled-p (clim3-gadgets:enabled-p zone))
                                     "~S" name)
                              (unless (eq name :identity)
                                (holds (equal (clim3-gadgets::label
                                               (clim3-gadgets::item zone))
                                              (format nil "Translator ~D" name)))))
                     (setf *bodies-run* '())
                     (ecase means
                       (:escape
                        (setf chosen nil)
                        (type-gadget-key entry :escape))
                       (:click (click-visible-place entry shown))
                       (:keys
                        (when (second chosen)
                          (loop until (eq shown (clim3-gadgets::current panel))
                                do (type-gadget-key entry :down))
                          (type-menu-key entry :return))))
                     ;; The menu is still open, because the entry is disabled.
                     (holds (not (second chosen)))
                     (setf chosen nil))))
          (let* ((*twin-with-menu* #'operate)
                 (result
                   (catch 'away
                     (call-with-requests
                      requests
                      (lambda ()
                        (clim3-framebuffer:handle-pointer-position entry 20 20)
                        (clim3-framebuffer:update-entry entry)
                        (clim3-framebuffer:handle-button-press entry 3 0))))))
            (classify (cond ((not offered-p) :no-menu)
                            ((some (complement #'second) reference) :some-disabled)
                            (t :all-enabled)))
            (holds (eq shown-p offered-p))
            (holds (null (clim3-ext:layers root)))
            (when (and chosen offered-p)
              (destructuring-bind (name enabled-p request) chosen
                (declare (ignore enabled-p))
                (let ((value (if (eq name :identity)
                                 object
                                 (sixth (nth name specifications)))))
                  (cond ((eq value :action)
                         (holds (null result))
                         ;; The other bodies are run to find out what they return.
                         (holds (equal (remove-if-not
                                        (lambda (name)
                                          (eq :action (sixth (nth name specifications))))
                                        *bodies-run*)
                                       (list name))))
                        (t
                         (holds (eql (first result) request))
                         (holds (eql (second result) value)))))))
            (when (or (null chosen) (not offered-p))
              (holds (null result)))))))))

;;; What is chosen is only done if that is still possible.
(5am:test (presentation-menus.object-changes-meanwhile
           :suite :clim3.properties.presentation-menus)
  (let ((good-p t) (supplied nil) (shown-p nil))
    (with-presentation-menu (zone entry 5 'integer '() '())
      (clim3-ext:add-translator
       (make-instance 'clim3:translator
         :name :fragile :from-type 'integer :to-type 'clim3:command :gesture nil
         :tester (lambda (object) (declare (ignore object)) good-p)
         :function (constantly 'probe-none)))
      (let ((*twin-with-menu*
              (lambda ()
                (setf good-p nil shown-p t)
                (type-gadget-key entry :down)
                (type-menu-key entry :return))))
        (setf supplied
              (catch 'away
                (call-with-requests
                 '((clim3:command nil))
                 (lambda ()
                   (clim3-framebuffer:handle-pointer-position entry 20 20)
                   (clim3-framebuffer:update-entry entry)
                   (clim3-framebuffer:handle-button-press entry 3 0)))))))
    (5am:is (eq t shown-p))
    (5am:is (null supplied))))

;;; The menu is in a transient layer without a command table. A redefinition
;;; in the original table must not cause either action to run.
(defproperty presentation-menus.the-choice-can-go-away
    ((change (gen-member :replace :remove :unrelated)))
    (:suite :clim3.properties.presentation-menus)
  (with-presentation-menu (zone entry 5 'integer '() '())
    (let ((table clim3-ext:*command-table*) (calls '()) (shown-p nil))
      (clim3:define-translator choice (integer clim3:command)
          (:command-table table :gesture nil :action t :documentation "Old") (n)
        (push :old calls))
      (let ((*twin-with-menu*
              (lambda ()
                (setf shown-p t)
                (if (eq change :remove)
                    (clim3:remove-translator 'choice table)
                    (clim3:define-translator choice (integer clim3:command)
                        (:command-table (if (eq change :replace) table (probe-table))
                         :gesture nil :action t :documentation "New") (n)
                      (push :new calls)))
                (type-gadget-key entry :down)
                (type-menu-key entry :return))))
        (catch 'away
          (call-with-requests
           '((clim3:command nil))
           (lambda ()
             (clim3-framebuffer:handle-pointer-position entry 20 20)
             (clim3-framebuffer:update-entry entry)
             (clim3-framebuffer:handle-button-press entry 3 0)))))
      (holds shown-p)
      (holds (equal calls (when (eq change :unrelated) '(:old)))))))

;;; A translator for the same gesture comes first.
(5am:test (presentation-menus.other-translators-come-first
           :suite :clim3.properties.presentation-menus)
  (with-presentation-menu (zone entry 5 'integer '((integer integer :menu 0 t 50)) '())
    (5am:is (equal '(0 :menu)
                   (loop for (translator)
                           in (clim3:applicable-translators zone (requests '(integer))
                                                            :menu)
                         collect (clim3:translator-name translator))))))

(defproperty presentation-menus.sensitive-p-matches-press-or-menu
    ((gesture (gen-member nil :select :describe :abort t))
     (menu-p (gen-boolean))
     (menu-translator-p (gen-boolean))
     (disabled-p (gen-boolean)))
    (:suite :clim3.properties.presentation-menus)
  (let* ((clim3-ext:*command-table* (probe-table '(probe-none)))
         (clim3-ext:*input-context* (requests '(clim3:command)))
         (app (make-instance 'probe-application
                             :command-table clim3-ext:*command-table*))
         (zone (make-instance 'gem-area :gem 5 :type 'integer
                                        :children (clim3:sponge)))
         (expected (and (not disabled-p)
                        (or (member gesture '(:select :describe t))
                            (and menu-translator-p menu-p))
                        t)))
    (clim3-ext:add-translator
     (make-instance 'clim3:translator
       :name :probe :from-type 'integer :to-type 'clim3:command
       :gesture gesture :menu menu-p :function (constantly 'probe-none)))
    (when menu-translator-p
      (clim3-ext:add-translator
       (make-instance 'clim3:menu-translator :name :menu :from-type t)))
    (progv '(clim3:*application*) (list app)
      (when disabled-p
        (setf (clim3:command-enabled 'probe-none app) nil))
      (holds (eq (and (clim3:sensitive-p zone) t) expected))
      (holds (eq (not (null (clim3-ext:find-sensitive-zone (list zone)))) expected))
      (when (and menu-translator-p menu-p (not disabled-p))
        (holds (find :probe (clim3-ext:presentation-menu-entries zone)
                     :key (lambda (entry) (clim3:translator-name (third entry)))))))))
