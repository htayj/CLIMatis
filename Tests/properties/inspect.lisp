(cl:in-package #:clim3-properties)

(defun inspect-demo (name scale &rest steps)
  (let ((clim3-demo:*catch-errors* nil)
        (port (make-instance 'scripted-port :script steps :scale scale)))
    (holds (eq :end-of-script
               (catch 'end-of-script
                 (clim3-demo:demo :port port :start name))))
    (holds (null (scripted-port-script port)))))

(defun inspected-row (value key rows)
  (or (find value rows :key (lambda (row) (getf row key)) :test #'equal)
      (error "No row has ~S for ~S." value key)))

(defun inspect-entry ()
  (first (clim3-framebuffer:zone-entries clim3:*port*)))

(defun inspect-person (name scale)
  (let* ((entry (inspect-entry))
         (focus (clim3:focused-zone (clim3-framebuffer:zone entry)))
         (presents (test-port-present-count clim3:*port*))
         (message (clim3-demo::message clim3:*application*))
         (before (clim3-ext:zone-copy-text message))
         (data (clim3-inspect:snapshot))
         (window (first (getf data :windows)))
         (rows (getf window :presentations))
         (row (inspected-row name :text rows))
         (person (getf row :object))
         (zone (getf row :zone))
         (press (clim3-inspect:why-click zone))
         (menu (clim3-inspect:why-click zone :button :button-3))
         (undo 'clim3-demo-presentations::undo-transfer)
         (command (inspected-row undo :name (getf data :commands)))
         (button (inspected-row undo :object rows))
         (refused (clim3-inspect:why-click (getf button :zone))))
    (holds (equal name (clim3-demo-presentations::name person)))
    (holds (eq (getf row :type) (clim3:ptype 'clim3-demo-presentations::person)))
    (holds (member (list 'clim3-demo-presentations::describe-anything person)
                   (getf row :commands) :test #'equal))
    (holds (member (list 'clim3-demo-presentations::transfer person 'clim3:?)
                   (getf row :commands) :test #'equal))
    (holds (not (member undo (getf row :commands))))
    (holds (not (getf command :active-p)))
    (holds (eq :command-enabled-p (getf command :reason)))
    (holds (not (getf refused :clickable-p)))
    (holds (eq (getf command :reason) (getf refused :reason)))
    (holds (getf press :clickable-p))
    (holds (eq :drag-or-click (getf press :reason)))
    (holds (eq zone (getf press :taker)))
    (holds (eq :menu (getf (first (getf menu :translations)) :kind)))
    (holds (eq :no-matching-gesture
               (getf (clim3-inspect:why-click zone :modifiers '(:hyper)) :reason)))
    (holds (not (getf (clim3-inspect:why-click zone :hpos -1) :clickable-p)))
    (holds (= scale (getf window :scale)))
    (holds (eq focus (getf window :focus)))
    (holds (eq focus (clim3:focused-zone (getf window :window))))
    (holds (eq (first clim3-ext:*input-context*)
               (getf (first (getf data :requests)) :request)))
    (holds (null (clim3:captured-zone clim3:*port*)))
    (holds (equal before (clim3-ext:zone-copy-text message)))
    (holds (= presents (test-port-present-count clim3:*port*)))
    ;; Try the predicted pixel by the ordinary input route.
    (clim3-framebuffer:handle-pointer-position entry (getf press :hpos) (getf press :vpos))))

(defproperty inspect.a-person-can-be-described
    ((name (gen-member "Ada" "Emil" "Ingrid" "Tomas" "Vera"))
     (scale (gen-member 1 5/4 3/2)))
    (:suite :clim3.properties.inspect :cost :heavy)
  (let ((clim3-demo-presentations::*command-table*
          (clim3:make-command-table
           :inherit-from (list clim3-demo-presentations::*command-table*))))
    (clim3-ext:add-translator
     (make-instance 'clim3:translator
       :name 'inspect-action :action t :menu nil :gesture :describe
       :from-type 'clim3-demo-presentations::person :to-type 'clim3:command
       :function (lambda (object)
                   (declare (ignore object))
                   (error "Inspection performed the action.")))
     clim3-demo-presentations::*command-table*)
    (inspect-demo
     'clim3-demo-presentations:presentations scale
     (lambda ()
       (holds (clim3:find-translator 'inspect-action))
       (inspect-person name scale))
     (lambda () (clim3-framebuffer:handle-button-press (inspect-entry) 1 0))
     (lambda () (clim3-framebuffer:handle-button-release (inspect-entry) 1 0))
     (lambda ()
       (holds (search (format nil "~A earns " name)
                      (clim3-ext:zone-copy-text
                       (clim3-demo::message clim3:*application*))))
       (type-keystroke (inspect-entry) '(#\t)))
     ;; Choose that person for a transfer. The same pixel is now for
     ;; the department around the person, not for another description.
     (lambda () (clim3-framebuffer:handle-button-press (inspect-entry) 1 0))
     (lambda () (clim3-framebuffer:handle-button-release (inspect-entry) 1 0))
     (lambda ()
       (let* ((data (clim3-inspect:snapshot))
              (window (first (getf data :windows)))
              (row (inspected-row name :text (getf window :presentations)))
              (press (clim3-inspect:why-click (getf row :zone)))
              (department (clim3:ptype 'clim3-demo-presentations::department)))
         (holds (eq department (getf (first (getf data :requests)) :type)))
         (holds (not (getf press :clickable-p)))
         (holds (eq :another-zone-accepts (getf press :reason)))
         (holds (eq department (clim3:presentation-label (getf press :taker)))))))))

(defproperty inspect.a-dialog-shows-its-fields
    ((place (gen-member :modal :window :edge :own)))
    (:suite :clim3.properties.inspect :cost :heavy)
  (let ((button nil))
    (inspect-demo
     'clim3-demo-dialogs:dialogs 1
     (lambda ()
       (let* ((data (clim3-inspect:snapshot))
              (window (first (getf data :windows)))
              (row (inspected-row 'clim3-demo-dialogs::add-note :object
                                  (getf window :presentations))))
         (holds (null (getf window :dialogs)))
         (setf button (getf row :zone))
         (holds (eq :on-release (getf (clim3-inspect:why-click button) :reason))))
       (setf (clim3-demo-dialogs::place (clim3-demo:current-demo)) place)
       (type-keystroke (inspect-entry) '(#\n)))
     (lambda ()
       (let* ((data (clim3-inspect:snapshot))
              (windows (getf data :windows))
              (window (first windows))
              (dialog (first (getf window :dialogs)))
              (fields (getf dialog :fields)))
         (holds (= (if (eq place :window) 2 1) (length windows)))
         (holds (= 1 (length (getf window :dialogs))))
         (holds (getf dialog :current-p))
         (holds (equal '(:text :size :color :urgent :ink)
                       (mapcar (lambda (field) (getf field :id)) fields)))
         (holds (equal "Text" (getf (first fields) :prompt)))
         (holds (eq (getf (first fields) :control) (getf window :focus)))
         (holds (some (lambda (request) (getf request :active-p)) (getf data :requests)))
         (when (eq place :modal)
           (holds (eq :blocked-by-layer (getf (clim3-inspect:why-click button) :reason))))
         (holds (= 1 (length (clim3-demo-dialogs::notes (clim3-demo:current-demo))))))))))

(defclass inspection-probe (clim3:standard-application)
  ((contents :initarg :contents :reader inspection-contents)))

(defmethod clim3:make-application-window ((application inspection-probe))
  (clim3:frame 0 520 nil 0 360 nil (inspection-contents application)))

(defun check-inspection-secret (row)
  (holds (getf row :secret-p))
  (dolist (key '(:object :text :command :default))
    (holds (eq :absent (getf row key :absent)))))

(defun inspect-with-canary (canary)
  (let ((data (clim3-inspect:snapshot)))
    (with-standard-io-syntax
      (let ((*print-circle* nil) (*print-readably* nil))
        (holds (not (search canary (prin1-to-string data))))))
    data))

(defproperty inspect.secrets-are-absent
    ((number (gen-integer-in 0 1000000)))
    (:suite :clim3.properties.inspect :cost :heavy)
  (let* ((canary (format nil "InspectCanary~D" number))
         (action (list 'typed-secrets (list canary) 5))
         (table (clim3:make-command-table :commands '(typed-secrets)))
         (inner (clim3:present canary))
         (secret (make-instance 'clim3:standard-presentation
                   :gem canary :type 'typed-secret :content inner))
         (outer (make-instance 'clim3:standard-presentation :gem :outer :content secret))
         (button (clim3-demo:command-button canary action))
         (public (clim3:present 7))
         (application (make-instance 'inspection-probe
                        :command-table table :contents (clim3:vbox* outer button public))))
    (clim3-ext:add-translator
     (make-instance 'clim3:translator :name 'inspect-secrets
                    :from-type 'integer :to-type 'clim3:command
                    :function (lambda (object) (declare (ignore object)) action))
     table)
    (labels ((check-window ()
               (let* ((data (inspect-with-canary canary))
                      (rows (getf (first (getf data :windows)) :presentations))
                      (row (inspected-row public :zone rows)))
                 (check-inspection-secret (first (getf data :commands)))
                 (dolist (zone (list outer secret inner button))
                   (check-inspection-secret (inspected-row zone :zone rows)))
                 (holds (null (getf row :commands)))
                 (check-inspection-secret (first (getf row :translations)))
                 (check-inspection-secret
                  (first (getf (clim3-inspect:why-click public) :translations))))
               (clim3:accepting-values ()
                 (list (clim3:field :password 'typed-secret :default canary))))
             (check-fields ()
               (let* ((data (inspect-with-canary canary))
                      (window (first (getf data :windows)))
                      (dialog (first (getf window :dialogs)))
                      (field (first (getf dialog :fields))))
                 (check-inspection-secret field)
                 (holds (getf field :control))
                 (check-inspection-secret (first (getf data :requests))))))
      (let ((port (make-instance 'scripted-port :script (list #'check-window #'check-fields))))
        (holds (eq :end-of-script
                   (catch 'end-of-script (clim3:run-application application :port port))))
        (holds (null (scripted-port-script port)))))))
