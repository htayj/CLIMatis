(cl:in-package #:clim3-properties)

;;; Modal zones. The gadgets behind them are of every kind, and each one of them
;;; tells the test when it does something.

(defvar *reactions*)
(defvar *modal-count* 0
  "The number of modal zones that are open.")

(defvar *layers-behind* '()
  "The layers that were open before the most recent modal zone.")

(defvar *names-of-layers* '()
  "An association list with the name of the contents of each modal zone.")

(defun reactor (name)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    ;; What the reaction does can change the layers, so this is when to ask.
    (let ((layer (first (clim3-ext:layers clim3:*port*))))
      (push (list name (if layer
                           (cdr (assoc layer *names-of-layers*))
                           :window))
            *reactions*))))

(defclass modal-probe (clim3:wrap clim3:visit clim3:focusable)
  ((name :initarg :name :reader probe-name)))

(defmethod clim3:handle-event ((zone modal-probe) event)
  (funcall (reactor (probe-name zone)))
  (when (typep event 'clim3:button-press-event)
    (clim3:track-pointer zone
      :motion (lambda (hpos vpos)
                (declare (ignore hpos vpos))
                (funcall (reactor (probe-name zone))))))
  (typep event 'clim3:button-press-event))

(defun modal-content (name)
  "Zones that react to anything, and that say so with NAME."
  (clim3:vbox*
   (clim3-gadgets:menu-bar
    (clim3:make-command-table :commands '(probe-none)
                              :menu '(("Menu" ("None" probe-none)) ("None" probe-none))))
   (clim3:hbox*
    (clim3-gadgets:button (clim3-gadgets:text "Call") (reactor name))
    (clim3-gadgets:button (clim3-gadgets:text "None") 'probe-none)
    (clim3-gadgets:toggle "Toggle" :on-change (reactor name)))
   (clim3-gadgets:slider :min 0 :max 9 :value 4 :on-change (reactor name)
                                                :on-drag (reactor name))
   (clim3-gadgets:list-box '("one" "two" "three" "four" "five" "six" "seven")
                           :on-change (reactor name))
   (make-instance 'modal-probe :name name
                               :children (clim3:brick 40 20 (clim3:opaque
                                                             clim3:+red+)))))

(define-generator gen-modal-operation () #'consp
  (frequency (3 (tuple :open (gen-boolean) (gen-member :leave :throw :body)))
             (3 (tuple :close))
             (7 (tuple :move (gen-boolean) (gen-integer-in 0 199) (gen-integer-in 0 239)))
             (6 (tuple :press (gen-boolean) (gen-integer-in 1 3)))
             (5 (tuple :release (gen-boolean) (gen-integer-in 1 3)))
             (2 (tuple :wheel (gen-boolean) (gen-integer-in -3 3)))
             (6 (tuple :key (gen-boolean)
                       (gen-member :tab :space :down :up :left :right :end :home)))
             (1 (tuple :escape (gen-boolean)))))

(defun gadget-state (root)
  "What the user can change in ROOT without anybody being told."
  (list (mapcar #'clim3-gadgets:value
                (zones-in 'clim3-gadgets::value-gadget (clim3:child root)))
        (mapcar #'view-position
                (zones-in 'clim3-ext:scroll-mixin (clim3:child root)))
        (length (zones-in '(satisfies highlighted-gadget-p) (clim3:child root)))))

(defun highlighted-gadget-p (zone)
  (and (typep zone 'clim3-gadgets::highlight-mixin)
       (clim3-gadgets::highlighted-p zone)))

(defproperty modal.nothing-behind-reacts
    ((operations (list (gen-modal-operation))))
    (:suite :clim3.properties.modal :cost :stateful)
  (let* ((roots (list (clim3:window (modal-content :window))
                      (clim3:window (modal-content :window))))
         (port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (clim3-ext:*input-context* (requests '(clim3:command)))
         (clim3-ext:*command-table* (clim3:make-command-table :commands '(probe-none)))
         (*reactions* '())
         (*modal-count* 0)
         (*names-of-layers* '())
         (ends '())
         (states '()))
    (dolist (root roots)
      (clim3:connect root port))
    (dolist (entry (clim3-framebuffer:zone-entries port))
      (set-test-entry-size entry 200 240)
      (clim3-framebuffer:update-entry entry))
    (labels ((entry (second-p)
               (clim3-framebuffer:find-zone-entry
                port (if second-p (second roots) (first roots))))
             (behind-states ()
               (append (mapcar #'gadget-state roots)
                       (loop for layer in *layers-behind*
                             collect (mapcar #'clim3-gadgets:value
                                             (zones-in 'clim3-gadgets::value-gadget
                                                       layer)))))
             (show (second-p end)
               (let ((depth (1+ *modal-count*))
                     (layers (clim3-ext:layers port))
                     (context clim3-ext:*input-context*))
                 (catch 'end-modal
                   (let ((*modal-count* depth) (*layers-behind* layers))
                     (clim3:with-modal-zone ((modal-content depth)
                                             :window (entry-window second-p)
                                             :title "Modal")
                       (push (cons (first (clim3-ext:layers port)) depth)
                             *names-of-layers*)
                       (clim3-framebuffer:update-entries port)
                       (push (behind-states) states)
                       (push end ends)
                       (clim3:event-loop port))))
                 (pop states)
                 (pop ends)
                 (holds (eq context clim3-ext:*input-context*))
                 (holds (equal (clim3-ext:layers port) layers))))
             (entry-window (second-p)
               (clim3-framebuffer:zone (entry second-p)))
             (check ()
               (clim3-framebuffer:update-entries port)
               (loop for (name expected) in *reactions*
                     do (holds (eql name expected)))
               (setf *reactions* '())
               (when states
                 (holds (equal (first states) (behind-states))))
               (when (plusp *modal-count*)
                 (dolist (entry (clim3-framebuffer:zone-entries port))
                   (let ((zone (clim3-framebuffer::highlighted-zone entry)))
                     (holds (or (null zone)
                                (eq (clim3-gadgets::find-layer zone)
                                    (first (clim3-ext:layers port)))))))))
             (perform (operation)
               (destructuring-bind (kind &optional second-p a b) operation
                 (classify (list kind (min 2 *modal-count*)))
                 (ecase kind
                   (:open (when (< *modal-count* 3)
                            (show second-p a)))
                   (:close
                    (when ends
                      (ecase (first ends)
                        (:leave (clim3-gadgets:dismiss
                                 (first (clim3-ext:layers port))))
                        (:throw (throw 'end-modal nil))
                        (:body (return-from perform :end)))))
                   (:move (clim3-framebuffer:handle-pointer-position
                           (entry second-p) a b))
                   (:press (clim3-framebuffer:handle-button-press (entry second-p) a 0))
                   (:release (clim3-framebuffer:handle-button-release
                              (entry second-p) a 0))
                   (:wheel (clim3-framebuffer:handle-scroll (entry second-p) 0 a 0))
                   (:key (type-gadget-key (entry second-p) a))
                   (:escape (type-gadget-key (entry second-p) :escape))))
               (check))
             (run ()
               (loop until (null operations)
                     do (when (eq (perform-catching (pop operations)) :end)
                          (return))
                     finally (when ends (throw 'away nil))))
             (perform-catching (operation)
               ;; A command behind a modal zone would be supplied here.
               (let ((depth *modal-count*)
                     (value :supplied)
                     (supplied-p t))
                 (catch :accept
                   (setf value (perform operation)
                         supplied-p nil))
                 (when supplied-p
                   (holds (zerop depth)))
                 value)))
      (let ((*twin-with-menu* #'run))
        (loop until (null operations)
              do (catch 'away (run))
                 (setf ends '() states '() *reactions* '())
                 (holds (null (clim3-ext:layers port)))))
      (dolist (root roots)
        (clim3:disconnect root port)))))

(defproperty modal.notify-user-returns-a-choice
    ((count (gen-integer-in 1 4)) (index (gen-natural))
     (means (gen-member :click :return :escape :close))
     (words (gen-integer-in 0 60)) (title-p (gen-boolean))
     (width (gen-integer-in 60 500)) (height (gen-integer-in 80 400)))
    (:suite :clim3.properties.modal)
  (let ((root (clim3:window (modal-content :window)))
        (*reactions* '())
        (index (mod index count)))
    (with-window (entry root width height)
      (let* ((port (clim3-framebuffer:port entry))
             (*twin-with-menu*
               (lambda ()
                 (clim3-framebuffer:update-entry entry)
                 (ecase means
                   (:click
                    (let ((button (nth index (zones-in 'clim3-gadgets::button
                                                       (first (clim3-ext:layers root))))))
                      ;; It can be below what the window shows.
                      (clim3:scroll-into-view button)
                      (clim3-framebuffer:update-entry entry)
                      (if (visible-place entry button)
                          (click-visible-place entry button)
                          (discard))))
                   (:return (type-menu-key entry :return))
                   (:escape (type-gadget-key entry :escape))
                   (:close (clim3:disconnect root port)
                    (handle-posted-events port)))))
             (answer (catch 'away
                       (clim3:notify-user
                        (format nil "~{~A~^ ~}" (make-list words :initial-element "word"))
                        :choices (loop for index below count
                                       collect (cons (format nil "~D" index) index))
                        :title (if title-p "Title" nil)
                        :window root))))
        (holds (equal answer (ecase means
                               (:click index)
                               (:return 0)
                               ((:escape :close) nil))))
        (holds (null *reactions*))
        (holds (null (clim3-ext:layers root)))
        (when (eq means :close)
          (clim3:connect root port))))))

;;; One button has a frame, and the return key presses that one.

(defun opaque-color-pixel (color)
  (reduce (lambda (pixel component) (+ (* 256 pixel) (round (* 255 component))))
          (list (clim3:red color) (clim3:green color) (clim3:blue color))
          :initial-value 0))

(defun framed-button-p (entry button)
  "True if the window shows a frame around BUTTON."
  (let ((mark (find-if (lambda (mark) (eq (clim3-gadgets::gadget mark) button))
                       (zones-in 'clim3-application::return-mark
                                 (first (clim3-ext:layers (clim3-framebuffer:port entry)))))))
    (multiple-value-bind (hpos vpos) (zone-origin mark)
      (= (aref (clim3-framebuffer:pixel-array entry) vpos hpos)
         (opaque-color-pixel (clim3-gadgets:outline-color clim3-gadgets:*theme*))))))

(defproperty modal.frames-can-be-noted ((index (gen-integer-in 0 1)) (count (gen-integer-in 1 3)))
    (:suite :clim3.properties.modal)
  (let* ((clim3:*port* (make-instance 'test-port))
         (buttons (loop repeat 2
                        collect (clim3-gadgets:button (clim3-gadgets:text "Button")
                                                      (constantly nil))))
         (mark (make-instance 'clim3-application::return-mark
                              :gadget (elt buttons index) :buttons buttons)))
    (call-with-damage-window
     (clim3:wrap mark) 30 20 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((shown (copy-pixels entry)))
         (dotimes (i count)
           (clim3-ext:note-changed mark)
           (clim3-framebuffer:update-entry entry)
           (holds (null (first-difference shown (shown-pixels entry))))))))))

(defproperty modal.return-presses-the-framed-button
    ((count (gen-integer-in 1 4))
     (tabs (list (gen-boolean) :max-length 6)))
    (:suite :clim3.properties.modal)
  (let ((root (clim3:window (modal-content :window)))
        (*reactions* '())
        (framed '()))
    (with-window (entry root 500 300)
      (let* ((*twin-with-menu*
               (lambda ()
                 (clim3-framebuffer:update-entry entry)
                 (dolist (back-p tabs)
                   (type-gadget-key entry :tab (if back-p '(:shift) '()))
                   (clim3-framebuffer:update-entry entry))
                 (setf framed
                       (loop for button in (zones-in 'clim3-gadgets:button
                                                     (first (clim3-ext:layers root)))
                             for index from 0
                             when (framed-button-p entry button)
                               collect index))
                 (type-menu-key entry :return)))
             (answer (catch 'away
                       (clim3:notify-user
                        "Question"
                        :choices (loop for index below count
                                       collect (cons (format nil "~D" index) index))
                        :window root))))
        (classify (if tabs :focus :default))
        (holds (equal framed (list answer)))
        (when (null tabs)
          (holds (eql answer 0)))))))

;;; The documentation pane shows what POINTER-DOCUMENTATION returns while it is in a
;;; window, also when it was made earlier, or is in another window.

(defun shown-text (zone)
  (format nil "~{~A~}" (mapcar #'clim3-text::chars (zones-in 'clim3-text:text zone))))

(defun expected-documentation (entries)
  "The prompt of the request and what the gestures in ENTRIES do, or NIL."
  (let ((prompt (and clim3-ext:*input-context*
                     (clim3:input-context-prompt (first clim3-ext:*input-context*))))
        (gestures (cond ((stringp entries) entries)
                        (entries (clim3-application::documentation-text entries nil)))))
    (cond ((or (null prompt) (equal prompt gestures)) gestures)
          (gestures (format nil "~A.   ~A" prompt gestures))
          (t prompt))))

(defun shown-text-in-a-window (pane port)
  "What PANE shows as soon as it is in a window of PORT, before any layout."
  (let* ((holder (clim3:wrap (clim3:brick 5 5)))
         (window (clim3:window holder)))
    (clim3:connect window port)
    (setf (clim3:child holder) (clim3:wrap pane))
    (prog1 (shown-text pane)
      (clim3:disconnect window port)
      (setf (clim3:child holder) nil
            (clim3-ext:parent pane) nil))))

(defproperty modal.panes-show-the-documentation
    ((descriptor (gen-sensitive))
     (specifications (list (gen-translator) :max-length 4))
     (operations (list (gen-documentation-operation))))
    (:suite :clim3.properties.modal)
  (with-translators (specifications)
    (let* ((*highlighted* '())
           (clim3-ext:*command-table* (make-instance 'clim3:list-command-table
                                       :command-names '(first-command)))
           (clim3-ext:*input-context* (prompted-contexts nil))
           (clim3:*application* (make-instance 'documented-application
                                 :command-table clim3-ext:*command-table*))
           (unconnected (clim3:pointer-documentation-pane :default "nothing"))
           (elsewhere (clim3:pointer-documentation-pane :default "nothing"))
           (window (clim3:window elsewhere)))
      (with-connected-zone (zone port entry '(:empty) 60 60)
        (clim3:connect window port)
        (setf (clim3:children zone) (build-sensitive descriptor))
        (clim3-framebuffer:update-entry entry)
        (dolist (operation operations)
          (case (first operation)
            ((:move :leave) (apply-pointer-operation entry operation))
            (:context
             (setf clim3-ext:*input-context* (prompted-contexts (second operation)))))
          (clim3-framebuffer:update-entries port)
          (let* ((entries (clim3:pointer-documentation))
                 (expected (or (expected-documentation entries)
                               "nothing"))
                 (new (clim3:pointer-documentation-pane :default "nothing")))
            (classify (cond ((consp entries) :gestures) (entries :prompt) (t :nothing)))
            (when (consp entries)
              (loop for (nil string) in entries
                    do (holds (search string expected))))
            (holds (equal (shown-text elsewhere) expected))
            (dolist (pane (list unconnected new))
              (holds (equal (shown-text-in-a-window pane port) expected)))))
        (clim3:disconnect window port)))))

(defproperty modal.disconnect-dismisses-transient-above-other-layers
    ((below-count (gen-integer-in 0 3))
     (above-count (gen-integer-in 0 2))
     (nested-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  (let ((root (clim3:window (clim3:brick 100 100)))
        (below (loop repeat below-count collect (make-instance 'clim3-ext:layer)))
        (above (loop repeat above-count collect (make-instance 'clim3-ext:layer)))
        (answered :still-open))
    (with-window (entry root 200 150)
      (let ((port (clim3-framebuffer:port entry)))
        (dolist (layer below)
          (clim3-ext:add-layer root layer))
        (setf answered
              (clim3:with-modal-zone
                  ((clim3:brick 40 20) :window root)
                (flet ((disconnect-now ()
                         (dolist (layer above)
                           (clim3-ext:add-layer root layer))
                         (clim3:disconnect root port)
                         (handle-posted-events port)
                         :not-dismissed))
                  (if nested-p
                      (clim3:with-modal-zone
                          ((clim3:brick 30 20) :window root)
                        (disconnect-now))
                      (disconnect-now)))))
        (holds (null answered))
        (holds (not (some (lambda (layer)
                            (typep layer 'clim3-gadgets::transient-layer))
                          (clim3-ext:layers root))))
        (dolist (layer (append above below))
          (when (eq (clim3-ext:parent layer) root)
            (clim3-ext:remove-layer root layer)))))))

(defproperty modal.panes-made-with-make-instance-update
    ((default (gen-member :omitted "" "ready"))
     (descriptor (gen-sensitive))
     (operations (list (gen-documentation-operation))))
    (:suite :clim3.properties.modal)
  (flet ((make-pane ()
           (if (eq default :omitted)
               (make-instance 'clim3:pointer-documentation-pane)
               (make-instance 'clim3:pointer-documentation-pane :default default))))
    (let* ((*highlighted* '())
           (clim3-ext:*command-table* (make-instance 'clim3:list-command-table
                                       :command-names '(first-command)))
           (clim3-ext:*input-context* (prompted-contexts nil))
           (clim3:*application* (make-instance 'documented-application
                                 :command-table clim3-ext:*command-table*))
           (default-string (if (eq default :omitted) "" default))
           (unconnected (make-pane))
           (elsewhere (make-pane))
           (window (clim3:window elsewhere)))
      (holds (equal (shown-text unconnected) default-string))
      (with-connected-zone (zone port entry '(:empty) 60 60)
        (clim3:connect window port)
        (setf (clim3:children zone) (build-sensitive descriptor))
        (clim3-framebuffer:update-entry entry)
        (dolist (operation operations)
          (case (first operation)
            ((:move :leave) (apply-pointer-operation entry operation))
            (:context
             (setf clim3-ext:*input-context* (prompted-contexts (second operation)))))
          (clim3-framebuffer:update-entries port)
          (let* ((entries (clim3:pointer-documentation))
                 (expected (or (expected-documentation entries)
                               default-string))
                 (fresh (make-pane)))
            (holds (equal (shown-text elsewhere) expected))
            (dolist (pane (list unconnected fresh))
              (holds (equal (shown-text-in-a-window pane port) expected)))))
        (clim3:disconnect window port)))))

;;; Panes come and go. PLACES has a detachable subtree in each of two windows of the
;;; first port and in one of the second. The holder of a pane is deep in the subtree.

(define-generator gen-pane-operation () #'consp
  (frequency (3 (tuple :prompt (gen-member nil 'integer 'string 'list)))
             (3 (tuple :new-pane (gen-integer-in 0 2)))
             (2 (tuple :move-pane (gen-integer-in 0 2) (gen-integer-in 0 2)))
             (2 (tuple :take-pane (gen-integer-in 0 2)))
             (3 (tuple :detach (gen-integer-in 0 2)))
             (3 (tuple :attach (gen-integer-in 0 2)))
             (2 (tuple :close (gen-integer-in 0 2) (gen-boolean)))
             (2 (tuple :open (gen-integer-in 0 2)))
             (2 (tuple :update (gen-integer-in 0 2) (gen-integer-in 1 40)))
             (1 (tuple :replace (gen-integer-in 0 2) (gen-integer-in 1 40)))))

(defstruct pane-place port window slot subtree holder)

(defun make-place (port)
  (let* ((holder (clim3:wrap))
         (subtree (clim3:vbox* (clim3:brick 3 3) (clim3:wrap holder)))
         (slot (clim3:wrap subtree))
         (window (clim3:window slot)))
    (clim3:connect window port)
    (make-pane-place :port port :window window :slot slot :subtree subtree
                     :holder holder)))

(defun place-open-p (place)
  (not (null (clim3-ext:parent (pane-place-window place)))))

(defun close-place (place lost-p)
  (let* ((port (pane-place-port place))
         (window (pane-place-window place))
         (entry (clim3-framebuffer:find-zone-entry port window)))
    (cond ((null entry) nil)
          (lost-p (with-simple-restart (abort "Go on.")
                    (clim3-framebuffer::handle-close-request
                     entry 'clim3:connection-lost)))
          (t (clim3:disconnect window port)))))

(defun apply-pane-operation (places operation)
  (destructuring-bind (kind &optional index argument) operation
    (if (eq kind :prompt)
        (setf clim3-ext:*input-context* (prompted-contexts index))
        (let* ((place (elt places index))
               (clim3:*port* (pane-place-port place))
               (holder (pane-place-holder place))
               (slot (pane-place-slot place)))
          (flet ((new-pane () (clim3:pointer-documentation-pane :default "nothing")))
            (ecase kind
              (:new-pane (setf (clim3:child holder) (new-pane)))
              (:move-pane
               (let ((pane (clim3:child holder)))
                 (setf (clim3:child holder) nil)
                 (setf (clim3:child (pane-place-holder (elt places argument))) pane)))
              (:take-pane (setf (clim3:child holder) nil))
              (:detach (setf (clim3:child slot) nil))
              (:attach (setf (clim3:child slot) (pane-place-subtree place)))
              (:close (close-place place argument))
              (:open (unless (place-open-p place)
                       (clim3:connect (pane-place-window place) clim3:*port*)))
              (:update (loop repeat argument
                             do (clim3:update holder (clim3:wrap (new-pane)))))
              (:replace (loop repeat argument
                              do (setf (clim3:child holder) (new-pane))))))))))

(defun panes-in-place (place)
  (if (and (place-open-p place) (clim3:child (pane-place-slot place)))
      (zones-in 'clim3:pointer-documentation-pane (pane-place-window place))
      '()))

(defproperty modal.panes-are-listed-while-they-are-in-a-window
    ((operations (list (gen-pane-operation) :max-length 14)))
    (:suite :clim3.properties.modal)
  (let* ((clim3-ext:*command-table* (make-instance 'clim3:list-command-table
                                      :command-names '(first-command)))
         (clim3-ext:*input-context* (prompted-contexts nil))
         (clim3:*application* (make-instance 'documented-application
                                :command-table clim3-ext:*command-table*))
         (ports (list (make-instance 'test-port) (make-instance 'test-port)))
         (places (list (make-place (first ports)) (make-place (first ports))
                       (make-place (second ports))))
         (apart (clim3:pointer-documentation-pane :default "nothing")))
    (dolist (operation operations)
      (apply-pane-operation places operation)
      (dolist (port ports)
        (let* ((clim3:*port* port)
               (panes (loop for place in places
                            when (eq (pane-place-port place) port)
                              append (panes-in-place place)))
               (state (clim3-presentation:state-of-port port))
               (length (length (clim3-presentation:panes state))))
          (classify (if panes :panes :no-pane))
          (holds (<= length (max 16 (clim3-presentation:pane-limit state))))
          (unless (eq (first operation) :prompt)
            (dolist (pane panes)
              (holds (equal (shown-text pane)
                            (or (expected-documentation
                                 (clim3:pointer-documentation))
                                "nothing")))))
          (clim3-framebuffer:update-entries port)
          (clim3:note-pointer-documentation
           clim3:*application* clim3:*application* (clim3:pointer-documentation))
          (holds (null (set-exclusive-or panes (clim3-application::listed-panes port))))
          (holds (= (length panes) (length (clim3-presentation:panes state))))
          (dolist (pane panes)
            (holds (equal (shown-text pane)
                          (or (expected-documentation
                               (clim3:pointer-documentation))
                              "nothing"))))))
      (holds (equal (shown-text apart) "nothing")))
    (dolist (place places)
      (close-place place nil))))

;;; A pane in a modal zone is told when it is not in a window any more. The layer around it
;;; must leave the port all the same.
(defproperty modal.a-pane-does-not-keep-its-layer
    ((pane-p (gen-boolean)) (close-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  (with-connected-zone (zone port entry '(:empty) 60 60)
    (let* ((clim3:*port* port)
           (window (clim3:window (clim3:brick 50 50)))
           (layer (make-instance 'clim3-gadgets:transient-layer)))
      (clim3:connect window port)
      (clim3-gadgets:call-with-transient-layer
       port window layer
       (lambda ()
         (clim3-gadgets:show-transient-zone
          layer (if (classify pane-p)
                    (clim3:pointer-documentation-pane :default "nothing")
                    (clim3:brick 5 5)))
         (holds (equal (clim3-ext:layers port) (list layer)))
         (when close-p
           (clim3:disconnect window port))
         (clim3-application::listed-panes port)))
      (holds (null (clim3-ext:layers port)))
      (unless close-p
        (clim3:disconnect window port)))))

;;; The pointer is still on the button of a command when the command asks for
;;; something.
(5am:test (modal.a-prompt-is-shown-together-with-the-gestures
           :suite :clim3.properties.modal)
  (let* ((clim3-ext:*command-table*
           (make-instance 'clim3:list-command-table :command-names '(first-command)))
         (clim3-ext:*input-context* (prompted-contexts nil))
         (application (make-instance 'documented-application
                                     :command-table clim3-ext:*command-table*))
         (clim3:*application* application)
         (pane (clim3:pointer-documentation-pane))
         (zone (clim3:vbox* (clim3:vbrick 20 (clim3-gadgets:button
                                              (clim3:brick 5 5) 'first-command))
                            pane)))
    (with-window (entry zone 200 60)
      (clim3-framebuffer:handle-pointer-position entry 5 5)
      (clim3-framebuffer:update-entry entry)
      (5am:is (string= "Left button: First Command" (shown-text pane)))
      (setf (application-notes application) '())
      (setf clim3-ext:*input-context* (prompted-contexts 'integer))
      (clim3-framebuffer:update-entry entry)
      (5am:is (= 1 (length (application-notes application))))
      (5am:is (string= "Give integer.   Left button: First Command"
                       (shown-text pane))))))

;;; A zone keeps its client when it is detached, also around a pane that must be told when it
;;; comes back.

(defclass counts-tellings (clim3:wrap) ((tellings :initform 0 :accessor tellings)))

(defmethod (setf clim3-ext:client) :after (new-client (zone counts-tellings))
  (declare (ignore new-client))
  (incf (tellings zone)))

(defun wraps-around (zone depth)
  (loop repeat (1+ depth)
        do (setf zone (make-instance 'counts-tellings :child zone)))
  zone)

(defproperty modal.zones-around-a-pane-keep-their-client
    ((outer-depth (gen-integer-in 0 3)) (inner-depth (gen-integer-in 0 3))
     (inner-first-p (gen-boolean)) (list-between-p (gen-boolean))
     (other-port-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  "The pane is in a detached part of another detached part, and these are attached in either
order, perhaps to a window of another port. The documentation changes in between."
  (let* ((clim3-ext:*command-table* (make-instance 'clim3:list-command-table
                                      :command-names '(first-command)))
         (clim3-ext:*input-context* (prompted-contexts nil))
         (clim3:*application* (make-instance 'documented-application
                                :command-table clim3-ext:*command-table*))
         (ports (list (make-instance 'test-port) (make-instance 'test-port)))
         (pane (clim3:pointer-documentation-pane :default "nothing"))
         (inner (wraps-around pane inner-depth))
         (holder (make-instance 'counts-tellings :child inner))
         (outer (wraps-around holder outer-depth))
         (slots (list (clim3:wrap outer) (clim3:wrap)))
         (windows (mapcar #'clim3:window slots))
         (port (elt ports (if other-port-p 1 0)))
         (slot (elt slots (if other-port-p 1 0))))
    (labels ((zones () (append (zones-in 'counts-tellings outer)
                               (if (clim3:child holder) '() (zones-in 'counts-tellings inner))
                               (list pane)))
             (attach (parent child)
               (let ((zones (remove pane (zones))))
                 (dolist (zone zones)
                   (setf (tellings zone) 0))
                 (setf (clim3:child parent) child)
                 (holds (every (lambda (zone) (<= (tellings zone) 1)) zones)))))
      (loop for window in windows
            for port in ports
            do (let ((clim3:*port* port))
                 (clim3:connect window port)))
      (let ((clim3:*port* (first ports)))
        (setf (clim3:child holder) nil)
        (setf (clim3:child (first slots)) nil)
        (holds (null (clim3-application::listed-panes (first ports))))
        (dolist (zone (zones))
          (holds (eq (clim3-ext:client zone) (first ports)))))
      (setf clim3-ext:*input-context* (prompted-contexts 'integer))
      (let ((clim3:*port* port))
        (flet ((attach-inner () (attach holder inner))
               (attach-outer () (attach slot outer)))
          (cond (inner-first-p (attach-inner))
                (t (attach-outer)))
          (when list-between-p
            (dolist (port ports)
              (clim3-application::listed-panes port)))
          (setf clim3-ext:*input-context* (prompted-contexts 'string))
          (cond (inner-first-p (attach-outer))
                (t (attach-inner))))
        (dolist (zone (zones))
          (holds (eq (clim3-ext:client zone) port)))
        (holds (equal (shown-text pane)
                      (clim3-application::documentation-text
                                     (clim3:pointer-documentation)
                                     (clim3:current-prompt))))

                       (clim3:pointer-documentation) (clim3:current-prompt))))
        (holds (equal (clim3-application::listed-panes port) (list pane)))
        ;; Nobody has asked for the pane meanwhile, so nobody is told again.
        (setf (clim3:child slot) nil)
        (attach slot outer)
        (holds (every (lambda (zone) (zerop (tellings zone))) (remove pane (zones)))))
      (loop for window in windows
            for port in ports
            do (clim3:disconnect window port)))))

(defproperty modal.a-layer-leaves-the-port-that-it-was-shown-on
    ((pane-p (gen-boolean)) (open-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  "Its window is closed, and perhaps opened again on another port."
  (let ((ports (list (make-instance 'test-port) (make-instance 'test-port)))
        (window (clim3:window (clim3:brick 50 50)))
        (layer (make-instance 'clim3-gadgets:transient-layer)))
    (destructuring-bind (port other-port) ports
      (let ((clim3:*port* port))
        (clim3:connect window port)
        (clim3-gadgets:call-with-transient-layer
         port window layer
         (lambda ()
           (clim3-gadgets:show-transient-zone
            layer (if pane-p
                      (clim3:pointer-documentation-pane :default "nothing")
                      (clim3:brick 5 5)))
           (clim3:disconnect window port)
           (clim3-application::listed-panes port)
           (when open-p
             (clim3:connect window other-port)))))
      (dolist (port ports)
        (holds (null (clim3-ext:layers port))))
      (when open-p
        (clim3:disconnect window other-port)))))

(defproperty modal.a-menu-in-a-closed-window-is-dismissed
    ((pane-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  "The pointer is lost while a button is down, and the menu contains a pane."
  (with-connected-zone (zone port entry '(:empty) 60 60)
    (let ((window (clim3:window (clim3:brick 50 50)))
          (layer (make-instance 'clim3-gadgets::menu-layer))
          (dismissed-p t))
      (clim3:connect window port)
      (clim3-gadgets:call-with-transient-layer
       port window layer
       (lambda ()
         (clim3-gadgets:show-transient-zone
          layer (if pane-p
                    (clim3:pointer-documentation-pane :default "nothing")
                    (clim3:brick 5 5)))
         (clim3:disconnect window port)
         (clim3-application::listed-panes port)
         (clim3:handle-event layer (make-instance 'clim3:capture-lost-event))
         (handle-posted-events port)
         (setf dismissed-p nil)))
      (holds dismissed-p)
      (holds (null (clim3-ext:layers port))))))

(defproperty modal.the-feedback-of-a-drag-can-close-the-window
    ((pane-p (gen-boolean)) (close-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  "Then there is nothing to drag any more."
  (with-translators ('())
    (let* ((source (make-instance 'gem-area :gem 5 :type 'integer
                                            :children (clim3:brick 40 40)))
           (root (clim3:window
                  (clim3:vsnug
                   (clim3:hbox* source
                                (if pane-p
                                    (clim3:pointer-documentation-pane :default "nothing")
                                    (clim3:brick 5 5))
                                (clim3:sponge)))))
           (clim3-ext:*input-context* (requests '(integer)))
           (*highlighted* '())
           (calls 0))
      (with-window (entry root 100 40)
        (let ((port (clim3-framebuffer:port entry)))
          (clim3-ext:add-translator
           (make-instance 'clim3:drag-translator
             :name 'closes :from-type 'integer :destination-type 'integer
             :to-type 'integer :function #'+
             :feedback (lambda (object)
                         (declare (ignore object))
                         (incf calls)
                         (when close-p
                           (clim3:disconnect root port)
                           (clim3-application::listed-panes port))
                         (clim3:brick 5 5))))
          (clim3-framebuffer:handle-pointer-position entry 10 10)
          (clim3-framebuffer:handle-button-press entry 1 0)
          (clim3-framebuffer:handle-pointer-position entry 30 30)
          (holds (= calls 1))
          (holds (eq close-p (null (clim3-ext:layers port))))
          (unless close-p
            (clim3-framebuffer:handle-button-release entry 1 0))
          (holds (null (clim3-ext:layers port)))
          (holds (null (clim3:captured-zone port))))))))

;;; The pointer is still on the button of a command when the command asks for
;;; something.
(5am:test (modal.a-prompt-is-shown-together-with-the-gestures
           :suite :clim3.properties.modal)
  (let* ((clim3-ext:*command-table*
           (make-instance 'clim3:list-command-table :command-names '(first-command)))
         (clim3-ext:*input-context* (prompted-contexts nil))
         (application (make-instance 'documented-application
                                     :command-table clim3-ext:*command-table*))
         (clim3:*application* application)
         (pane (clim3:pointer-documentation-pane))
         (zone (clim3:vbox* (clim3:vbrick 20 (clim3-gadgets:button
                                              (clim3:brick 5 5) 'first-command))
                            pane)))
    (with-window (entry zone 200 60)
      (clim3-framebuffer:handle-pointer-position entry 5 5)
      (clim3-framebuffer:update-entry entry)
      (5am:is (string= "Left button: First Command" (shown-text pane)))
      (setf (application-notes application) '())
      (setf clim3-ext:*input-context* (prompted-contexts 'integer))
      (clim3-framebuffer:update-entry entry)
      (5am:is (= 1 (length (application-notes application))))
      (5am:is (string= "Give integer.   Left button: First Command"
                       (shown-text pane))))))
