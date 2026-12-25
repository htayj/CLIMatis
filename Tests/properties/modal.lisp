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
               (let* ((depth *modal-count*)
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

;;; The documentation pane shows what POINTER-DOCUMENTATION returns, also when it
;;; was made earlier, or is in another window.

(defun shown-text (zone)
  (format nil "~{~A~}" (mapcar #'clim3-text::chars (zones-in 'clim3-text:text zone))))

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
                 (expected (or (clim3-application::documentation-text entries)
                               "nothing"))
                 (new (clim3:pointer-documentation-pane :default "nothing")))
            (classify (cond ((consp entries) :gestures) (entries :prompt) (t :nothing)))
            (when (consp entries)
              (loop for (nil string) in entries
                    do (holds (search string expected))))
            (dolist (pane (list unconnected elsewhere new))
              (holds (equal (shown-text pane) expected)))))
        (clim3:disconnect window port)))))

(defproperty modal.disconnect-dismisses-transient-above-other-layers
    ((below-count (gen-integer-in 0 3))
     (above-count (gen-integer-in 0 2))
     (nested-p (gen-boolean)))
    (:suite :clim3.properties.modal)
  (let* ((root (clim3:window (clim3:brick 100 100)))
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
                 (expected (or (clim3-application::documentation-text entries)
                               default-string))
                 (fresh (make-pane)))
            (dolist (pane (list unconnected elsewhere fresh))
              (holds (equal (shown-text pane) expected)))))
        (clim3:disconnect window port)))))
