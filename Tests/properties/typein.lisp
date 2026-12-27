(cl:in-package #:clim3-properties)

;;; What an application without panes shows at the edges of its window: a question at
;;; the bottom, and output at the top. Whatever happens, everything is as before when it
;;; is over.

;;; There is no parser for this type, so its members can only be pointed at.
(clim3:define-presentation-type pointed-person () ())

(defmethod clim3:ptypep (object (type pointed-person))
  (typep object 'typed-person))

(defparameter *edge-types* '((integer 7) (typed-name) (pointed-person)))

(defun edge-type (index)
  (first (elt *edge-types* index)))

(defun edge-answer (index)
  (or (second (elt *edge-types* index)) (first *typed-persons*)))

(defun typable-index-p (index)
  (< index 2))

(defun edge-content (row-count &optional (type 'typed-name))
  "A text field, and rows with presentations that can be scrolled."
  (clim3:vbox*
   (clim3:vsnug (clim3-gadgets:text-field))
   (clim3:vscroll
    (clim3:vbox
     (loop for index below row-count
           collect (clim3:present (elt *typed-persons* (mod index (length *typed-persons*)))
                                  :type type))))))

(defvar *edge-windows*)

(defun edge-window ()
  (first *edge-windows*))

(defun edge-entry (&optional (window (edge-window)))
  (clim3-framebuffer:find-zone-entry clim3:*port* window))

(defun content-field (&optional (window (edge-window)))
  (first (zones-in 'clim3-gadgets:text-field (clim3:child window))))

(defun content-scroll ()
  (first (zones-in 'clim3-ext:scroll-mixin (clim3:child (edge-window)))))

(defun shown-typeins (&optional (window (edge-window)))
  (zones-in 'clim3-application::typein window))

(defun shown-typeout (&optional (window (edge-window)))
  (first (zones-in 'clim3-application::typeout window)))

(defun typein-field ()
  (first (zones-in 'clim3-application::interactor-field (edge-window))))

(defun settle ()
  "Do what is left to do after an event."
  (handle-posted-events clim3:*port*)
  (clim3-framebuffer:update-entries clim3:*port*))

(defun call-with-edges (function script &key (rows 3) (width 300) (height 260)
                                          (window-count 1))
  "Call FUNCTION in an application without panes, as CALL-WITH-TYPING does."
  (let* ((clim3-ext:*input-context* '())
         (clim3-ext:*command-table* *typed-table*)
         (clim3:*port* (make-instance 'scripted-port :script script))
         (clim3:*application* (make-instance 'typing-application))
         (clim3:*key-handler* (make-instance 'clim3-application::application-key-handler))
         (clim3:*button-handler* clim3:*null-button-handler*)
         (clim3-edit:*kill-ring* '())
         (*calls* '())
         (*edge-windows* (loop repeat window-count
                               collect (clim3:window (edge-content rows)))))
    (dolist (window *edge-windows*)
      (clim3:connect window clim3:*port*)
      (set-test-entry-size (edge-entry window) width height)
      ;; The main window is the last one.
      (push window (clim3-application::windows clim3:*application*)))
    (clim3-framebuffer:update-entries clim3:*port*)
    (funcall function)))

(defmacro with-edges ((&rest options) &body body)
  `(call-with-edges (lambda () ,@body) '() ,@options))

(defun run-script (script function)
  "Call FUNCTION while SCRIPT does what the user would do, and return a list of its values,
or a keyword that says how it was left."
  (setf (scripted-port-script clim3:*port*) script)
  (let ((result :aborted))
    (catch 'clim3:abort
      (setf result (catch 'end-of-script
                     (multiple-value-list (funcall function)))))
    result))

(defun press-key (&rest keystroke)
  (type-keystroke (edge-entry) keystroke))

(defun click-at (hpos vpos &optional (window (edge-window)))
  (let ((entry (edge-entry window)))
    (clim3-framebuffer:handle-pointer-position entry hpos vpos)
    (unwind-protect (clim3-framebuffer:handle-button-press entry 1 0)
      (clim3-framebuffer:handle-button-release entry 1 0))))

(defun write-lines (stream count)
  (dotimes (index count)
    (clim3:with-output-as-zone
        (stream (clim3:present (elt *typed-persons* (mod index (length *typed-persons*)))
                               :type 'typed-name)))
    (terpri stream)))

(defun show-lines (count)
  (clim3:with-typeout (stream)
    (write-lines stream count)))

;;; Anything can happen, in any order. The model is a list of what has been asked and what
;;; is modal, innermost first.

(defvar *open-things* '())

(defun edge-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:ask :modal :answer :key :click :list :leave-list :throw :resize :close
                 :keyboard :focus))
       t))

(defparameter *edge-keys*
  '((#\x) (#\7) (#\Space) (#\Esc) (#\Return) (#\Tab) (:page-down) (:down) (#\n)))

(define-generator gen-edge-operation () #'edge-operation-p
  (frequency (7 (tuple :ask (gen-integer-in 0 2)))
             (2 (tuple :modal))
             (3 (tuple :answer (gen-integer-in 0 2)))
             (7 (tuple :key (apply #'gen-member *edge-keys*)))
             (5 (tuple :click (gen-boolean) (gen-integer-in 0 299) (gen-integer-in 0 259)))
             (4 (tuple :list (gen-integer-in 0 30)))
             (1 (tuple :leave-list (gen-integer-in 0 3)))
             (1 (tuple :throw))
             (2 (tuple :resize (gen-integer-in 1 400) (gen-integer-in 1 300)))
             (1 (tuple :close))
             (2 (tuple :keyboard (gen-boolean)))
             (1 (tuple :focus (gen-boolean)))))

(defun open-windows ()
  (remove-if-not #'edge-entry *edge-windows*))

(defun expected-typein-count ()
  "Questions that can be typed share a field, unless there is a modal zone between them."
  (loop with count = 0
        with field-p = nil
        for thing in *open-things*
        do (cond ((eq thing :modal) (setf field-p nil))
                 ((not (typable-index-p thing)) (incf count))
                 ((not field-p) (incf count) (setf field-p t)))
        finally (return count)))

(defun check-edge-zone (window zone side)
  (let ((layer (clim3-ext:parent zone)))
    (holds (eq (clim3-ext:parent layer) window))
    (holds (= (clim3:width zone) (clim3:width window)))
    (holds (<= (clim3:height zone) (clim3:height window)))
    (holds (= (ecase side
                (:top (clim3:vpos zone))
                (:bottom (- (clim3:height window) (clim3:vpos zone) (clim3:height zone))))
              0))))

(defun check-edges ()
  (settle)
  (holds (null (test-port-problems clim3:*port*)))
  (let ((typeins (mapcan #'shown-typeins (open-windows))))
    (holds (= (length typeins) (expected-typein-count)))
    (dolist (window (open-windows))
      (dolist (typein (shown-typeins window))
        (check-edge-zone window typein :bottom))
      (let ((typeouts (zones-in 'clim3-application::typeout window)))
        (dolist (typeout typeouts)
          (check-edge-zone window typeout :top)
          (dolist (typein (shown-typeins window))
            (when (eq (clim3-ext:parent typein) (clim3-ext:parent typeout))
              (holds (<= (clim3:height typeout) (clim3:vpos typein)))))))
      (dolist (layer (clim3-ext:layers window))
        (when (typep layer 'clim3-gadgets::overlay)
          (holds (not (null (clim3:children layer)))))))
    ;; The user can type into the innermost field.
    (when (and *open-things* (integerp (first *open-things*))
               (typable-index-p (first *open-things*)))
      (let ((pane (clim3-application::find-interactor t)))
        (holds pane)
        (holds (clim3-framebuffer::reachable-p (edge-entry (clim3-ext:root-zone pane))
                                               pane))))))

(defun presses-to-the-end (window)
  "How often the space bar can be needed to remove the output in WINDOW."
  (loop for typeout in (zones-in 'clim3-application::typeout window)
        for viewport = (clim3-application::output-viewport typeout)
        sum (+ 2 (ceiling (clim3-ext:scroll-limit viewport :vertical)
                          (clim3:scroll-step (clim3:children viewport) :vertical :page)))))

(defun check-nothing-is-left ()
  (dolist (window (open-windows))
    (let ((entry (edge-entry window)))
      (clim3-framebuffer:handle-key-press entry (char-code #\Space) 0)
      (settle)
      (loop repeat (presses-to-the-end window)
            while (shown-typeout window)
            do (clim3-framebuffer:handle-key-press entry (char-code #\Space) 0))))
  (settle)
  (holds (null clim3-ext:*input-context*))
  (holds (null (clim3-ext:layers clim3:*port*)))
  (dolist (window (open-windows))
    (let ((entry (edge-entry window)))
      (holds (null (clim3-ext:layers window)))
      (holds (= (clim3:height (clim3:child window)) (clim3:height window)))
      (holds (null (first-difference
                    (clim3-framebuffer:pixel-array entry)
                    (clim3-framebuffer:render-zone
                     entry (clim3-framebuffer:width entry)
                     (clim3-framebuffer:height entry))))))))

(defun perform-edge-operation (operation)
  (destructuring-bind (kind &optional a b c) operation
    (classify (list kind (min 2 (length *open-things*))))
    (flet ((window (second-p)
             (let ((windows (open-windows)))
               (or (and second-p (second windows)) (first windows)))))
      (ecase kind
        (:ask (when (< (length *open-things*) 4)
                (let ((*open-things* (cons a *open-things*)))
                  (catch 'leave
                    (holds (clim3:ptypep (clim3:accept (edge-type a))
                                         (clim3:ptype (edge-type a))))))))
        (:modal (when (< (length *open-things*) 4)
                  (let ((*open-things* (cons :modal *open-things*)))
                    (clim3:with-modal-zone ((clim3:brick 50 30))
                      (clim3:event-loop clim3:*port*)))))
        (:answer (clim3:supply (edge-answer a)))
        (:key (let ((window (or (find-if #'shown-typeins (open-windows)) (window nil))))
                (type-keystroke (edge-entry window) a)))
        (:click (click-at b c (window a)))
        (:list (show-lines a))
        (:leave-list (catch 'leave-list
                       (clim3:with-typeout (stream)
                         (write-lines stream a)
                         (throw 'leave-list nil))))
        (:throw (when (integerp (first *open-things*)) (throw 'leave nil)))
        (:resize (set-test-entry-size (edge-entry (window nil)) a b))
        (:close (when (second (open-windows))
                  (let ((window (second (open-windows))))
                    (clim3-application::forget-window clim3:*application* window)
                    (clim3:disconnect window clim3:*port*))))
        (:keyboard (when (second (open-windows))
                     (clim3-framebuffer:handle-focus-out (edge-entry (window (not a))))
                     (clim3-framebuffer:handle-focus-in (edge-entry (window a)))))
        (:focus (clim3:focus (content-field (window a))))))))

(defproperty typein.nothing-is-left-behind
    ((operations (list (gen-edge-operation))))
    (:suite :clim3.properties.typein :cost :stateful)
  (with-edges (:window-count 2 :rows 8)
    (let ((*open-things* '()))
      (setf (scripted-port-script clim3:*port*)
            (loop for operation in operations
                  collect (let ((operation operation))
                            (lambda ()
                              (check-edges)
                              (perform-edge-operation operation)))))
      ;; This is a command loop.
      (catch 'end-of-script
        (loop (catch 'clim3:abort
                (clim3:with-input-context ('clim3:command)
                  (clim3-ext:await-answer :incomplete-command-p t)))))
      (check-edges)
      (check-nothing-is-left))))

;;; The focus is given back, no matter how the question ends.
(defproperty typein.gives-the-focus-back
    ((focused-p (gen-boolean))
     (types (list (gen-integer-in 0 2) :min-length 1 :max-length 3))
     (ending (gen-member :type :supply :abort :throw)))
    (:suite :clim3.properties.typein)
  (with-edges ()
    (let ((field (content-field)))
      (when focused-p (clim3:focus field))
      (labels ((ask (types)
                 (if (null types)
                     (clim3:event-loop clim3:*port*)
                     (clim3:accept (edge-type (first types))))
                 (when (rest types) (ask (rest types))))
               (steps (type)
                 (ecase ending
                   ((:type :supply)
                    (if (and (eq ending :type) (typable-index-p type))
                        (list (lambda ()
                                (holds (eq (clim3:focused-zone (edge-window)) (typein-field)))
                                (clim3-framebuffer:handle-text-input
                                 (edge-entry) (if (= type 0) "7" "Zed"))
                                (press-key #\Return)))
                        (list (lambda () (clim3:supply (edge-answer type))))))
                   (:abort (list (lambda () (press-key #\Esc))))
                   (:throw (list (lambda () (throw 'end-of-script :left)))))))
        (run-script (mapcan #'steps types) (lambda () (ask types))))
      (settle)
      (holds (eq (clim3:focused-zone (edge-window)) (if focused-p field nil)))
      (holds (string= (clim3-gadgets:value field) "")))))

;;; A request gives the focus to its field, and gives it back, without moving a view. The
;;; first text that is typed shows the field.
(defproperty typein.a-request-moves-no-view
    ((interactor-p (gen-boolean))
     (focused (gen-member nil 0 1))
     (position (gen-integer-in 0 240))
     (nested-p (gen-boolean))
     (type-p (gen-boolean))
     (ending (gen-member :supply :abort :throw)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 200)
    (let* ((window (edge-window))
           (fields (list (clim3-gadgets:text-field) (clim3-gadgets:text-field)))
           (scroll (clim3:vscroll
                    (clim3:vbox* (clim3:vbrick 40 (first fields))
                                 (clim3:vbrick 300)
                                 (clim3:vbrick 60 (if interactor-p
                                                      (clim3:interactor-pane)
                                                      (clim3:brick 5 5)))
                                 (clim3:vbrick 40 (second fields))))))
      (flet ((check ()
               (settle)
               (holds (= position (clim3-ext:scroll-position scroll :vertical))))
             (end ()
               (ecase ending
                 (:supply (clim3:supply 7))
                 (:abort (throw 'clim3:abort nil))
                 (:throw (throw 'end-of-script :left)))))
        (setf (clim3:child window) scroll)
        (settle)
        (when focused
          (clim3-ext:focus-in-place (elt fields focused)))
        (clim3:scroll-to scroll nil position)
        (check)
        (classify (list interactor-p type-p))
        (run-script
         (append
          (when nested-p
            (list (lambda () (check) (clim3:accept 'integer))))
          (list (lambda ()
                  (check)
                  (when type-p
                    (clim3-framebuffer:handle-text-input (edge-entry) "7")
                    (settle)
                    (let ((field (typein-field)))
                      (holds (multiple-value-call #'shown-area-p
                               field (clim3:text-cursor-area field) window)))
                    (setf position (clim3-ext:scroll-position scroll :vertical)))
                  (end)))
          (when nested-p
            (list (lambda () (check) (end)))))
         (lambda () (clim3:accept 'integer)))
        (check)))))

;;; An answer in the window can be clicked while the question is asked, however long the
;;; list is and however small the window.
(defproperty typein.every-answer-can-be-reached
    ((rows (gen-integer-in 1 40)) (target (gen-natural)) (height (gen-integer-in 150 400))
     (type (gen-integer-in 1 2)))
    (:suite :clim3.properties.typein)
  (with-edges (:height height)
    (setf (clim3:child (edge-window)) (edge-content rows (edge-type type)))
    (settle)
    (let* ((row (elt (zones-in 'clim3:presentation (clim3:child (edge-window)))
                     (mod target rows)))
           (before (view-position (content-scroll)))
           (result (run-script
                    (list (lambda ()
                            (clim3:scroll-into-view row)
                            (settle)
                            (let ((place (visible-place (edge-entry) row)))
                              (holds place)
                              ;; All of it can be seen above the question.
                              (destructuring-bind (hpos vpos width height) (area-of row)
                                (declare (ignore hpos width))
                                (holds (<= (+ vpos height)
                                           (clim3:vpos (first (shown-typeins))))))
                              (apply #'click-at place))))
                    (lambda () (clim3:accept (edge-type type))))))
      (classify (if (equal before (view-position (content-scroll))) :in-view :scrolled))
      (holds (consp result))
      (holds (eq (first result) (clim3:gem row))))))

;;; When the window is closed, the question goes to another one, with what has been typed.
(defproperty typein.goes-to-another-window
    ((text (gen-member "" "4" "42" "4x")) (nested-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2)
    (destructuring-bind (first second) *edge-windows*
      (clim3-framebuffer:handle-focus-in (edge-entry second))
      (let ((result
              (run-script
               (append
                (when nested-p
                  (list (lambda () (clim3:accept 'integer))))
                (list (lambda ()
                        (holds (null (shown-typeins first)))
                        (clim3-framebuffer:handle-text-input (edge-entry second) text)
                        (clim3-application::forget-window clim3:*application* second)
                        (clim3:disconnect second clim3:*port*)
                        (settle)
                        (holds (= 1 (length (shown-typeins first))))
                        (holds (eq (clim3:focused-zone first) (typein-field)))
                        (holds (string= text (clim3-gadgets:value (typein-field))))
                        (setf (clim3-gadgets:value (typein-field)) "5")
                        (press-key #\Return))))
               (lambda () (clim3:accept 'integer)))))
        ;; The answer is for the innermost question.
        (if nested-p
            (holds (eq result :end-of-script))
            (holds (eql (first result) 5)))
        (settle)
        (dolist (window *edge-windows*)
          (holds (null (clim3-ext:layers window))))))))

;;; A prompt that is shown anyway is not shown twice, and something that can only be
;;; pointed at gets no field.
(defproperty typein.shows-what-is-needed
    ((type (gen-integer-in 0 2)) (pane-p (gen-boolean)) (interactor-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges ()
    (setf (clim3:child (edge-window))
          (clim3:vbox (append (when pane-p (list (clim3:pointer-documentation-pane)))
                              (when interactor-p (list (clim3:interactor-pane)))
                              (list (edge-content 2)))))
    (settle)
    (run-script
     (list (lambda ()
             (let ((fields (zones-in 'clim3-application::interactor-field (edge-window)))
                   (typeins (shown-typeins)))
               (cond (interactor-p
                      (holds (null typeins)))
                     ((typable-index-p type)
                      (holds (= 1 (length typeins)))
                      (holds (= 1 (length fields))))
                     (t
                      (holds (= (length typeins) (if pane-p 0 1)))
                      (holds (null fields))))
               (when typeins
                 (holds (search "Question" (shown-text (first typeins))))))))
     (lambda () (clim3:accept (edge-type type) :prompt "Question")))))

;;; The output.

(define-generator gen-edge-input () #'consp
  (frequency (4 (tuple :key (apply #'gen-member *edge-keys*)))
             (1 (tuple :repeat (apply #'gen-member *edge-keys*)))
             (1 (tuple :modifier-key))
             (1 (tuple :text (gen-member " " "a")))
             (1 (tuple :wheel))
             (2 (tuple :press-outside))
             (1 (tuple :press-blank))
             (1 (tuple :press-object))))

(defun blank-place (typeout)
  "A place in the output, but not on anything in it."
  (destructuring-bind (hpos vpos width height) (area-of typeout)
    (declare (ignore height))
    (list (+ hpos width -6) (+ vpos 20))))

(defun predict-input (input scrollable-p asking-p)
  "Whether the output is still there after INPUT, and whether INPUT does something else."
  (destructuring-bind (kind &optional argument) input
    (ecase kind
      (:key
       (cond ((and scrollable-p
                   (or (equal argument '(:page-down))
                       (and (not asking-p) (member argument '((:down) (#\Space))
                                                   :test #'equal))))
              (values t nil))
             (asking-p
              (values (not (equal argument '(#\Esc))) t))
             (t
              (values nil (not (member argument '((#\Space) (#\Esc)) :test #'equal))))))
      (:repeat
       (values (or (not asking-p) (not (equal argument '(#\Esc))))
               (and asking-p
                    (not (and scrollable-p (equal argument '(:page-down)))))))
      ((:modifier-key :wheel) (values t nil))
      (:text
       (cond (asking-p (values t t))
             ((string/= argument " ") (values nil t))
             (t (values scrollable-p nil))))
      (:press-outside (values (and asking-p t) t))
      (:press-blank (values nil nil))
      (:press-object (values nil t)))))

(defproperty typein.the-next-input-hides-the-output
    ((lines (gen-integer-in 1 30)) (asking-p (gen-boolean)) (input (gen-edge-input)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 300)
    (let ((port clim3:*port*) (entry (edge-entry)) (there-p :not-seen) (used-p nil)
          (field (clim3-gadgets:text-field)))
      (labels ((perform ()
                 (destructuring-bind (kind &optional argument) input
                   (let ((typeout (shown-typeout)))
                     (ecase kind
                       (:key (type-keystroke entry argument)
                        (when (equal argument '(#\Tab))
                          (setf used-p (eq (clim3:focused-zone (edge-window)) field))))
                       (:repeat (type-keystroke entry argument :repeat-p t))
                       ;; The left shift key.
                       (:modifier-key
                        (clim3-framebuffer::offer-key-event
                         entry (make-instance 'clim3:key-press-event
                                              :window (edge-window) :keystroke nil)))
                       (:text (clim3-framebuffer:handle-text-input entry argument))
                       (:wheel
                        (clim3-framebuffer:handle-pointer-position entry 20 20)
                        (clim3-framebuffer:handle-scroll entry 0 1 0))
                       (:press-outside
                        ;; On the text field of the window, if it can be seen.
                        (let ((place (visible-place entry field)))
                          (when (or (null place)
                                    (< (second place)
                                       (clim3:height typeout)))
                            (discard))
                          (apply #'click-at place)
                          (setf used-p (eq (clim3:focused-zone (edge-window)) field))))
                       (:press-blank (apply #'click-at (blank-place typeout)))
                       (:press-object
                        (apply #'click-at
                               (visible-place
                                entry (first (zones-in 'clim3:presentation typeout))))))))))
        ;; The field is below the output.
        (setf (clim3:child (edge-window))
              (clim3:vbox* (clim3:sponge) (clim3:vsnug field)))
        (settle)
        (show-lines lines)
        (settle)
        (let* ((typeout (shown-typeout)) (scrollable-p nil)
               (result
                 (run-script
                  (list (lambda ()
                          (setf scrollable-p
                                (plusp (clim3-ext:scroll-limit
                                        (clim3-application::output-viewport typeout)
                                        :vertical)))
                          (perform)
                          (settle)
                          (setf there-p (eq typeout (shown-typeout)))))
                  (if asking-p
                      (lambda () (clim3:accept 'typed-name))
                      (lambda ()
                        (let ((clim3:*key-handler* (make-instance 'edge-key-handler
                                                    :note (lambda () (setf used-p t)))))
                          (clim3:event-loop port)))))))
          (settle)
          ;; An input that ends the question also ends the step of the script.
          (when (eq there-p :not-seen)
            (setf there-p (eq typeout (shown-typeout))))
          (multiple-value-bind (stays-p other-p)
              (predict-input input scrollable-p asking-p)
            (classify (list (first input) asking-p scrollable-p))
            (holds (eq there-p (and stays-p t)))
            (unless asking-p
              (when (member (first input) '(:key :repeat :text :press-outside))
                (holds (eq used-p (and other-p t)))))
            (when (and asking-p (eq (first input) :press-object))
              (holds (eq (first result) (first *typed-persons*))))))))))

(defclass edge-key-handler (clim3:key-handler)
  ((note :initarg :note :reader edge-key-note)))

(defmethod clim3:handle-key-press ((handler edge-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  (funcall (edge-key-note handler)))

(defmethod clim3:handle-key-release ((handler edge-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  nil)

;;; While a question is asked, the output stays until the answer.
(defproperty typein.the-output-helps-to-answer
    ((lines (gen-integer-in 1 12)) (target (gen-natural))
     (typed (list (gen-member "A" "l" "x" " ") :max-length 3))
     (ending (gen-member :click :abort :blank)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 600)
    (show-lines lines)
    (settle)
    (let* ((typeout (shown-typeout))
           (zone (elt (zones-in 'clim3:presentation typeout) (mod target lines)))
           (result (run-script
                    (append
                     (loop for text in typed
                           collect (let ((text text))
                                     (lambda ()
                                       (clim3-framebuffer:handle-text-input
                                        (edge-entry) text))))
                     (list (lambda ()
                             (holds (eq typeout (shown-typeout)))
                             (holds (string= (format nil "~{~A~}" typed)
                                             (clim3-gadgets:value (typein-field))))
                             (ecase ending
                               (:click (apply #'click-at (visible-place (edge-entry) zone)))
                               (:abort (press-key #\Esc))
                               (:blank (apply #'click-at (blank-place typeout)))))
                           (lambda ()
                             (holds (eq ending :blank))
                             (holds (null (shown-typeout)))
                             (holds (shown-typeins)))))
                    (lambda () (clim3:accept 'typed-name)))))
      (holds (null (shown-typeout)))
      (ecase ending
        (:click (holds (eq (first result) (clim3:gem zone))))
        (:abort (holds (eq result :aborted)))
        (:blank (holds (eq result :end-of-script)))))))

;;; The output is as high as it has to be, and there is none without any text. What comes
;;; after the user has hidden it is shown in a new one.
(defproperty typein.the-output-is-as-high-as-needed
    ((parts (list (gen-integer-in 0 12) :max-length 4)) (hidden (list (gen-boolean)
                                                                      :max-length 4))
     (exit-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 300)
    (let ((expected 0) (own-p nil))
      (catch 'leave-list
        (clim3:with-typeout (stream)
          (loop for count in parts
                for hide-p = (pop hidden)
                do (write-lines stream count)
                   (incf expected count)
                   (when (plusp count) (setf own-p t))
                   (settle)
                   (let ((typeout (shown-typeout)))
                     (holds (eq (plusp expected) (not (null typeout))))
                     (when typeout
                       (holds (= expected (length (zones-in 'clim3:presentation typeout))))
                       (let ((natural (clim3-sprawl:size
                                       (clim3-ext:vsprawl-for-width typeout 300))))
                         (holds (= (clim3:height typeout) (min natural 300)))))
                     (when (and typeout hide-p)
                       (apply #'click-at (blank-place typeout))
                       (holds (null (shown-typeout)))
                       (setf expected 0 own-p nil))))
          (when exit-p (throw 'leave-list nil))))
      (classify (list exit-p own-p))
      (holds (eq (not (null (shown-typeout)))
                 (and (not exit-p) (plusp expected)))))))

;;; A click on something in the output is as good as one in the window, and a button
;;; that is still down can drag it.
(defproperty typein.a-press-in-the-output-is-for-what-is-there
    ((lines (gen-integer-in 1 5)) (moves (gen-integer-in 0 3)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let* ((entry (edge-entry)) (log '())
           (probe (make-instance 'edge-probe
                                 :log (lambda (what) (push what log)))))
      (clim3:with-typeout (stream)
        (clim3:with-output-as-zone (stream probe))
        (terpri stream)
        (write-lines stream lines))
      (settle)
      (destructuring-bind (hpos vpos) (visible-place entry probe)
        (clim3-framebuffer:handle-pointer-position entry hpos vpos)
        (clim3-framebuffer:handle-button-press entry 1 0)
        (settle)
        (dotimes (index moves)
          (clim3-framebuffer:handle-pointer-position entry hpos (+ vpos 100 index))
          (settle)
          (holds (shown-typeout)))
        (clim3-framebuffer:handle-button-release entry 1 0))
      (settle)
      (holds (equal (reverse log)
                    (append '(:press) (make-list moves :initial-element :move)
                            '(:release))))
      (holds (null (shown-typeout)))
      (holds (null (clim3-ext:layers (edge-window)))))))

(defclass edge-probe (clim3:wrap)
  ((log :initarg :log :reader probe-log))
  (:default-initargs :children (clim3:brick 30 20 (clim3:opaque clim3:+red+))))

(defmethod clim3-ext:accepts-press-p ((zone edge-probe) event)
  (declare (ignore event))
  t)

(defmethod clim3:handle-event ((zone edge-probe) event)
  (typecase event
    (clim3:button-press-event (funcall (probe-log zone) :press) t)
    (clim3:button-release-event (funcall (probe-log zone) :release) t)
    (clim3:motion-event (when (clim3:event-buttons event)
                          (funcall (probe-log zone) :move)
                          t))))
