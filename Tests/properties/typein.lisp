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

(defproperty application.a-dialog-ends-its-typeout
    ((finish-p (gen-boolean)) (nested-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (with-edges (:width 600 :height 450 :window-count 2)
    (clim3:with-typeout (stream :window (second *edge-windows*))
      (write-line "Other output" stream))
    (flet ((dialog ()
             (clim3:accepting-values (:place :edge)
               (clim3:field :number 'integer :default 3)))
           (show ()
             (clim3:with-typeout (stream) (write-line "Details" stream))
             (holds (shown-typeout))
             (if finish-p (clim3:finish-dialog) (clim3:cancel-dialog))))
      (if nested-p
          (holds (eql 5 (first (run-script
                                (list #'dialog #'show
                                      (lambda () (holds (shown-typeout)) (clim3:supply 5)))
                                (lambda () (clim3:accept 'integer))))))
          (holds (eq finish-p (second (run-script (list #'show) #'dialog)))))
      (settle)
      (holds (null (shown-typeout)))
      (holds (shown-typeout (second *edge-windows*))))))

(defproperty application.a-modal-dialog-suspends-the-question
    ((finish-p (gen-boolean)) (other-p (gen-boolean)))
    (:suite :clim3.properties.application :cost :stateful)
  (with-edges (:width 600 :height 450 :window-count 2)
    (let ((window (if other-p (second *edge-windows*) (edge-window))))
      (flet ((ask ()
               (clim3:with-typeout (stream :window window)
                 (write-line "Help for the number" stream))
               (let ((output (shown-typeout window)))
                 (holds output)
                 (clim3:accepting-values (:window (edge-window))
                   (clim3:field :name 'string :default "Ada"))
                 (holds (eq output (shown-typeout window))))
               (clim3:supply 5))
             (answer ()
               (holds (shown-typeout window))
               (holds (null (clim3:supply 17)))
               (if finish-p (clim3:finish-dialog) (clim3:cancel-dialog))))
        (holds (eql 5 (first (run-script (list #'ask #'answer)
                                         (lambda () (clim3:accept 'integer))))))
        (settle)
        (holds (null (shown-typeout window)))))))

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
    ;; What was asked before a modal zone was opened is not asked in it.
    (let ((layer (first (clim3-ext:layers clim3:*port*))))
      (when (and layer (eq (first *open-things*) :modal))
        (dolist (typein (mapcan #'shown-typeins (open-windows)))
          (holds (not (eq (clim3-application::layer-around typein) layer))))))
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
                    (holds (caret-shown-p (typein-field) window))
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

;;; It does not matter where the question was. When its window is closed, it goes to a pane
;;; of another window, or to the edge of one, and nothing that has been typed is lost.
;;; When it is over, that window is as it was.

(defun close-edge-window (window)
  (clim3-application::forget-window clim3:*application* window)
  (clim3:disconnect window clim3:*port*)
  (settle))

(defun use-edge-window (window)
  "Have the keyboard and the pointer in WINDOW."
  (dolist (other (open-windows))
    (unless (eq other window)
      (clim3-framebuffer::handle-pointer-leave (edge-entry other))
      (clim3-framebuffer:handle-focus-out (edge-entry other))))
  (clim3-framebuffer:handle-focus-in (edge-entry window))
  (clim3-framebuffer:handle-pointer-position (edge-entry window) 5 5)
  (settle))

(defun add-edge-pane (window)
  "The first text field in WINDOW is still the one of the contents."
  (setf (clim3:child window) (clim3:vbox* (edge-content 2) (clim3:interactor-pane)))
  (settle))

(defproperty typein.a-question-survives-its-window
    ((old-pane-p (gen-boolean)) (new-pane-p (gen-boolean)) (depth (gen-integer-in 1 3))
     (texts (list (gen-member "" "4" "42" "4x") :min-length 3 :max-length 3))
     (focused-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (destructuring-bind (first second) *edge-windows*
      (when new-pane-p (add-edge-pane first))
      (when old-pane-p (add-edge-pane second))
      (when focused-p (clim3:focus (content-field first)))
      (use-edge-window second)
      ;; Without a pane in the second window, the question is in the first one if that has one.
      (let ((there-p (or old-pane-p (not new-pane-p)))
            (texts (subseq texts 0 depth))
            (answers '()))
        (classify (list old-pane-p new-pane-p (> depth 1)))
        (labels ((field ()
                   (typein-field))
                 (ask (texts)
                   (push (clim3:accept 'integer) answers)
                   texts)
                 (enter (text)
                   (clim3-framebuffer:handle-text-input
                    (edge-entry (if there-p second first)) text))
                 (deeper (texts)
                   (lambda ()
                     (enter (first texts))
                     (if (rest texts)
                         (progn
                           (setf (scripted-port-script clim3:*port*)
                                 (cons (deeper (rest texts))
                                       (scripted-port-script clim3:*port*)))
                           (ask (rest texts)))
                         (close-edge-window second))))
                 (check (text)
                   (lambda ()
                     (settle)
                     (holds (field))
                     (holds (string= text (clim3-gadgets:value (field))))
                     (holds (eq (field) (clim3:focused-zone first)))
                     (holds (= (if new-pane-p 0 1) (length (shown-typeins first))))
                     (setf (clim3-gadgets:value (field)) "")
                     (enter-at-first "7")
                     (press-key #\Return)))
                 (enter-at-first (text)
                   (clim3-framebuffer:handle-text-input (edge-entry first) text)))
          (run-script (cons (deeper texts) (mapcar #'check (reverse texts)))
                      (lambda () (ask texts))))
        (settle)
        (holds (equal answers (make-list depth :initial-element 7)))
        (holds (null (shown-typeins first)))
        (holds (null (clim3-ext:layers first)))
        (holds (eq (clim3:focused-zone first) (if focused-p (content-field first) nil)))
        (holds (string= "" (clim3-gadgets:value (content-field first))))))))

;;; A modal zone in the other window is not the place for a question that was there before.
(defproperty typein.a-question-is-not-put-into-a-modal-zone
    ((pane-p (gen-boolean)) (text (gen-member "" "4" "42")))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (destructuring-bind (first second) *edge-windows*
      (when pane-p (add-edge-pane second))
      (use-edge-window second)
      (let ((result
              (run-script
               (list (lambda ()
                       (clim3-framebuffer:handle-text-input (edge-entry second) text)
                       (clim3:with-modal-zone ((clim3:brick 50 30) :window first)
                         (clim3:event-loop clim3:*port*)))
                     (lambda ()
                       (close-edge-window second)
                       (holds (= 1 (length (clim3-ext:layers clim3:*port*))))
                       (press-key #\Esc))
                     (lambda ()
                       (settle)
                       (holds (null (clim3-ext:layers clim3:*port*)))
                       (holds (= 1 (length (shown-typeins first))))
                       (holds (string= text (clim3-gadgets:value (typein-field))))
                       (clim3-framebuffer:handle-text-input (edge-entry first) "1")
                       (press-key #\Return)))
               (lambda () (clim3:accept 'integer)))))
        (holds (equal (first result) (parse-integer (concatenate 'string text "1")))))
      (settle)
      (holds (null (clim3-ext:layers first))))))

(define-generator gen-prompt-place () #'symbolp
  (gen-member nil :documentation :prompt :other-prompt))

(defun prompt-place-panes (place)
  "A list of the pane, if any, that can show the prompt."
  (ecase place
    ((nil) '())
    (:documentation (list (clim3:pointer-documentation-pane)))
    (:prompt (list (clim3:prompt-pane)))
    (:other-prompt (let ((clim3:*application* (make-instance 'typing-application)))
                     (list (clim3:prompt-pane))))))

(defun shows-prompt-p (place)
  (and (member place '(:documentation :prompt)) t))

;;; What can only be pointed at has a prompt, and that goes to another window, too. A pane
;;; for the documentation of the pointer, or for the prompt of the application, shows it as
;;; well.
(defproperty typein.a-prompt-goes-to-another-window
    ((old-place (gen-prompt-place)) (new-place (gen-prompt-place)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2)
    (destructuring-bind (first second) *edge-windows*
      (flet ((prompt-count (window)
               (loop for typein in (shown-typeins window)
                     count (search "Question" (shown-text typein)))))
        (loop for window in *edge-windows*
              for place in (list new-place old-place)
              do (setf (clim3:child window)
                       (clim3:vbox (cons (edge-content 2) (prompt-place-panes place)))))
        (settle)
        (use-edge-window second)
        (run-script (list (lambda ()
                            (holds (= 0 (prompt-count first)))
                            (holds (= (if (shows-prompt-p old-place) 0 1) (prompt-count second)))
                            (close-edge-window second)
                            (holds (= (if (shows-prompt-p new-place) 0 1) (prompt-count first)))))
                    (lambda () (clim3:accept 'pointed-person :prompt "Question"))))
      (settle)
      (holds (null (clim3-ext:layers first))))))

;;; The field for an outer question in another pane can be seen, and the user can go on
;;; typing there while something else is asked for.
(defproperty typein.an-outer-text-can-be-modified-meanwhile
    ((example (gen-member '("2" "345") '(" to 5" "1 to 345") '("" "345")))
     (settled-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (mapc #'add-edge-pane *edge-windows*)
    (destructuring-bind (first second) *edge-windows*
      (destructuring-bind (more expected) example
        (flet ((outer-text ()
                 (clim3-gadgets:value
                  (first (zones-in 'clim3-application::interactor-field second)))))
          (use-edge-window second)
          (run-script
           (list (lambda ()
                   (clim3-framebuffer:handle-text-input (edge-entry second) "1")
                   (use-edge-window first)
                   (holds (eq (fourth *typed-persons*) (clim3:accept 'typed-name)))
                   (holds (string= (concatenate 'string "1" more) (outer-text)))
                   (when settled-p (settle))
                   (clim3:supply 345)
                   (holds (string= expected (string-right-trim " " (outer-text)))))
                 (lambda ()
                   (unless (string= more "")
                     (clim3-framebuffer:handle-text-input (edge-entry second) more))
                   (clim3:supply (fourth *typed-persons*))))
           (lambda () (clim3:accept 'typed-span))))))))

;;; Whatever has been asked in whichever window, the innermost question can be seen, also
;;; after a window has been closed, and after each answer.
(defproperty typein.the-innermost-question-is-on-top
    ((questions (list (tuple (gen-integer-in 0 2) (gen-boolean)) :min-length 1 :max-length 4))
     (close-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (destructuring-bind (first second) *edge-windows*
      (labels ((check (questions)
                 (settle)
                 (let* ((there-p (and (not close-p) (second (first questions))))
                        (typein (first (shown-typeins (if there-p second first))))
                        (layer (and typein (clim3-ext:parent typein)))
                        (top (and layer
                                  (find-if (lambda (zone)
                                             (typep zone 'clim3-application::typein))
                                           (clim3:children layer)))))
                   (holds top)
                   (holds (search (format nil "Question ~D" (length questions))
                                  (shown-text top)))
                   ;; Nobody types into a field that is covered.
                   (let ((focused (clim3:focused-zone (if there-p second first))))
                     (if (typable-index-p (first (first questions)))
                         (holds (and (typep focused 'clim3-application::interactor-field)
                                     (member focused (zones-in 'clim3-gadgets:text-field
                                                               top))))
                         (holds (null focused))))))
               ;; QUESTIONS are the ones that are open, innermost first.
               (ask (question questions)
                 (destructuring-bind (index there-p) question
                   (use-edge-window (if there-p second first))
                   (clim3:accept (edge-type index)
                                 :prompt (format nil "Question ~D" (1+ (length questions))))))
               (steps (open rest)
                 (if rest
                     (cons (lambda () (ask (first rest) open))
                           (steps (cons (first rest) open) (rest rest)))
                     (cons (lambda () (when close-p (close-edge-window second)))
                           (loop for left on open
                                 collect (let ((left left))
                                           (lambda ()
                                             (when (or close-p (shared-place-p left))
                                               (check left))
                                             (clim3:supply (edge-answer
                                                            (first (first left))))))))))
               ;; A field that is there already is used again, in whichever window it is.
               (shared-place-p (questions)
                 (loop for (nil there-p) in questions
                       always (eq there-p (second (first questions))))))
        (run-script (rest (steps '() questions))
                    (lambda () (ask (first questions) '()))))
      (settle)
      (holds (null (clim3-ext:layers first))))))

;;; A prompt covers the field of an outer question, and that gets the focus back.
(defproperty typein.a-covered-field-gets-no-keys
    ((text (gen-member "" "1" "x")) (closed-p (gen-boolean))
     (keys (list (gen-member '(#\Tab) '(#\Tab :shift)) :max-length 4)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (destructuring-bind (first second) *edge-windows*
      (let* ((window (if closed-p second first))
             (result
               (progn
                 (use-edge-window window)
                 (run-script
                  (list (lambda ()
                          (clim3-framebuffer:handle-text-input (edge-entry window) text)
                          (holds (eq (first *typed-persons*)
                                     (clim3:accept 'pointed-person :prompt "Point!")))
                          (settle)
                          (holds (string= text (clim3-gadgets:value (typein-field))))
                          (when (null keys)
                            (holds (eq (typein-field) (clim3:focused-zone first))))
                          (clim3:focus (typein-field))
                          (setf (clim3-gadgets:value (typein-field)) "5")
                          (press-key #\Return))
                        (lambda ()
                          (when closed-p (close-edge-window second))
                          (settle)
                          (dolist (key keys)
                            (type-keystroke (edge-entry first) key)
                            (holds (not (eq (typein-field) (clim3:focused-zone first)))))
                          (clim3-framebuffer:handle-text-input (edge-entry first) "2")
                          (press-key #\Return))
                        (supply (first *typed-persons*)))
                  (lambda () (clim3:accept 'integer))))))
        (holds (eql 5 (first result)))))))

;;; The key press gave no text, so what comes later is from somewhere else.
(defproperty typein.a-text-after-a-held-key-is-not-lost
    ((meanwhile (gen-member :release :focus :composition :other-text)) (char (gen-member #\x #\y)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let ((entry (edge-entry)))
      (clim3:focus (content-field))
      (show-lines 2)
      (settle)
      (clim3-framebuffer:handle-key-press entry (char-code #\x) 0
                                          :repeat-p t :text-follows-p t)
      (ecase meanwhile
        (:release (clim3-framebuffer::handle-key-release entry (char-code #\x) 0))
        (:focus (clim3-framebuffer:handle-focus-out entry)
         (clim3-framebuffer:handle-focus-in entry))
        (:composition (clim3-framebuffer:handle-composition entry "k" nil)
         (clim3-framebuffer:handle-composition entry "" nil))
        (:other-text (setf char #\k)))
      (clim3-framebuffer:handle-text-input entry (string char))
      (holds (string= (string char) (clim3-gadgets:value (content-field)))))))

;;; The field in another pane can be seen, so the user can answer the outer question there,
;;; unless that question can not be answered meanwhile.
(defproperty typein.an-outer-question-is-answered-in-its-pane
    ((text (gen-member "1" "x" "")) (override-p (gen-boolean)) (default-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (mapc #'add-edge-pane *edge-windows*)
    (destructuring-bind (first second) *edge-windows*
      (use-edge-window second)
      (let* ((inner nil)
             (person (first *typed-persons*))
             (answer (cond (override-p nil)
                           ((string= text "1") 1)
                           ((and default-p (string= text "")) 9)))
             (result
               (run-script
                (list (lambda ()
                        (clim3-framebuffer:handle-text-input (edge-entry second) text)
                        (use-edge-window first)
                        (setf inner (clim3:with-input-context
                                        ('typed-name :override override-p)
                                      (clim3-ext:await-answer)))
                        (clim3:supply 7))
                      (lambda ()
                        (type-keystroke (edge-entry second) '(#\Return)))
                      (lambda ()
                        (holds (null answer))
                        (holds (null (clim3-ext:part-request-p
                                      (first clim3-ext:*input-context*))))
                        (holds (= (if override-p 1 2) (length clim3-ext:*input-context*)))
                        (clim3:supply person)))
                (lambda ()
                  (apply #'clim3:accept 'integer (if default-p '(:default 9) '()))))))
        (classify (list override-p (not (null answer))))
        (holds (eq inner (if answer nil person)))
        (holds (eql (first result) (or answer 7)))))))

;;; Without any window there is no field, but the question can be answered or given up.
(defproperty typein.a-question-without-a-window
    ((pane-p (gen-boolean)) (depth (gen-integer-in 1 3)) (text (gen-member "" "4" "4x"))
     (ending (gen-member :supply :abort :throw)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (when pane-p (add-edge-pane (edge-window)))
    (let ((answers '()))
      (labels ((ask ()
                 (push (clim3:accept 'integer) answers))
               (steps (depth)
                 (if (= depth 1)
                     (list (lambda ()
                             (clim3-framebuffer:handle-text-input (edge-entry) text)
                             (close-edge-window (edge-window))
                             (holds (null (open-windows)))))
                     (cons #'ask (steps (1- depth)))))
               (end ()
                 (settle)
                 (holds (notany #'clim3-ext:part-request-p clim3-ext:*input-context*))
                 (ecase ending
                   (:supply (clim3:supply 7))
                   (:abort (clim3:abort))
                   (:throw (throw 'end-of-script :left)))))
        (let ((result (run-script (append (steps depth)
                                          (loop repeat depth collect #'end))
                                  #'ask)))
          (holds (equal answers (if (eq ending :supply)
                                    (make-list depth :initial-element 7)
                                    '())))
          (unless (eq ending :supply)
            (holds (eq result (if (eq ending :abort) :aborted :left))))))
      (settle)
      (holds (null clim3-ext:*input-context*))
      (holds (null (clim3-application::listed-panes clim3:*port*))))))

;;; A prompt that is shown anyway is not shown twice, and something that can only be
;;; pointed at gets no field.
(defproperty typein.shows-what-is-needed
    ((type (gen-integer-in 0 2)) (place (gen-prompt-place)) (interactor-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges ()
    (setf (clim3:child (edge-window))
          (clim3:vbox (append (prompt-place-panes place)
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
                      (holds (= (length typeins) (if (shows-prompt-p place) 0 1)))
                      (holds (null fields))))
               (when typeins
                 (holds (search "Question" (shown-text (first typeins))))))))
     (lambda () (clim3:accept (edge-type type) :prompt "Question")))))

;;; A pane can go away with its layout while something is asked for. The question, and what
;;; has been typed, can still be seen then.
(defclass switching-application (clim3:paned-application) ())

(defmethod clim3-ext:pane-names append ((application switching-application))
  '(content documentation prompt interactor))

(defmethod clim3-ext:make-pane ((application switching-application) pane-name)
  (ecase pane-name
    (content (edge-content 2))
    (documentation (clim3:pointer-documentation-pane))
    (prompt (clim3:prompt-pane))
    (interactor (clim3:interactor-pane))))

(defmethod clim3-ext:layout-names append ((application switching-application))
  '(nothing documentation prompt interactor))

(defmethod clim3-ext:make-layout ((application switching-application) layout-name)
  (clim3:vbox (cons (clim3-ext:pane-slot 'content)
                    (if (eq layout-name 'nothing)
                        '()
                        (list (clim3-ext:pane-slot layout-name))))))

(defproperty typein.a-switch-keeps-the-question-in-sight
    ((type (gen-integer-in 0 2))
     (layouts (list (gen-member 'nothing 'documentation 'prompt 'interactor)
                    :min-length 2 :max-length 5)))
    (:suite :clim3.properties.typein)
  (let ((application (make-instance 'switching-application))
        (port (make-instance 'scripted-port))
        (text (if (zerop type) "1" ""))
        (answer '()))
    (setf (clim3:current-layout application) (first layouts))
    (flet ((window ()
             (clim3-application::main-window application))
           (check ()
             (settle)
             (let ((question (first clim3-application::*questions*))
                   (window (clim3-application::main-window application)))
               (holds (search "Question" (shown-text window)))
               (when (typep question 'clim3-application::session)
                 (let ((field (clim3-application::field question)))
                   (holds (eq (clim3-ext:root-zone field) window))
                   (holds (string= text (clim3-gadgets:value field))))))))
      (setf (scripted-port-script port)
            (append
             (list (lambda ()
                     (setf answer (multiple-value-list
                                   (clim3:accept (edge-type type) :prompt "Question"))))
                   (lambda ()
                     (clim3-framebuffer:handle-text-input (edge-entry (window)) text)
                     (check)))
             (loop for layout in (rest layouts)
                   collect (let ((layout layout))
                             (lambda ()
                               (setf (clim3:current-layout application) layout)
                               (check))))
             (list (lambda ()
                     (clim3:supply (edge-answer type)))
                   (lambda ()
                     (settle)
                     (holds (eql (first answer) (edge-answer type)))
                     (holds (null (shown-typeins (window))))))))
      (call-with-application-list
       (lambda ()
         (catch 'end-of-script
           (clim3:run-application application :port port)))))))

;;; Whatever is asked, and whichever panes come and go, the user sees the prompt of the
;;; innermost question once.
(defclass prompt-place-application (switching-application)
  ((layouts :initarg :layouts :reader place-layouts)
   ;; What has been taken away: an association list from zones to their children.
   (detached-slots :initform '() :accessor detached-slots)))

(defmethod clim3-ext:pane-names append ((application prompt-place-application))
  '(other-prompt other-documentation))

(defmethod clim3-ext:make-pane ((application prompt-place-application) pane-name)
  (case pane-name
    (other-prompt (clim3:prompt-pane :command-loop-p t))
    (other-documentation (clim3:pointer-documentation-pane))
    (t (call-next-method))))

(defmethod clim3-ext:layout-names append ((application prompt-place-application))
  (loop for index below (length (place-layouts application)) collect index))

(defmethod clim3-ext:make-layout
    ((application prompt-place-application) (layout-name integer))
  (clim3:vbox (cons (clim3-ext:pane-slot 'content)
                    (loop for pane-name in (elt (place-layouts application) layout-name)
                          collect (clim3:wrap (clim3-ext:pane-slot pane-name))))))

(define-generator gen-place-layouts () #'consp
  (list (list (gen-member 'documentation 'prompt 'interactor 'other-prompt
                          'other-documentation)
              :max-length 4)
        :min-length 1 :max-length 4))

(define-generator gen-place-operation () #'consp
  (frequency (4 (tuple :ask (gen-integer-in 0 2)))
             (2 (tuple :wait))
             (3 (tuple :answer))
             (1 (tuple :abort))
             (4 (tuple :layout (gen-natural)))
             (3 (tuple :detach (gen-natural)))
             (2 (tuple :attach))
             (3 (tuple :point (gen-boolean)))))

(defun occurrences (string text)
  (loop for start = (search string text) then (search string text :start2 (1+ start))
        while start count t))

(defvar *open-questions*)

(defun ask-as-number (kind number)
  "A question of that KIND, which is an index of an edge type, or NIL for one that only
panes show."
  (let ((*open-questions* (cons kind *open-questions*))
        (prompt (format nil "Question ~D." number)))
    (if kind
        (clim3:accept (edge-type kind) :prompt prompt)
        (clim3:with-input-context ('string :prompt prompt)
          (clim3:event-loop clim3:*port*)))))

(defun slot-of-place (application index)
  "The zone around the slot of one of the panes that the layout shows, or NIL."
  (let ((slots (rest (clim3:children
                      (clim3:child (clim3-application::holder application))))))
    (and slots (nth (mod index (length slots)) slots))))

(defun check-prompt-place (application)
  ;; A question that has lost its place gets another one after the display is updated.
  (dotimes (count 3) (settle))
  (let* ((window (clim3-application::main-window application))
         (text (shown-text window))
         (count (length *open-questions*)))
    (cond ((zerop count)
           (holds (zerop (occurrences "Question" text)))
           (holds (null (shown-typeins window))))
          (t
           (let ((panes (append (zones-in 'clim3:prompt-pane window)
                                (zones-in 'clim3:pointer-documentation-pane window))))
             (classify (list (first *open-questions*) (min 2 (length panes))))
             (holds (= (occurrences (format nil "Question ~D." count) text)
                       (if (or (first *open-questions*) panes) 1 0))))))))

(defun perform-place-operation (application kind &optional argument)
  (ecase kind
    (:ask (when (< (length *open-questions*) 4)
            (ask-as-number argument (1+ (length *open-questions*)))))
    (:wait (when (< (length *open-questions*) 4)
             (ask-as-number nil (1+ (length *open-questions*)))))
    (:answer (when *open-questions*
               (let ((kind (first *open-questions*)))
                 (clim3:supply (if kind (edge-answer kind) "text")))))
    (:abort (clim3:abort))
    (:layout (setf (clim3:current-layout application)
                   (mod argument (length (place-layouts application)))))
    ;; Client code takes a zone away without telling anybody.
    (:detach (let ((place (slot-of-place application argument)))
               (when (and place (clim3:child place))
                 (push (cons place (clim3:child place)) (detached-slots application))
                 (setf (clim3:child place) nil))))
    (:attach (when (detached-slots application)
               (destructuring-bind (place . slot) (pop (detached-slots application))
                 (setf (clim3:child place) slot))))
    (:point (clim3-framebuffer:handle-pointer-position
             (edge-entry (clim3-application::main-window application))
             5 (if argument 45 5)))))

(defproperty typein.the-prompt-is-seen-once
    ((layouts (gen-place-layouts))
     (operations (list (gen-place-operation) :max-length 14)))
    (:suite :clim3.properties.typein :cost :stateful)
  (let ((application (make-instance 'prompt-place-application
                                    :layouts (or (mapcar #'remove-duplicates layouts) '(()))))
        (port (make-instance 'scripted-port))
        (*open-questions* '()))
    (setf (clim3:current-layout application) 0)
    (setf (scripted-port-script port)
          (append (loop for operation in operations
                        collect (let ((operation operation))
                                  (lambda ()
                                    (check-prompt-place application)
                                    (apply #'perform-place-operation application operation))))
                  (list (lambda () (check-prompt-place application)))))
    (call-with-application-list
     (lambda ()
       (catch 'end-of-script
         (clim3:run-application application :port port))))))

;;; While a menu is open, the user still sees what is asked for, once and where it was
;;; before. Nothing behind the menu can be answered. Behind a modal zone, no pane says
;;; what is asked for.
(defun prompt-places (window)
  "The size and the position of each zone that can show a prompt, and the text in it."
  (loop for zone in (append (zones-in 'clim3-application::typein window)
                            (zones-in 'clim3:prompt-pane window)
                            (zones-in 'clim3:pointer-documentation-pane window))
        collect (multiple-value-bind (root hpos vpos) (clim3-ext:root-zone zone)
                  (declare (ignore root))
                  (list (floor hpos) (floor vpos) (clim3:width zone) (clim3:height zone)
                        (occurrences "Question" (shown-text zone))))))

(defproperty typein.a-menu-leaves-the-question-in-sight
    ((places (list (gen-prompt-place) :max-length 3))
     (kind (gen-member :typed :pointed :none))
     (menus (list (gen-member :choice :escape) :min-length 1 :max-length 3)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let ((window (edge-window)) (answers '()))
      (setf (clim3:child window)
            (clim3:vbox (cons (edge-content 2) (mapcan #'prompt-place-panes places))))
      (settle)
      (flet ((places-now () (settle) (prompt-places window))
             (menu (ending expected)
               (list (lambda ()
                       (push (multiple-value-list
                              (clim3:menu-choose '(("One" :value 1) ("Two" :value 2))
                                                 :window window :hpos 20 :vpos 20))
                             answers))
                     (lambda ()
                       (settle)
                       (holds (zones-in 'clim3-gadgets::menu-panel window))
                       (holds (null clim3-ext:*input-context*))
                       (holds (equal expected (prompt-places window)))
                       (if (eq ending :escape)
                           (press-key #\Esc)
                           (progn (press-key :down) (press-key #\Return)))))))
        (let ((before nil))
          (run-script
           (append
            (list (lambda ()
                    (setf before (places-now))
                    (holds (= (if (eq kind :none) 0 1)
                              (reduce #'+ before :key #'alexandria:lastcar)))))
            (loop for ending in menus
                  append (let ((ending ending))
                           (list (lambda () (funcall (first (menu ending before))))
                                 (lambda () (funcall (second (menu ending before))))
                                 (lambda () (holds (equal before (places-now))))))))
           (lambda ()
             (ecase kind
               (:typed (clim3:accept 'integer :prompt "Question"))
               (:pointed (clim3:accept 'pointed-person :prompt "Question"))
               (:none (clim3:with-input-context ('clim3:command)
                        (clim3:event-loop clim3:*port*))))))
          (holds (equal (mapcar #'second (reverse answers))
                        (loop for ending in menus collect (eq ending :choice)))))))))

(5am:def-test typein.a-modal-zone-hides-the-question (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let ((window (edge-window)))
      (setf (clim3:child window) (clim3:vbox* (edge-content 2) (clim3:prompt-pane)))
      (settle)
      (flet ((question-count ()
               (settle)
               (occurrences "Question" (shown-text window))))
        (run-script
         (list (lambda ()
                 (5am:is (= 1 (question-count)))
                 (clim3:with-modal-zone ((clim3:brick 30 30))
                   (5am:is (= 0 (question-count))))
                 (5am:is (= 1 (question-count)))))
         (lambda () (clim3:accept 'pointed-person :prompt "Question")))))))

;;; The default text of a pane is for when nothing is asked for.
(defproperty typein.no-default-while-something-is-asked-for
    ((panes (list (gen-member :documentation :prompt) :min-length 1 :max-length 3))
     (typable-p (gen-boolean)) (prompt (gen-member "Question" nil)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let ((window (edge-window)))
      (setf (clim3:child window)
            (clim3:vbox (cons (edge-content 2)
                              (loop for pane in panes
                                    collect (ecase pane
                                              (:documentation (clim3:pointer-documentation-pane
                                                               :default "Do something."))
                                              (:prompt (clim3:prompt-pane
                                                        :default "Do something.")))))))
      (flet ((default-count ()
               (settle)
               (occurrences "Do something." (shown-text window))))
        (holds (= (length panes) (default-count)))
        (run-script (list (lambda ()
                            (when prompt
                              (holds (= 0 (default-count)))
                              (holds (= 1 (occurrences prompt (shown-text window)))))))
                    (lambda ()
                      (clim3:accept (if typable-p 'integer 'pointed-person) :prompt prompt)))
        (holds (= (length panes) (default-count)))
        ;; The command loop always asks for something.
        (clim3:with-input-context ('clim3:command)
          (holds (= (length panes) (default-count))))))))

;;; What is in a typein or a typeout is in the middle of a wide window, and not wider than
;;; it has to be. The zone around it is as wide as the window.
(defun window-extent (zone)
  "The horizontal position of ZONE in its window, and its width."
  (list (floor (nth-value 1 (clim3-ext:root-zone zone))) (clim3:width zone)))

(defun check-edge-column (zone width needed-width margin)
  (destructuring-bind (start zone-width) (window-extent zone)
    (let ((room (- width (* 2 margin))))
      (holds (= zone-width (min room (max needed-width 1100))))
      (holds (<= (abs (- start (- width (+ start zone-width)))) 1)))))

(defun frame-margin (zone)
  "How much there is at the left of ZONE in the zone at the edge, if ZONE is not moved."
  (let ((column (clim3-ext:parent zone)))
    (holds (typep column 'clim3-application::edge-column))
    (first (window-extent column))))

(defproperty typein.wide-windows-have-a-column
    ((width (frequency (3 (gen-member 900 1100 5120)) (2 (gen-integer-in 300 6000))))
     (typable-p (gen-boolean))
     (block-width (frequency (1 (gen-member 0)) (2 (gen-integer-in 10 6000)))))
    (:suite :clim3.properties.typein)
  (with-edges (:width width :height 400)
    (let ((window (edge-window)))
      (run-script
       (list (lambda ()
               (settle)
               (let* ((typein (first (shown-typeins window)))
                      (zone (clim3:child (first (zones-in 'clim3-application::edge-column
                                                          typein)))))
                 (holds (equal (list 0 width) (window-extent typein)))
                 (check-edge-column zone width 0 (frame-margin zone)))
               (clim3:with-typeout (stream)
                 (write-string "Some words." stream)
                 (when (plusp block-width)
                   (clim3-ext:append-block (clim3-text::sink stream)
                                           (clim3:brick block-width 10))))
               (settle)
               (let* ((typeout (first (clim3-application::shown-typeouts clim3:*port*)))
                      (output (clim3-application::output-surface-of typeout)))
                 (holds (equal (list 0 width) (window-extent typeout)))
                 (check-edge-column output width block-width (frame-margin output)))))
       (lambda ()
         (clim3:accept (if typable-p 'integer 'pointed-person) :prompt "Question"))))))

;;; The list of names begins where the field does, also if the field is in the page.
(defproperty typein.the-list-begins-where-the-field-does
    ((width (frequency (3 (gen-member 900 1100 5120)) (2 (gen-integer-in 300 6000))))
     (indentation (frequency (1 (gen-member nil)) (2 (gen-integer-in 0 4000)))))
    (:suite :clim3.properties.typein)
  (with-edges (:width width :height 400)
    (let ((window (edge-window)))
      (unless (null indentation)
        (setf (clim3:child window)
              (clim3:vbox* (edge-content 2)
                           (clim3:hbox* (clim3:hbrick (min indentation (floor width 2)))
                                        (clim3:interactor-pane)))))
      (settle)
      (run-script
       (list (lambda ()
               (settle)
               (let* ((pane (first (zones-in 'clim3:interactor-pane window)))
                      (session (clim3-application::session pane)))
                 (clim3-application::show-possibilities session)
                 (settle)
                 (let* ((typeout (first (clim3-application::shown-typeouts clim3:*port*)))
                        (column (first (zones-in 'clim3-application::edge-column typeout)))
                        (list-extent (window-extent (clim3:child column)))
                        (column-extent (window-extent column)))
                   (holds (equal (list 0 width) (window-extent typeout)))
                   (holds (= (first list-extent)
                             (max (first column-extent)
                                  (min (first (window-extent pane))
                                       (- (+ (first column-extent) (second column-extent))
                                          (second list-extent))))))))))
       (lambda () (clim3:accept 'typed-name :prompt "Question"))))))

;;; Nothing has to look at a field at the edge as long as nothing happens to it, but the
;;; anchor of a list can move.
(5am:def-test typein.columns-are-only-asked-for-an-anchor (:suite :clim3.properties.typein)
  (with-edges ()
    (run-script
     (list (lambda ()
             (settle)
             (let ((session (clim3-application::session
                             (first (zones-in 'clim3-application::typein-pane (edge-window))))))
               (clim3-application::show-possibilities session)
               (settle)
               (flet ((noted-p (zone)
                        (and (clim3-ext:changes-noted-p
                              (first (zones-in 'clim3-application::edge-column zone)))
                             t)))
                 (5am:is (eq t (noted-p (first (shown-typeins)))))
                 (5am:is (eq nil (noted-p (shown-typeout))))))))
     (lambda () (clim3:accept 'typed-name :prompt "Question")))))

;;; The list of names also follows a field that moves while the list is there, although
;;; nothing in the window gets another size than before.
(defproperty typein.the-list-follows-the-field
    ((way (gen-member :divider :scrolling))
     (steps (list (gen-integer-in 0 8) :min-length 2 :max-length 4)))
    (:suite :clim3.properties.typein)
  (with-edges (:width 5120 :height 400)
    (let* ((window (edge-window))
           (pane (clim3:interactor-pane))
           (contents (ecase way
                       (:divider (clim3-gadgets:hsplit (list (edge-content 2) pane)))
                       (:scrolling (clim3:hscroll
                                    (clim3:hbox* (clim3:hbrick 3000) (clim3:hbrick 900 pane)
                                                 (clim3:hbrick 3000))))))
           (starts '()))
      (setf (clim3:child window) (clim3:vbox* (edge-content 2) contents))
      (settle)
      (run-script
       (list (lambda ()
               (settle)
               (clim3-application::show-possibilities (clim3-application::session pane))
               (settle)
               (dolist (step (append '(0 8) steps))
                 (ecase way
                   (:divider (setf (clim3-gadgets:value contents) (list (+ 2 step) (- 14 step))))
                   (:scrolling (clim3:scroll-to contents (* 100 step) nil)))
                 (settle)
                 (let ((column (first (zones-in 'clim3-application::edge-column (shown-typeout))))
                       (start (first (window-extent pane))))
                   (pushnew start starts)
                   (holds (= start (first (window-extent (clim3:child column)))))))
               (holds (<= 2 (length starts)))))
       (lambda () (clim3:accept 'typed-name :prompt "Question"))))))

;;; The prompt of a part of a command is in the line that is typed, and the one of the
;;; command is above it. No pane in the same window repeats either of them.
(defproperty typein.the-prompt-of-a-part-is-in-the-line
    ((places (list (gen-prompt-place) :max-length 3))
     (text (gen-member "typed-pay " "typed-pay 5 " "typed-span "))
     (point-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (setf (clim3:child (edge-window))
          (clim3:vbox (list* (edge-content 2) (clim3:interactor-pane)
                             (mapcan #'prompt-place-panes places))))
    (settle)
    (run-script
     (list (lambda ()
             (let ((field (typein-field)))
               (clim3:focus field)
               (clim3-framebuffer:handle-text-input (edge-entry) text)
               (when point-p
                 (clim3-framebuffer:handle-pointer-position (edge-entry) 5 45))
               (settle)
               (let* ((request (first clim3-ext:*input-context*))
                      (annotation (second (alexandria:lastcar
                                           (clim3-gadgets:annotations field))))
                      (window (edge-window))
                      (panes (append (zones-in 'clim3:prompt-pane window)
                                     (zones-in 'clim3:pointer-documentation-pane window))))
                 (holds (clim3-ext:part-request-p request))
                 (holds (stringp annotation))
                 (holds (= 1 (occurrences "Which command?" (shown-text window))))
                 (dolist (pane panes)
                   (dolist (prompt (list "Which command?" annotation
                                         (clim3:input-context-prompt request)))
                     (holds (not (search prompt (shown-text pane))))))))))
     (lambda ()
       (clim3:with-input-context ('clim3:command :prompt "Which command?")
         (clim3-ext:await-answer :incomplete-command-p t))))))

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

;;; A key that is held down since before the output was there does nothing, and that is so
;;; for its text, too. An input method can send a text at any time.
(defproperty typein.the-text-of-a-held-key-is-ignored
    ((count (gen-integer-in 1 4)) (char (gen-member #\x #\Space)) (method-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let ((entry (edge-entry)) (field (content-field)))
      (clim3:focus field)
      (show-lines 2)
      (settle)
      (loop repeat count
            do (clim3-framebuffer:handle-key-press entry (char-code char) 0
                                                   :repeat-p t :text-follows-p t)
               (clim3-framebuffer:handle-text-input entry (string char)))
      (holds (shown-typeout))
      (holds (string= "" (clim3-gadgets:value field)))
      (when method-p
        (clim3-framebuffer:handle-key-press entry (char-code char) 0
                                            :repeat-p t :text-follows-p t))
      (clim3-framebuffer:handle-text-input entry (if method-p "ab" "y"))
      (holds (null (shown-typeout)))
      (holds (string= (if method-p "ab" "y") (clim3-gadgets:value field)))
      ;; Without any output, a key that is held down goes on writing.
      (clim3-framebuffer:handle-key-press entry (char-code #\z) 0
                                          :repeat-p t :text-follows-p t)
      (clim3-framebuffer:handle-text-input entry "z")
      (holds (string= (if method-p "abz" "yz") (clim3-gadgets:value field))))))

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

;;; A question that is over takes the output in its window along, and the output that the
;;; user has done something with, but none that has nothing to do with it.
(defproperty typein.output-in-another-window-stays
    ((ending (gen-member :type :supply :click-there :abort)) (key-there-p (gen-boolean))
     (during-p (gen-boolean)) (nested-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:window-count 2 :height 400)
    (destructuring-bind (first second) *edge-windows*
      (flet ((write-there ()
               (clim3:with-typeout (stream :window second)
                 (write-lines stream 2))
               (settle)))
        (use-edge-window first)
        (show-lines 1)
        (unless during-p (write-there))
        (let ((steps
                (append
                 (when during-p (list #'write-there))
                 (when key-there-p
                   (list (lambda () (type-keystroke (edge-entry second) '(#\x)))))
                 (list (lambda ()
                         (holds (shown-typeout first))
                         (holds (shown-typeout second))
                         (ecase ending
                           (:type (clim3-framebuffer:handle-text-input (edge-entry first)
                                                                       "Zed")
                            (press-key #\Return))
                           (:supply (clim3:supply (first *typed-persons*)))
                           (:abort (press-key #\Esc))
                           (:click-there
                            (destructuring-bind (hpos vpos)
                                (visible-place (edge-entry second)
                                               (first (zones-in 'clim3:presentation
                                                                (shown-typeout second))))
                              (click-at hpos vpos second)))))))))
          (run-script (if nested-p
                          (cons (lambda ()
                                  (clim3:accept 'typed-name)
                                  (holds (shown-typeout first))
                                  (holds (shown-typeout second))
                                  (throw 'end-of-script :left))
                                steps)
                          steps)
                      (lambda () (clim3:accept 'typed-name))))
        (settle)
        (let ((stays-p (not (or during-p key-there-p (eq ending :click-there)))))
          (classify stays-p)
          (holds (null (shown-typeout first)))
          (holds (eq stays-p (not (null (shown-typeout second)))))
          (when stays-p
            (type-keystroke (edge-entry second) '(#\x))
            (holds (null (shown-typeout second)))))))))

;;; When the body is left, only what it has opened itself goes away.
(defproperty typein.output-added-to-older-output-stays
    ((before (gen-integer-in 0 3)) (added (gen-integer-in 0 3)) (exit-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (show-lines before)
    (settle)
    (let ((typeout (shown-typeout)))
      (catch 'leave-list
        (clim3:with-typeout (stream)
          (write-lines stream added)
          (when exit-p (throw 'leave-list nil))))
      (settle)
      (let ((expected (cond ((plusp before) (+ before added)) (exit-p 0) (t added))))
        (classify (list (plusp before) exit-p))
        (holds (= expected (if (shown-typeout)
                               (length (zones-in 'clim3:presentation (shown-typeout)))
                               0)))
        (when (plusp before)
          (holds (eq typeout (shown-typeout))))))))

;;; A drag marks text of the output, which stays then, also when the text is copied. The
;;; next click hides it, and what has the focus keeps it.
(defproperty typein.a-drag-marks-the-output
    ((from (gen-integer-in 0 8)) (to (gen-integer-in 0 8)) (asking-p (gen-boolean))
     (focused-p (gen-boolean)) (ending (gen-member :click :object :key)))
    (:suite :clim3.properties.typein)
  (with-edges (:height 400)
    (let* ((clim3-port::*selections* nil) (entry (edge-entry)) (text (format nil "abcd~%efgh"))
           (marked (subseq text (min from to) (max from to))))
      (when focused-p (clim3:focus (content-field)))
      (clim3:with-typeout (stream)
        (write-line text stream)
        (write-lines stream 1))
      (settle)
      (let* ((typeout (shown-typeout))
             (surface (first (zones-in 'clim3-gadgets::output-surface typeout)))
             (output (clim3-application::transcript typeout)))
        (labels ((point-at (index)
                   (multiple-value-bind (row index) (floor index 5)
                     (multiple-value-bind (x y height)
                         (clim3-text::output-place-position
                          output (clim3-text::output-place (clim3:find-zone output row) index))
                       (destructuring-bind (hpos vpos width all) (area-of surface)
                         (declare (ignore width all))
                         (clim3-framebuffer:handle-pointer-position
                          entry (round (+ hpos x)) (floor (+ vpos y (/ height 2))))))))
                 (perform ()
                   (settle)
                   (let ((focused (clim3:focused-zone (edge-window))))
                     (point-at from)
                     (clim3-framebuffer:handle-button-press entry 1 0)
                     (settle)
                     (point-at to)
                     (settle)
                     (clim3-framebuffer:handle-button-release entry 1 0)
                     (settle)
                     (classify (list asking-p (= from to)))
                     (holds (eq (/= from to) (eq typeout (shown-typeout))))
                     (holds (eq focused (clim3:focused-zone (edge-window))))
                     (unless (= from to)
                       (holds (equal marked (clim3:output-selection-string surface)))
                       (type-keystroke entry '(#\c :control))
                       (settle)
                       (holds (equal marked (clim3:clipboard clim3:*port*)))
                       (holds (eq typeout (shown-typeout)))
                       (ecase ending
                         (:click (apply #'click-at (blank-place typeout)))
                         (:object
                          (apply #'click-at
                                 (visible-place
                                  entry (first (zones-in 'clim3:presentation typeout)))))
                         (:key (type-keystroke entry '(#\Esc))))
                       (settle)
                       (holds (null (shown-typeout)))
                       (holds (eq focused (clim3:focused-zone (edge-window))))))))
          (run-script (list #'perform)
                      (if asking-p
                          (lambda () (clim3:accept 'pointed-person))
                          (lambda () (clim3:event-loop clim3:*port*))))
          (settle)
          (holds (null (shown-typeout))))))))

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
