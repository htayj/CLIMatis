(cl:in-package #:clim3-properties)

;;; Following the pointer with TRACK-POINTER, against a model.
;;;
;;; Three tiles are on a board, which is 7 pixels from the edges of the window. A
;;; press on a tile starts to drag it, and a press on the board itself drags the
;;; band. A tile is lifted while it is dragged, and it goes home at the end.
;;;
;;; Each operation goes through the event loop:
;;;
;;;   (:move hpos vpos) (:leave) (:press button) (:release button)
;;;   (:key) (:escape repeat-p) (:focus-out) (:give-up) (:close)
;;;   (:remove tile)
;;;   (:grab tile)              the program starts a drag, whatever the buttons do
;;;   (:arm callback actions)   the next time that a drag calls its CALLBACK, which
;;;                             is :start, :motion or :end, it transfers control if
;;;                             ACTIONS is :throw. Otherwise it opens a dialog, in
;;;                             which the operations ACTIONS happen.

(defparameter *tile-homes* #((3 3) (23 3) (3 23)))
(defparameter *tile-size* 15)
(defparameter *board-origin* 7)
(defparameter *board-size* 66)

(defun tracking-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:move :leave :press :release :key :escape :focus-out :give-up :close
                 :remove :grab :arm))
       (or (not (eq (first operation) :arm))
           (eq (third operation) :throw)
           (every #'tracking-operation-p (third operation)))
       t))

(defun gen-plain-tracking-operation ()
  (generator
   (frequency (8 (tuple :move (gen-integer-in -5 85) (gen-integer-in -5 85)))
              (8 (tuple :move (gen-integer-in 10 45) (gen-integer-in 10 45)))
              (1 (tuple :leave))
              (10 (tuple :press (gen-integer-in 1 2)))
              (6 (tuple :release (gen-integer-in 1 2)))
              (1 (tuple :key))
              (2 (tuple :escape (gen-boolean)))
              (1 (tuple :focus-out))
              (1 (tuple :give-up))
              (1 (tuple :close))
              (2 (tuple :remove (gen-integer-in 0 2)))
              (2 (tuple :grab (gen-integer-in 0 2))))))

(define-generator gen-tracking-operation (&optional (depth 2)) #'tracking-operation-p
  (if (zerop depth)
      (gen-plain-tracking-operation)
      (flet ((inner ()
               (generator (chain () (gen-tracking-operation (1- depth))))))
        (generator
         (frequency (8 (gen-plain-tracking-operation))
                    (1 (tuple :arm (gen-member :start :motion :end) (gen-member :throw)))
                    (2 (tuple :arm (gen-member :start :motion :end)
                              (list (inner) :max-length 4))))))))

;;; What both the clients and the model write to the log: (:start number item),
;;; (:motion number hpos vpos), (:end number hpos vpos) and (:key).

(defvar *tracking-log*)
(defvar *tracking-count*)
(defvar *tracking-armed*)
(defvar *tracking-perform*)

(defun log-tracking (&rest entry)
  (push entry *tracking-log*))

(defun run-armed (callback)
  (let ((actions (shiftf (getf *tracking-armed* callback) nil)))
    (when (eq actions :throw)
      (throw 'exit :exit))
    (mapc *tracking-perform* actions)))

(defmacro with-tracking-log (() &body body)
  `(let ((*tracking-log* '())
         (*tracking-count* 0)
         (*tracking-armed* '())
         (*tracking-perform* (constantly nil)))
     ,@body))

;;; The clients. STYLE says what a tile does with a press: :accept, :silent if it
;;; starts a drag but does not say that it has accepted the press, or :decline.
;;; The positions are relative to the board, or to the tile itself, which then does
;;; not move.

(defclass drag-tile (clim3:wrap)
  ((index :initarg :index :reader tile-index)
   (style :initarg :style :reader tile-style)
   (moves-p :initarg :moves-p :reader tile-moves-p)))

(defclass drag-board (clim3:wrap) ())

(defun put-tile-home (tile)
  (destructuring-bind (hpos vpos) (aref *tile-homes* (tile-index tile))
    (setf (clim3:hpos tile) hpos (clim3:vpos tile) vpos (clim3:depth tile) 0)))

(defun tile-home-p (tile)
  (equal (list (clim3:hpos tile) (clim3:vpos tile) (clim3:depth tile))
         (append (aref *tile-homes* (tile-index tile)) '(0))))

(defun drag-tile (tile board)
  (let ((number (incf *tracking-count*)))
    (log-tracking :start number (tile-index tile))
    (setf (clim3:depth tile) -1)
    (clim3:track-pointer tile
      :relative-to (if (tile-moves-p tile) board tile)
      :motion (lambda (hpos vpos)
                (log-tracking :motion number hpos vpos)
                (when (tile-moves-p tile)
                  (setf (clim3:hpos tile) hpos (clim3:vpos tile) vpos))
                (run-armed :motion))
      :end (lambda (hpos vpos)
             (log-tracking :end number hpos vpos)
             (put-tile-home tile)
             (run-armed :end)))
    (run-armed :start)))

(defun drag-band (board)
  (let ((number (incf *tracking-count*)))
    (log-tracking :start number :band)
    (clim3:track-pointer board
      :motion (lambda (hpos vpos)
                (log-tracking :motion number hpos vpos)
                (run-armed :motion))
      :end (lambda (hpos vpos)
             (log-tracking :end number hpos vpos)
             (run-armed :end)))
    (run-armed :start)))

(defmethod clim3:handle-event ((tile drag-tile) (event clim3:button-press-event))
  (unless (eq (tile-style tile) :decline)
    (drag-tile tile (clim3-ext:parent (clim3-ext:parent tile)))
    (eq (tile-style tile) :accept)))

(defmethod clim3:handle-event ((board drag-board) (event clim3:button-press-event))
  (drag-band board)
  t)

(defclass tracking-key-handler (clim3:key-handler) ())

(defmethod clim3:handle-key-press ((handler tracking-key-handler) code modifiers)
  (declare (ignore code modifiers))
  (log-tracking :key))

(defmethod clim3:handle-key-release ((handler tracking-key-handler) code modifiers)
  (declare (ignore code modifiers)))

(defun make-drag-tiles (styles)
  (loop for (style moves-p) in styles
        for index from 0
        for tile = (make-instance 'drag-tile
                                  :index index :style style :moves-p moves-p
                                  :children (clim3:brick *tile-size* *tile-size*))
        do (put-tile-home tile)
        collect tile))

(defun perform-tracking-operation (port zone board tiles pointer operation)
  "Let the event loop handle OPERATION. POINTER is a cons of where the user has moved
the pointer."
  (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
    (labels ((post (kind &rest arguments)
               (when entry
                 (clim3-ext:post-event port (list* kind entry arguments))))
             (post-button (kind button)
               (post kind button 0 (car pointer) (cdr pointer) 1))
             (down-p (button)
               (and entry
                    (member (first (clim3-sdl:decode-button button 0))
                            (clim3-framebuffer::buttons entry)))))
      (destructuring-bind (kind &optional a b) operation
        (ecase kind
          (:move (setf (car pointer) a (cdr pointer) b)
           (post :motion a b))
          (:leave (post :leave))
          (:press (unless (down-p a) (post-button :button-press a)))
          (:release (when (down-p a) (post-button :button-release a)))
          (:key (post :key-press (char-code #\a) 0))
          (:escape (post :key-press (char-code #\Esc) 0 :repeat-p a))
          (:focus-out (post :focus-out))
          (:give-up (clim3:release-capture port))
          (:close (clim3:disconnect zone port))
          (:remove
           (let ((table (clim3:children board)))
             (setf (clim3:children table)
                   (remove (nth a tiles) (clim3:children table)))))
          (:grab (drag-tile (nth a tiles) board))
          (:arm (setf (getf *tracking-armed* a) b))))
      (clim3:process-events port))))

;;; The model. It knows nothing about captures, only which drag is going on.

(defstruct (tracking-model (:conc-name model-))
  styles
  (connected-p t)
  (present (list 0 1 2))
  (down '())
  (pointer nil)                         ; NIL if it is not in the window
  (last (list 0 0))
  (aimed (list 0 0))                    ; where the user moved it to
  (drag nil)                            ; (number item), or NIL
  (aborting-p nil))

(defun model-attached-p (model item)
  (and (model-connected-p model)
       (or (eq item :band) (member item (model-present model)))))

(defun model-relative-position (model item)
  (let ((origin (if (or (eq item :band) (second (nth item (model-styles model))))
                    '(0 0)
                    (aref *tile-homes* item))))
    (loop for coordinate in (model-last model)
          for offset in origin
          collect (- coordinate *board-origin* offset))))

(defun model-end (model &optional released-p)
  (let ((drag (shiftf (model-drag model) nil)))
    (when drag
      (apply #'log-tracking :end (first drag)
             (if released-p
                 (model-relative-position model (second drag))
                 '(nil nil)))
      (run-armed :end))))

(defun model-start (model item)
  (let ((number (incf *tracking-count*)))
    (log-tracking :start number item)
    (cond ((model-attached-p model item)
           (let ((previous (shiftf (model-drag model) (list number item))))
             (when previous
               (log-tracking :end (first previous) nil nil)
               (run-armed :end))))
          (t
           (log-tracking :end number nil nil)
           (run-armed :end)))
    (run-armed :start)))

(defun model-move (model position)
  (unless (equal position (model-pointer model))
    (setf (model-pointer model) position
          (model-last model) position)
    (when (model-drag model)
      (destructuring-bind (number item) (model-drag model)
        (apply #'log-tracking :motion number (model-relative-position model item))
        (run-armed :motion)))))

(defun model-item-at (model position)
  (flet ((inside-p (left top size)
           (and (<= left (first position) (+ left size -1))
                (<= top (second position) (+ top size -1)))))
    (cond ((null position) nil)
          ((loop for item in (model-present model)
                 for (left top) = (aref *tile-homes* item)
                 when (and (inside-p (+ *board-origin* left) (+ *board-origin* top)
                                     *tile-size*)
                           (not (eq (first (nth item (model-styles model))) :decline)))
                   return item))
          ((inside-p *board-origin* *board-origin* *board-size*) :band))))

(defun model-perform (model operation)
  (destructuring-bind (kind &optional a b) operation
    (case kind
      (:arm (setf (getf *tracking-armed* a) b))
      (:grab (model-start model a))
      (:remove
       (setf (model-present model) (remove a (model-present model))))
      (:move (setf (model-aimed model) (list a b))))
    (when (model-connected-p model)
      (case kind
        (:move (model-move model (list a b)))
        (:leave (setf (model-pointer model) nil))
        (:press
         (unless (member a (model-down model))
           (model-move model (model-aimed model))
           (pushnew a (model-down model))
           (unless (model-drag model)
             (let ((item (model-item-at model (model-pointer model))))
               (when item (model-start model item))))))
        (:release
         (when (member a (model-down model))
           (model-move model (model-aimed model))
           (setf (model-down model) (remove a (model-down model)))
           (when (null (model-down model))
             (model-end model t))))
        ((:key :escape)
         (unless (and a (model-aborting-p model))
           (setf (model-aborting-p model)
                 (and (eq kind :escape) (model-drag model) t))
           (if (model-aborting-p model)
               (model-end model)
               (log-tracking :key))))
        (:focus-out (setf (model-down model) '())
         (model-end model))
        (:give-up (model-end model))
        (:close (setf (model-connected-p model) nil
                      (model-down model) '())
         (model-end model))))
    (when (and (model-drag model)
               (not (model-attached-p model (second (model-drag model)))))
      (model-end model))))

(defun check-tracking-log (log)
  "Each drag in LOG, oldest entry first, has one end and is told nothing after that."
  (let ((open '()) (ended '()))
    (loop for (kind number) in log
          do (ecase kind
               (:start (push number open))
               (:motion (holds (member number open)))
               (:end (holds (member number open))
                (holds (not (member number ended)))
                (setf open (remove number open))
                (push number ended))
               (:key)))
    (holds (null open))))

(defproperty tracking.matches-a-model
    ((styles (tuple (tuple (gen-member :accept :silent :decline) (gen-boolean))
                    (tuple (gen-member :accept :silent :decline) (gen-boolean))
                    (tuple (gen-member :accept :silent :decline) (gen-boolean))))
     (operations (list (gen-tracking-operation))))
    (:suite :clim3.properties.tracking)
  (with-tracking-log ()
    (with-connected-zone (zone port entry '(:empty) 80 80)
      (let* ((clim3:*key-handler* (make-instance 'tracking-key-handler))
             (tiles (make-drag-tiles styles))
             (board (make-instance 'drag-board :children (clim3:bboard tiles)))
             (pointer (cons 0 0))
             (model (make-tracking-model :styles styles))
             (expected '())
             (expected-count 0)
             (expected-armed '()))
        (setf (clim3:children zone) (clim3:border *board-origin* board))
        (clim3-framebuffer:update-entry entry)
        (let ((*tracking-perform* (lambda (operation)
                                    (perform-tracking-operation
                                     port zone board tiles pointer operation))))
          (dolist (operation (append operations '((:close))))
            (when (eq (catch 'exit
                        (perform-tracking-operation
                         port zone board tiles pointer operation)
                        nil)
                      :exit)
              (classify :exit)
              (clim3:process-events port))
            (let ((*tracking-log* expected)
                  (*tracking-count* expected-count)
                  (*tracking-armed* expected-armed)
                  (*tracking-perform* (lambda (operation)
                                        (model-perform model operation))))
              (catch 'exit (model-perform model operation))
              (setf expected *tracking-log*
                    expected-count *tracking-count*
                    expected-armed *tracking-armed*))
            (holds (equal *tracking-log* expected))
            (let ((item (second (model-drag model))))
              (classify (if item (list :dragging (first operation)) :idle))
              (holds (eq (clim3:captured-zone port)
                         (case item
                           ((nil) nil)
                           (:band board)
                           (t (nth item tiles)))))
              (dolist (tile tiles)
                (unless (eql item (tile-index tile))
                  (holds (tile-home-p tile))))))
          (check-tracking-log (reverse *tracking-log*)))))))

(5am:test (tracking.both-functions-can-be-left-out :suite :clim3.properties.tracking)
  (with-connected-zone (zone port entry '(:empty) 80 80)
    (flet ((drag (&rest arguments)
             (clim3-framebuffer:handle-pointer-position entry 1 1)
             (clim3-framebuffer:handle-button-press entry 1 0)
             (apply #'clim3:track-pointer zone arguments)
             (clim3-framebuffer:handle-pointer-position entry 2 2)
             (clim3-framebuffer:handle-button-release entry 1 0)
             (null (clim3:captured-zone port))))
      (5am:is (drag))
      (5am:is (drag :motion nil :end nil)))))

(5am:test (tracking.zone-without-a-window :suite :clim3.properties.tracking)
  (let ((ends '()))
    (clim3:track-pointer (clim3:sponge)
                         :end (lambda (hpos vpos) (push (list hpos vpos) ends)))
    (5am:is (equal '((nil nil)) ends))
    (5am:is (null (clim3-ext:pointer-position nil (clim3:sponge))))))

(5am:test (tracking.pointer-position-is-relative :suite :clim3.properties.tracking)
  (with-connected-zone (zone port entry '(:empty) 80 80)
    (let ((inner (clim3:sponge)))
      (setf (clim3:children zone) (clim3:border 7 inner))
      (clim3-framebuffer:update-entry entry)
      (clim3-framebuffer:handle-pointer-position entry 10 20)
      (clim3-framebuffer:handle-pointer-leave entry)
      (5am:is (equal '(3 13) (multiple-value-list
                              (clim3-ext:pointer-position port inner)))))))

;;; A command asks for an argument while the pointer is dragged. The first escape
;;; ends the drag, and the second one abandons the command.
(5am:test (tracking.escape-keeps-the-command :suite :clim3.properties.tracking)
  (with-connected-zone (zone port entry '(:empty) 80 80)
    (let ((clim3:*key-handler*
            (make-instance 'clim3:key-processor-key-handler
                           :processor (make-instance 'clim3:standard-key-processor)))
          (clim3-ext:*input-context*
            (list (make-instance 'clim3:input-context
                                 :type (clim3:ptype 'integer) :tag :accept)))
          (ends '()))
      (flet ((escape-aborts-p ()
               (let ((outcome :aborted))
                 (catch 'clim3:abort
                   (clim3-framebuffer:handle-key-press entry (char-code #\Esc) 0)
                   (setf outcome nil))
                 (eq outcome :aborted))))
        (clim3-framebuffer:handle-pointer-position entry 1 1)
        (clim3-framebuffer:handle-button-press entry 1 0)
        (clim3:track-pointer zone :end (lambda (&rest position) (push position ends)))
        (5am:is (not (escape-aborts-p)))
        (5am:is (equal '((nil nil)) ends))
        (5am:is (escape-aborts-p))))))
