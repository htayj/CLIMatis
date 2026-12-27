(cl:in-package #:clim3-properties)

;;; What is at an edge of a window, and the render loop: the contents leave room for it,
;;; the marks of the window stay believable, and nothing else is painted for a key.

(defun edge-tile (height &optional (color 1))
  (clim3:brick 20 height (clim3:opaque (aref *zone-colors* color))))

(defun highest (heights)
  (reduce #'max heights :initial-value 0))

(define-generator gen-edge-change () #'consp
  (frequency (3 (tuple :typein (gen-integer-in 1 30)))
             (3 (tuple :typeout (gen-integer-in 1 90)))
             (3 (tuple :remove (gen-member :top :bottom) (gen-natural)))
             (2 (tuple :grow (gen-member :top :bottom) (gen-natural) (gen-integer-in 1 40)))
             (2 (tuple :resize (gen-integer-in 30 90) (gen-integer-in 20 90)))
             (1 (tuple :color (gen-integer-in 0 5)))))

;;; All changes in an element of UPDATES are made before the window is updated.
(defproperty typein.contents-leave-room
    ((updates (list (list (gen-edge-change) :min-length 1 :max-length 3)
                    :min-length 1 :max-length 6))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.typein)
  (let* ((contents (clim3:opaque (aref *zone-colors* 0)))
         (window (clim3:window contents))
         (width 80) (height 70)
         ;; Elements of the form (SIDE FLOATING BRICK).
         (shown '()))
    (call-with-damage-window
     window (* scale width) (* scale height) scale
     (lambda (entry)
       (let ((pixels (check-damage entry (copy-pixels entry))))
         (flet ((show (side size)
                  (let ((brick (clim3:wrap (edge-tile size))))
                    (push (list side
                                (clim3-gadgets:show-edge-zone
                                 window brick side 'clim3-gadgets:transient-zone)
                                brick)
                          shown)))
                (choose (side index)
                  (let ((some (remove side shown :key #'first :test-not #'eq)))
                    (if some (elt some (mod index (length some))) nil))))
           (dolist (changes updates)
             (loop for (kind a b c) in changes
                   do (ecase kind
                        (:typein (show :bottom a))
                        (:typeout (show :top a))
                        (:remove (let ((chosen (choose a b)))
                                   (when chosen
                                     (clim3-gadgets:hide-edge-zone (second chosen))
                                     (setf shown (remove chosen shown :test #'eq)))))
                        (:grow (let ((chosen (choose a b)))
                                 (when chosen
                                   (setf (clim3:child (third chosen)) (edge-tile c 3)))))
                        (:resize
                         (setf width a height b)
                         (set-test-entry-size entry (ceiling (* scale a)) (ceiling (* scale b))))
                        (:color (setf (clim3:color contents) (aref *zone-colors* a)))))
             (setf pixels (check-damage entry pixels))
             (let ((bottoms (loop for (side floating) in shown
                                  when (eq side :bottom)
                                    collect (clim3:height floating))))
               (classify (cond ((null bottoms) :nothing-below)
                               ((find :top shown :key #'first) :both)
                               (t :below)))
               (holds (= (clim3:height contents)
                         (- (clim3:height window) (highest bottoms))))
               (holds (= (clim3:width contents) (clim3:width window)))
               (loop for (side floating brick) in shown
                     do (when (eq side :bottom)
                          (holds (= (clim3:height window)
                                    (+ (clim3:vpos floating) (clim3:height floating))))
                          ;; The highest one gives all of them their height.
                          (holds (>= (clim3:height floating)
                                     (min (clim3:height window)
                                          (clim3:height brick)))))))
             (when (null shown)
               (holds (null (clim3-ext:layers window)))))))))))

;;; Only an application can have two layers that take space. Both begin at the bottom edge.

(defclass bottom-layer (clim3-ext:layer clim3:visit) ())

(defmethod clim3-ext:takes-space-p ((layer bottom-layer))
  t)

(defproperty typein.the-highest-layer-counts
    ((heights (list (gen-integer-in 1 40) :min-length 1 :max-length 3))
     (new-heights (list (gen-integer-in 1 40) :min-length 3 :max-length 3)))
    (:suite :clim3.properties.typein)
  (let* ((contents (clim3:opaque clim3:+red+))
         (window (clim3:window contents)))
    (call-with-damage-window
     window 60 80 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((bricks (loop for height in heights
                           collect (let ((layer (make-instance 'bottom-layer))
                                         (brick (clim3:wrap (edge-tile height))))
                                     (clim3-ext:add-overlay window layer)
                                     (clim3-ext:float-zone layer brick :side :bottom)
                                     brick))))
         (clim3-framebuffer:update-entry entry)
         (holds (= (clim3:height contents) (- 80 (highest heights))))
         (loop for brick in bricks
               for height in new-heights
               do (setf (clim3:child brick) (edge-tile height)))
         (clim3-framebuffer:update-entry entry)
         (holds (= (clim3:height contents)
                   (- 80 (highest (subseq new-heights 0 (length bricks)))))))))))

;;; The marks of a window

(defun show-typein (window zone)
  (let ((typein (clim3-gadgets:show-edge-zone
                 window zone :bottom 'clim3-application::typein)))
    (setf (clim3-application::on-close typein)
          (lambda () (clim3-gadgets:hide-edge-zone typein)))
    typein))

(defparameter *edge-contents*
  (list (list :pane (lambda (window)
                      (setf (clim3:child window)
                            (clim3:vbox* (clim3:interactor-pane) (edge-tile 10)))))
        (list :documentation
              (lambda (window)
                (setf (clim3:child window)
                      (clim3:vbox* (clim3:pointer-documentation-pane) (edge-tile 10)))))
        (list :typein (lambda (window)
                        (show-typein
                         window (make-instance 'clim3-application::typein-pane))))
        (list :typeout (lambda (window)
                         (clim3:with-typeout (stream :window window)
                           (format stream "one~%two~%"))))))

(defproperty typein.marks-stay-believable
    ((kinds (list (apply #'gen-member (mapcar #'first *edge-contents*))
                  :min-length 1 :max-length 3)))
    (:suite :clim3.properties.typein)
  (let* ((window (clim3:window (edge-tile 10)))
         (tile (clim3:opaque clim3:+red+)))
    (call-with-damage-window
     window 400 300 1
     (lambda (entry)
       (dolist (kind kinds)
         (funcall (second (assoc kind *edge-contents*)) window)
         (clim3-framebuffer:update-entry entry))
       (clim3-gadgets:show-edge-zone window (clim3:brick 5 5 tile) :top
                                     'clim3-application::typeout)
       (dotimes (i 5)
         (setf (clim3:color tile) (aref *zone-colors* i))
         (clim3-framebuffer:update-entry entry))
       (holds (eq t (clim3-framebuffer::marks-complete-p entry)))
       (holds (clim3-framebuffer::linked-p entry))
       ;; Nobody who could know it is asked.
       (labels ((check (zone)
                  (when (typep zone '(or clim3:interactor-pane clim3-gadgets::overlay
                                      clim3:pointer-documentation-pane
                                      clim3-application::typein clim3-application::typeout
                                      clim3-application::column))
                    (holds (clim3-ext:changes-noted-p zone) "~S" zone))
                  (when (typep zone 'clim3-ext:compound-mixin)
                    (clim3-ext:map-over-children #'check zone))))
         (check window))))))

;;; Typing into a pane, without an event loop

(defun call-typing-into-a-pane (function names &key (width 400) (height 300) (above nil))
  "Call FUNCTION with the window entry, the pane and its field while one of NAMES is asked
for."
  (let* ((pane (make-instance 'clim3-application::typein-pane))
         (window (clim3:window (or above (clim3:opaque clim3:+white+))))
         (request (make-instance 'clim3:input-context
                    :type (clim3:ptype 'member :choices names) :prompt "Which?" :tag nil)))
    (call-with-damage-window
     window width height 1
     (lambda (entry)
       (show-typein window (clim3:border 4 pane))
       (let* ((clim3-ext:*input-context* (list request))
              (session (make-instance 'clim3-application::session
                         :pane pane :request request :outer-requests '()
                         :incomplete-command-p nil))
              (field (clim3-application::field session)))
         (clim3-application::show-session pane session)
         (clim3:focus field)
         (multiple-value-bind (elements indices caret) (clim3-application::contents session)
           (clim3-application::show-reading session elements indices caret))
         (dotimes (i 4)
           (clim3-framebuffer:update-entry entry))
         (funcall function entry pane field))))))

(defproperty typein.candidates-keep-their-zones
    ((typed (gen-member "a" "ab" "b" "x")))
    (:suite :clim3.properties.typein)
  (let ((names '("abbot" "abel" "adam" "bert" "bob")))
    (call-typing-into-a-pane
     (lambda (entry pane field)
       (declare (ignore field))
       (loop for char across typed
             do (let ((before (clim3-application::candidate-zones pane)))
                  (clim3-framebuffer:handle-text-input entry (string char))
                  (clim3-framebuffer:update-entry entry)
                  (let ((now (clim3-application::candidate-zones pane)))
                    (classify (if now :candidates :none))
                    (loop for (candidate . zone) in now
                          do (holds (eq zone (cdr (find (clim3-presentation::candidate-name
                                                         candidate)
                                                        before
                                                        :key (lambda (entry)
                                                               (clim3-presentation::candidate-name
                                                                (car entry)))
                                                        :test #'string=)))))))))
     names)))

(defproperty typein.a-candidate-stays-highlighted ((index (gen-integer-in 0 1)))
    (:suite :clim3.properties.typein)
  (call-typing-into-a-pane
   (lambda (entry pane field)
     (declare (ignore field))
     (let ((zone (cdr (elt (clim3-application::candidate-zones pane) index))))
       (multiple-value-bind (root hpos vpos) (clim3-ext:root-zone zone)
         (declare (ignore root))
         (clim3-framebuffer:handle-pointer-position
          entry (+ (floor hpos) 4) (+ (floor vpos) 4)))
       (clim3-framebuffer:update-entry entry)
       (holds (eq zone (clim3-framebuffer::highlighted-zone entry)))
       (clim3-framebuffer:handle-text-input entry "a")
       (clim3-framebuffer:update-entry entry)
       (holds (eq zone (clim3-framebuffer::highlighted-zone entry)))))
   '("abbot" "abel")))

;;; Nothing is left behind

(defproperty typein.the-port-forgets-what-is-gone
    ((count (gen-integer-in 1 5)) (closed-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (let* ((window (clim3:window (edge-tile 10)))
         (port nil))
    (call-with-damage-window
     window 200 100 1
     (lambda (entry)
       (setf port (clim3-framebuffer:port entry))
       (loop for i below count
             do (let ((typein (show-typein
                               window (make-instance 'clim3-application::typein-pane))))
                  (clim3:with-typeout (stream :window window)
                    (write-line "text" stream))
                  (clim3-framebuffer:update-entry entry)
                  (holds (= 2 (length (clim3-application::listed-panes port))))
                  (unless (and closed-p (= i (1- count)))
                    (clim3-gadgets:hide-edge-zone typein)
                    (mapc #'clim3-application::hide-typeout
                          (clim3-application::shown-typeouts port))
                    (holds (null (clim3-ext:layers window)))
                    (holds (null (clim3-application::listed-panes port))))))))
    ;; The window has been closed, and events that were posted for that are still there.
    (loop while (clim3-framebuffer:call-posted-function port))
    (holds (null (clim3-application::listed-panes port)))
    (holds (null (clim3-presentation:panes (clim3-presentation:state-of-port port))))))

(defproperty typein.a-press-on-output-of-a-window-that-is-closed
    ((close-p (gen-boolean)))
    (:suite :clim3.properties.typein)
  (let ((window (clim3:window (edge-tile 10))))
    (call-with-damage-window
     window 200 100 1
     (lambda (entry)
       (clim3:with-typeout (stream :window window)
         (write-line "a line of text" stream))
       (clim3-framebuffer:update-entry entry)
       (let* ((port (clim3-framebuffer:port entry))
              (typeout (first (clim3-application::shown-typeouts port))))
         (multiple-value-bind (root hpos vpos)
             (clim3-ext:root-zone (clim3-application::output-viewport typeout))
           (declare (ignore root))
           (clim3-framebuffer:handle-pointer-position
            entry (+ (floor hpos) 3) (+ (floor vpos) 3)))
         (clim3-framebuffer::offer-pointer-event
          entry (clim3-framebuffer::make-pointer-event
                 entry 'clim3:button-press-event :button :button-1 :click-count 1))
         (holds (clim3-application::spent-p typeout))
         (when (classify close-p)
           (clim3:disconnect window port))
         (loop while (clim3-framebuffer:call-posted-function port))
         (holds (null (clim3-application::shown-typeouts port)))
         (holds (null (clim3-ext:layers window))))))))

(defproperty typein.an-overlay-knows-when-it-must-be-asked
    ((sides (list (gen-member :top :bottom :below :right) :max-length 3)))
    (:suite :clim3.properties.typein)
  (let ((overlay (make-instance 'clim3-gadgets::overlay)))
    (dolist (side sides)
      (clim3-ext:float-zone overlay (edge-tile 5) :side side :anchor '(0 0 5 5)))
    (holds (eq (classify (null (set-difference sides '(:top :bottom))))
               (not (null (clim3-ext:changes-noted-p overlay)))))))

;;; How much a key costs

(defproperty limits.a-key-in-a-typein-paints-the-typein
    ((line-count (gen-integer-in 5 40)) (typed (gen-member "a" "q")))
    (:suite :clim3.properties.limits)
  (call-typing-into-a-pane
   (lambda (entry pane field)
     (declare (ignore field))
     (let* ((port (clim3-framebuffer:port entry))
            (top (floor (nth-value 2 (clim3-ext:root-zone pane)))))
       (dotimes (i 2)
         (setf (port-damage port) '())
         (clim3-framebuffer:handle-text-input entry typed)
         (let ((work (work-of-an-update entry)))
           (holds (consp (port-damage port)))
           (loop for (nil vstart) in (port-damage port)
                 do (holds (>= vstart top)))
           ;; Neither the contents of the window nor the window itself.
           (holds (<= (getf work :layouts) 40) "~S" work)
           (holds (<= (getf work :nodes-built) 60) "~S" work)))))
   '("abbot" "abel")
   :above (clim3:vbox (mapcar #'clim3-gadgets:text (lines-of-text line-count)))))

;;; The window is laid out for each change at its bottom, but its contents only when they
;;; get another height.

(defvar *contents-layouts* 0)

(defclass counting-contents (clim3:wrap) ())

(defmethod clim3-ext:impose-child-layouts :before ((zone counting-contents))
  (incf *contents-layouts*))

(clim3-ext:declare-changes-noted '(counting-contents) :any-function-p t)

(defproperty limits.contents-are-laid-out-for-another-height
    ((heights (list (gen-integer-in 1 5) :min-length 2 :max-length 6)))
    (:suite :clim3.properties.limits)
  (let ((window (clim3:window (make-instance 'counting-contents :child (edge-tile 10))))
        (holder (clim3:wrap (edge-tile (first heights)))))
    (call-with-damage-window
     window 60 80 1
     (lambda (entry)
       (clim3-gadgets:show-edge-zone window holder :bottom 'clim3-gadgets:transient-zone)
       (clim3-framebuffer:update-entry entry)
       (loop for (old new) on heights
             until (null new)
             do (let ((*contents-layouts* 0))
                  (setf (clim3:child holder) (edge-tile new 3))
                  ;; The check lays out everything once more.
                  (let ((clim3-ext:*check-noted-changes-p* nil))
                    (clim3-framebuffer:update-entry entry))
                  (holds (= *contents-layouts* (if (classify (= old new)) 0 1)))
                  (clim3-framebuffer:update-entry entry)))))))

;;; Moving pixels below them

(defproperty moves.with-something-at-the-edges
    ((typein-p (gen-boolean)) (typeout-p (gen-boolean))
     (updates (list (tuple (gen-integer-in -12 12) (gen-member nil nil :typein :typeout :typeout-scrolled))
                    :min-length 1 :max-length 6))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.moves)
  (with-every-move ()
    (let* ((view (make-view-of-rows
                  (clim3:vbox (loop for i below 30
                                    collect (clim3:left (simple-row :text (mod i 6)))))))
           (window (clim3:window (scrolled-scroller view)))
           (typein nil))
      (call-with-damage-window
       window (ceiling (* scale 120)) (ceiling (* scale 100)) scale
       (lambda (entry)
         (let ((port (clim3-framebuffer:port entry))
               (shown (check-damage entry (copy-pixels entry))))
           (flet ((typeouts () (clim3-application::shown-typeouts port))
                  (toggle-typein ()
                    (if typein
                        (clim3-gadgets:hide-edge-zone (shiftf typein nil))
                        (setf typein (show-typein
                                      window (clim3:border 2 (edge-tile 12)))))))
             (flet ((toggle-typeout ()
                      (if (typeouts)
                          (mapc #'clim3-application::hide-typeout (typeouts))
                          (clim3:with-typeout (stream :window window)
                            (dotimes (i 9) (format stream "line ~D~%" i))))))
               (when typein-p (toggle-typein))
               (when typeout-p (toggle-typeout))
               (loop for (distance change) in (cons '(0 nil) updates)
                     do (clim3:scroll-by (scrolled-scroller view) 0 distance)
                        (ecase change
                          ((nil))
                          (:typein (toggle-typein))
                          (:typeout (toggle-typeout))
                          (:typeout-scrolled
                           (dolist (typeout (typeouts))
                             (clim3:scroll-by (clim3-application::output-viewport typeout)
                                              0 distance))))
                        (let ((work (clim3-port:call-counting-work
                                     (lambda () (setf shown (check-damage entry shown)))
                                     port)))
                          (classify (if (plusp (getf work :pixels-moved))
                                        :moved :painted))))))))))))
