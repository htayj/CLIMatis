(cl:in-package #:clim3-properties)

;;; How much work a change may cause. The limits do not depend on how much else
;;; there is in the window, and no clock is needed.

(defun call-counting-calls (name function)
  "Return the number of times that the function NAME is called by FUNCTION."
  (let ((count 0))
    (sb-ext:without-package-locks
      (sb-int:encapsulate name 'count-calls
                          (lambda (original &rest arguments)
                            (incf count)
                            (apply original arguments)))
      (unwind-protect (funcall function)
        (sb-int:unencapsulate name 'count-calls)))
    count))

(defproperty limits.a-key-looks-only-at-the-adjacent-character
    ((count (gen-integer-in 10 100000)) (direction (gen-member -1 1)))
    (:suite :clim3.properties.limits)
  (let* ((row (clim3:paragraph (make-string count :initial-element #\x)))
         (middle (floor count 2))
         (place (clim3-text::output-place row middle))
         (calls (call-counting-calls
                 'clim3-text::output-unit-kind-of
                 (lambda ()
                   (setf place (clim3-text::move-output-place row place direction))))))
    (holds (= (+ middle direction) (clim3-text::output-place-index place)))
    (holds (<= calls 1) "~D character classifications for one key" calls)))

(defproperty limits.motion-ignores-style-changes-but-not-newlines
    ((closed-p (gen-boolean)) (accent-count (gen-integer-in 1 5)))
    (:suite :clim3.properties.limits)
  (let* ((output (clim3:transcript :wrap t))
         (stream (clim3:make-text-output-stream output))
         (accent (make-string accent-count :initial-element (code-char #x301))))
    (write-string "ab" stream)
    (clim3:with-text-color (stream (clim3:make-color 1 0 0))
      (write-string accent stream))
    (let* ((row (clim3:find-zone output 0))
           (gap (clim3-text::output-place row 1))
           (end (clim3-text::move-output-place output gap 1)))
      (holds (= (+ 2 accent-count) (clim3-text::output-place-index end)))
      (holds (= 1 (clim3-text::output-place-index (clim3-text::move-output-place output end -1))))
      (write-string "xy" stream)
      (when closed-p (terpri stream))
      (let ((last (clim3-text::move-output-place output gap 1 t)))
        (holds (= (+ 4 accent-count) (clim3-text::output-place-index last)))
        (holds (not (clim3-text::output-place-after-p last)))
        (holds (eq closed-p (clim3-text::output-place-after-p
                             (clim3-text::move-output-place output last 1))))
        (holds (zerop (clim3-text::output-place-index
                       (clim3-text::move-output-place output (clim3-text::output-end output) -1 t))))))
    (let* ((row (clim3:paragraph (format nil "a~%~Ab" accent)))
           (gap (clim3-text::output-place row 2)))
      (holds (= 2 (clim3-text::output-place-index
                   (clim3-text::move-output-place row (clim3-text::output-place row 1) 1))))
      (holds (= 2 (clim3-text::output-place-index
                   (clim3-text::move-output-place row (clim3-text::move-output-place row gap 1) -1)))))))

(defproperty limits.motion-uses-the-characters-of-a-flowing-value
    ((text (gen-member "x" "abc" "אב")) (kind (gen-member :plain :flowing :zone)))
    (:suite :clim3.properties.limits)
  (let* ((row (clim3:paragraph "a"))
         (stream (clim3:make-text-output-stream row))
         (child (unless (eq kind :plain)
                  (clim3:with-output-as-presentation (stream text :wrap t)
                    (clim3:with-text-color (stream (clim3:make-color 1 0 0))
                      (write-string text stream))))))
    (when (eq kind :plain) (write-string text stream))
    (when (eq kind :zone) (clim3:with-output-as-zone (stream (clim3:brick 2 2))))
    (write-string "b" stream)
    (labels ((move (i direction word-p)
               (clim3-text::output-place-index
                (clim3-text::move-output-place row (clim3-text::output-place row i)
                                               direction word-p)))
             (moves ()
               (loop for i from 0 to (clim3-text::row-end-index row)
                     collect (list (move i 1 nil) (move i -1 nil) (move i 1 t) (move i -1 t))))
             (check ()
               (let ((actual (moves)))
                 ;; Force the original OUTPUT-UNITS walk at the very same gaps.
                 (let ((saved (clim3-text::cached-motion-text row)))
                   (unwind-protect
                        (progn
                          (setf (clim3-text::cached-motion-text row) :mixed)
                          (holds (equal actual (moves))))
                     (setf (clim3-text::cached-motion-text row) saved))))))
      (check)
      (cond ((eq kind :zone) (holds (null (clim3-text::motion-text row))))
            (t (holds (equal (concatenate 'string "a" text "b") (clim3-text::motion-text row)))
               (holds (= (+ 2 (length text)) (move 0 1 t)))))
      (when (eq kind :flowing)
        ;; Change the child and discard the arrangement, not the parent's items.
        (clim3-text::append-chars child " z" 0 2 clim3:*default-text-style* clim3:+black+)
        (clim3-text::invalidate-row row)
        (holds (= (1+ (length text)) (move 0 1 t)))
        (check)))))

(defproperty limits.a-reordering-only-detaches-the-children-that-left
    ((kind (gen-member :paragraph :table)) (count (gen-integer-in 2 50)))
    (:suite :clim3.properties.limits)
  (let ((holder (clim3:wrap)))
    (labels ((make-child (key) (clim3:keyed key (clim3:sponge)))
             (build (keys)
               (ecase kind
                 (:paragraph (clim3:paragraph (cons "text" (mapcar #'make-child keys))))
                 (:table (clim3:table (loop repeat count collect (list (clim3:brick 4 4)))
                                      :row-zone (lambda (i)
                                                  (declare (ignore i))
                                                  (make-child (pop keys)))))))
             (children (zone)
               (ecase kind
                 (:paragraph (clim3:children zone))
                 (:table (clim3-layout::existing-row-zones zone)))))
      (let* ((zone (clim3:update holder (build (loop for i below count collect i))))
             (old (children zone))
             (new (clim3:update holder (build (loop for i downfrom count to 1 collect i))))
             (now (children new)))
        (holds (eq zone new))
        (holds (null (clim3-ext:parent (first old))))
        (holds (= count (clim3:key (first now))))
        (holds (equal (reverse (rest old)) (rest now)))
        (dolist (child now) (holds (eq zone (clim3-ext:parent child))))))))

(defproperty limits.one-search-finds-a-whole-run-of-expressions
    ((count (gen-integer-in 2 200)) (backward-p (gen-boolean)))
    (:suite :clim3.properties.limits)
  (let* ((text (format nil "~{~A~^ ~}" (make-list count :initial-element "x")))
         (buffer (clim3-edit:make-buffer text)))
    (put-point buffer (if backward-p (length text) 0))
    (let ((searches (call-counting-calls
                     'clim3-edit::expression-around
                     (lambda ()
                       (clim3-edit:forward-expression buffer (if backward-p (- count) count))))))
      (holds (= (if backward-p 0 (length text)) (point-index buffer)))
      (holds (<= searches 1) "~D searches for ~D siblings" searches count))))

(defproperty limits.changing-case-replaces-a-region-once
    ((count (gen-integer-in 2 128)) (lines-p (gen-boolean)))
    (:suite :clim3.properties.limits)
  (let* ((text (if lines-p
                   (format nil "~{~A~^~%~}" (make-list count :initial-element "a"))
                   (make-string count :initial-element #\a)))
         (buffer (clim3-edit:make-buffer text)))
    (put-point buffer 0)
    (let ((changes (call-counting-calls
                    'clim3-edit::note-modification
                    (lambda () (clim3-edit:upcase-word buffer (if lines-p count 1))))))
      (holds (<= changes 2) "~D modifications for one case command" changes))
    (holds (string= (string-upcase text) (clim3-edit:buffer-string buffer)))
    (holds (= (length text) (point-index buffer)))
    (clim3-edit:undo buffer)
    (holds (string= text (clim3-edit:buffer-string buffer)))
    (holds (zerop (point-index buffer)))
    (clim3-edit:redo buffer)
    (holds (string= (string-upcase text) (clim3-edit:buffer-string buffer)))))

(defun work-of-an-update (entry)
  (clim3-port:call-counting-work
   (lambda () (clim3-framebuffer:update-entry entry))
   (clim3-framebuffer:port entry)))

(defproperty limits.a-caret-paints-its-line
    ((line-count (gen-integer-in 10 90)) (line (gen-natural))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.limits)
  (let* ((text (format nil "~{~A~^~%~}"
                       (loop for i below line-count
                             collect (format nil "Line ~D of the page" i))))
         (caret (clim3:brick 2 6))
         (paragraph (clim3:paragraph text))
         (root (clim3:wrap (clim3:pile* (clim3:bboard* caret) paragraph))))
    (setf (clim3:depth (clim3-ext:parent caret)) -1)
    (call-with-damage-window
     root (* scale 200) (* scale 20 line-count) scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((extents '()))
         (clim3-text::map-over-lines (lambda (top bottom) (push (list top bottom) extents))
                                     paragraph)
         (destructuring-bind (top bottom) (nth (mod line line-count) extents)
           (setf (clim3:hpos caret) 20
                 (clim3:vpos caret) (floor (+ top bottom -6) 2))))
       (dotimes (i 3)
         (setf (clim3:children caret) (if (evenp i) (clim3:opaque clim3:+black+) nil))
         (let* ((work '())
                (calls (call-counting-calls
                        'clim3-fonts:text-width
                        (lambda () (setf work (work-of-an-update entry))))))
           (holds (zerop calls))
           ;; The caret hides all of the damage.
           (if (evenp i)
               (holds (zerop (getf work :texts-painted)) "~S" work)
               (holds (<= 1 (getf work :texts-painted) 2) "~S" work))))))))

;;; One change in a window with many zones

(defun crowd (count)
  "COUNT small zones, each with a color inside."
  (loop for i below count
        collect (clim3:border 1 (clim3:wrap (clim3:brick 6 4 (color-tile i 6 4))))))

(defparameter *crowd-places*
  (list (list :vbox #'clim3:vbox)
        (list :flow (lambda (zones) (clim3:flow zones :hspacing 1 :vspacing 1)))
        (list :vtree (lambda (zones)
                       (let ((tree (clim3:vtree)))
                         (loop for zone in zones
                               for i from 0
                               do (clim3:insert-zone tree zone i))
                         tree)))))

(defun work-of-one-change (place count index change)
  "What the update after one change does, and what the next one does."
  (let* ((zones (crowd count))
         (holder (clim3:child (elt zones (mod index count))))
         (results '()))
    (call-with-damage-window
     (clim3:wrap (funcall (second (assoc place *crowd-places*)) zones)) 900 (* 10 count) 1
     (lambda (entry)
       (dotimes (i 3)
         (clim3-framebuffer:update-entry entry))
       (ecase change
         (:child (setf (clim3:child holder) (clim3:brick 6 4 (color-tile 5 6 4))))
         (:look (clim3-ext:note-changed holder)))
       (push (work-of-an-update entry) results)
       (push (work-of-an-update entry) results)))
    (nreverse results)))

(defproperty limits.one-change-costs-the-same-among-many
    ((place (apply #'gen-member (mapcar #'first *crowd-places*)))
     (index (gen-natural))
     (change (gen-member :child :look)))
    (:suite :clim3.properties.limits :cost :heavy)
  (destructuring-bind ((few few-after) (many many-after))
      (loop for count in '(20 400)
            collect (work-of-one-change place count index change))
    (loop for name in '(:nodes-built :nodes-compared :layouts)
          do (holds (<= (getf many name) (+ 12 (getf few name)))
                    "~S ~S ~S" name few many))
    ;; The next update asks nobody whom it knows.
    (loop for after in (list few-after many-after)
          for work in (list few many)
          do (holds (<= (getf after :zones-examined) (getf work :nodes-built))
                    "~S ~S" work after)
             (holds (zerop (getf after :layouts)) "~S" after))))

;;; One change in a long list, of which twenty rows are in view

(defun long-list (count)
  "Return a scroller in the middle of a list of COUNT rows, the list, and the row at the
top of the view."
  (let ((tree (clim3:vtree))
        (top (floor count 2))
        (first-row nil))
    (dotimes (i count)
      (let ((row (color-tile i 40 10)))
        (when (= i top)
          (setf first-row row))
        (clim3:insert-zone tree row i)))
    (let ((scroller (clim3:vscroll tree)))
      (values scroller tree first-row top))))

(defparameter *list-changes*
  (list (list :row-in-view
              (lambda (scroller tree row top)
                (declare (ignore scroller tree top))
                (setf (clim3:children row) (clim3:opaque clim3:+black+))))
        (list :row-out-of-view
              (lambda (scroller tree row top)
                (declare (ignore scroller row top))
                (setf (clim3:children (clim3:find-zone tree 0))
                      (clim3:opaque clim3:+black+))))
        (list :scroll
              (lambda (scroller tree row top)
                (declare (ignore tree row))
                (clim3:scroll-to scroller 0 (* 10 (1+ top)))))
        (list :append
              (lambda (scroller tree row top)
                (declare (ignore scroller row top))
                (clim3:insert-zone tree (color-tile 1 40 10) (clim3:zone-count tree))))
        (list :insert-in-view
              (lambda (scroller tree row top)
                (declare (ignore scroller row))
                (clim3:insert-zone tree (color-tile 1 40 10) (+ top 3))))
        (list :delete-in-view
              (lambda (scroller tree row top)
                (declare (ignore scroller row))
                (clim3:delete-zone tree (+ top 3))))))

(defun work-in-a-long-list (count change)
  (multiple-value-bind (scroller tree row top) (long-list count)
    (let ((work '()))
      (call-with-damage-window
       (clim3:wrap (clim3:brick 40 200 scroller)) 40 200 1
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (clim3:scroll-to scroller 0 (* 10 top))
         (dotimes (i 2)
           (clim3-framebuffer:update-entry entry))
         (funcall (second (assoc change *list-changes*)) scroller tree row top)
         (setf work (work-of-an-update entry))))
      work)))

;;; The tree has a few more levels when there are more rows, and each has a node.
(defproperty limits.one-change-costs-the-same-in-a-long-list
    ((change (apply #'gen-member (mapcar #'first *list-changes*))))
    (:suite :clim3.properties.limits :cost :heavy)
  (let ((few (work-in-a-long-list 100 change))
        (many (work-in-a-long-list 10000 change)))
    (loop for name in '(:nodes-built :nodes-compared :zones-examined :zones-painted)
          do (holds (<= (getf many name) (+ 30 (getf few name)))
                    "~S ~S ~S" name few many))))

;;; What a stream writes to a long transcript

(defun write-report-line (stream number)
  (clim3:with-margins (stream :left 8 :right 4)
    (clim3:present number :stream stream)
    (clim3:tab-to stream 60)
    (clim3:with-output-as-presentation (stream (1+ number))
      (format stream "row ~D" number))
    (terpri stream)))

(defun work-in-a-long-transcript (count change)
  (let* ((clim3-ext:*input-context* (nested-contexts 'integer))
         (clim3-ext:*command-table* nil)
         (transcript (clim3:transcript))
         (stream (clim3:make-text-output-stream transcript))
         (scroller (clim3:vscroll transcript))
         (work '()))
    (dotimes (i count)
      (write-report-line stream i))
    (call-with-damage-window
     (clim3:wrap (clim3:brick 150 200 scroller)) 150 200 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((height (clim3:height (clim3:find-zone transcript 0))))
         (clim3:scroll-to scroller 0 (* height (floor count 2)))
         (dotimes (i 2)
           (clim3-framebuffer:update-entry entry))
         (ecase change
           (:append (write-report-line stream count))
           (:highlight (clim3-framebuffer:handle-pointer-position entry 10 10))
           (:scroll (clim3:scroll-to scroller 0 (* height (1+ (floor count 2))))))
         (setf work (work-of-an-update entry)))))
    work))

(defproperty limits.one-line-costs-the-same-in-a-long-transcript
    ((change (gen-member :append :highlight :scroll)))
    (:suite :clim3.properties.limits :cost :heavy)
  (let ((few (work-in-a-long-transcript 100 change))
        (many (work-in-a-long-transcript 5000 change)))
    (when (eq change :highlight)
      (holds (plusp (getf many :zones-painted))))
    (loop for name in '(:nodes-built :nodes-compared :zones-examined :zones-painted :layouts)
          do (holds (<= (getf many name) (+ 30 (getf few name)))
                    "~S ~S ~S" name few many))))

;;; Nothing is painted twice in ordinary windows

(defun areas-painted-again (entry)
  (clim3-port:counters-areas-painted-again
   (clim3-port:work-counters (clim3-framebuffer:port entry))))

(defun ordinary-text (string)
  (clim3-text:text string (clim3:text-style :free :sans :roman 12) clim3:+black+))

(defun ordinary-rows (count)
  (loop for i below count
        collect (clim3:left (ordinary-text (format nil "Row ~D" i)))))

(defun ordinary-case (name)
  "Return a zone, and a function that is called with a window and a number."
  (flet ((pointer (entry i)
           (clim3-framebuffer:handle-pointer-position entry (mod (* 37 i) 190)
                                                      (mod (* 23 i) 140)))
         (scroller (rows)
           (let ((scroll (clim3:vscroll rows)))
             (values (clim3:hbox* scroll (clim3-gadgets:vscrollbar scroll)) scroll))))
    (ecase name
      (:cell (let ((cells (crowd 60)))
               (values (clim3:flow cells)
                       (lambda (entry i)
                         (declare (ignore entry))
                         (setf (clim3:child (clim3:child (elt cells (mod i 60))))
                               (clim3:brick 6 4 (color-tile (1+ i) 6 4)))))))
      (:scroll (multiple-value-bind (zone scroll) (scroller (clim3:vbox (ordinary-rows 200)))
                 (values zone
                         (lambda (entry i)
                           (when (oddp i) (pointer entry i))
                           (clim3:scroll-by-units scroll :vertical :line
                                                  (if (< (mod i 20) 12) 1 -1))))))
      (:chat (let ((rows (clim3:vbox (ordinary-rows 30))))
               (multiple-value-bind (zone scroll) (scroller rows)
                 (values zone
                         (lambda (entry i)
                           (declare (ignore entry i))
                           (setf (clim3:children rows)
                                 (append (clim3:children rows) (ordinary-rows 1)))
                           (clim3:scroll-to scroll 0 100000))))))
      (:typing (let ((field (clim3-gadgets:text-field)))
                 (values (clim3:vbox* field (clim3-gadgets:text-field))
                         (lambda (entry i)
                           (when (zerop i)
                             (clim3-framebuffer:handle-pointer-position entry 5 5)
                             (clim3-framebuffer:handle-button-press entry 1 0)
                             (clim3-framebuffer:handle-button-release entry 1 0))
                           (type-keystroke entry (list (code-char (+ 97 (mod i 26)))))))))
      (:slider (let ((slider (clim3-gadgets:slider :min 0 :max 100 :value 0)))
                 (values (clim3-gadgets:labelled slider "A label" :side :left)
                         (lambda (entry i)
                           (when (zerop i)
                             (clim3-framebuffer:handle-pointer-position entry 80 8)
                             (clim3-framebuffer:handle-button-press entry 1 0))
                           (clim3-framebuffer:handle-pointer-position
                            entry (+ 60 (mod (* 7 i) 80)) 8)))))
      (:buttons (values (clim3:flow (loop repeat 30
                                          collect (clim3-gadgets:button (ordinary-text "Button")
                                                                        (constantly nil))))
                        #'pointer)))))

(defproperty limits.ordinary-windows-paint-nothing-again
    ((name (gen-member :cell :scroll :chat :typing :slider :buttons))
     (believed-p (gen-boolean)) (count (gen-integer-in 1 40)))
    (:suite :clim3.properties.limits)
  "A mark between the layout and the end of the painting makes an area be painted twice."
  (let ((clim3-framebuffer::*marks-believed-p* believed-p))
    (with-test-fonts ()
      (multiple-value-bind (zone change) (ordinary-case name)
        (call-with-damage-window
         (clim3:wrap zone) 200 150 1
         (lambda (entry)
           (clim3-framebuffer:update-entry entry)
           (let ((frame (copy-pixels entry))
                 (different-p nil))
             (dotimes (i count)
               (funcall change entry i)
               (clim3-framebuffer:update-entry entry)
               (unless (equalp frame (copy-pixels entry))
                 (setf different-p t)))
             ;; The case is about something that can be seen.
             (holds (or (< count 20) different-p)))
           (holds (zerop (areas-painted-again entry)))))))))

;;; Each search for the zones below the pointer looks at every child of a zone that it goes
;;; through. The update has to search again, because its layout can have moved the zones.

(defproperty limits.a-motion-searches-once-before-the-update-and-once-in-it
    ((count (gen-integer-in 1 60)) (index (gen-natural)) (visits-p (gen-boolean))
     (steps (gen-integer-in 1 4)))
    (:suite :clim3.properties.limits)
  (let ((tiles (loop for i below count
                     collect (if visits-p
                                 (make-instance 'stacked-zone
                                                :color (aref *zone-colors* (mod i 6)))
                                 (clim3:opaque (aref *zone-colors* (mod i 6))))))
        (top (* 6 (mod index count))))
    (call-with-marks-window
     (clim3:wrap (clim3:vbox (loop for tile in tiles collect (clim3:brick 40 6 tile))))
     (lambda (entry)
       (flet ((searches (function)
                (call-counting-calls 'clim3-ext:map-over-zones-at-position function)))
         (clim3-framebuffer:handle-pointer-position entry 3 (+ top 2))
         (clim3-framebuffer:update-entry entry)
         (loop for i from 1 to steps
               do (holds (= 1 (searches
                               (lambda ()
                                 (clim3-framebuffer:handle-pointer-position
                                  entry (+ 3 i) (+ top 2))))))
                  (holds (= 1 (searches
                               (lambda () (clim3-framebuffer:update-entry entry))))))))
     :width 50 :height (* 6 count))))

(defproperty limits.a-motion-only-looks-at-the-motion-zones-of-its-window
    ((count (gen-integer-in 2 40)) (other-count (gen-integer-in 0 40)))
    (:suite :clim3.properties.limits)
  "Unless something was attached meanwhile. Each zone looks for its window, and once more for
the position that the handler gets. A new zone does not look at the others."
  (let* ((port (make-instance 'test-port))
         (called 0)
         (boxes (list (clim3:vbox '()) (clim3:vbox '())))
         (roots (mapcar #'clim3:wrap boxes)))
    (flet ((zones (count)
             (loop repeat count
                   collect (clim3:motion (lambda (zone hpos vpos)
                                           (declare (ignore zone hpos vpos))
                                           (incf called))))))
      (loop for box in boxes
            for root in roots
            for its-count in (list count other-count)
            do (clim3:connect root port)
               (setf (clim3:children box) (zones its-count)))
      (let ((entry (clim3-framebuffer:find-zone-entry port (first roots))))
        (flet ((searches (hpos)
                 (call-counting-calls
                  'clim3-ext:root-zone
                  (lambda () (clim3-framebuffer:handle-pointer-position entry hpos 1)))))
          (holds (<= (searches 1) (+ (* 3 count) other-count 10)))
          (holds (<= (searches 2) (+ (* 2 count) 10))))
        (holds (= called (* 2 count)))
        (holds (<= (call-counting-calls
                    'clim3-framebuffer::listed-zone
                    (lambda ()
                      (setf (clim3:children (first boxes))
                            (append (zones count)
                                    (coerce (clim3:children (first boxes)) 'list)))))
                   (* 3 (+ count other-count 16))))))
    (dolist (root roots)
      (clim3:disconnect root port))))

;;; Presenting a sequence of CLIM3's own atomic standard types asks SECRET-TYPE
;;; at most once for the element type, while subclasses and compound types still
;;; inspect every element.

(clim3:define-presentation-type limit-flagged-integer (clim3:integer-type) ())

(defvar *limit-flagged-secret* nil)

(defmethod clim3-presentation:secret-type ((type limit-flagged-integer) object)
  (when (eql object *limit-flagged-secret*)
    type))

(clim3:define-presentation-type limit-toggle-secret (clim3:integer-type) ())

(defvar *limit-toggle-secret-p* nil)

(defmethod clim3:history-key ((type limit-toggle-secret))
  (if *limit-toggle-secret-p* nil 'limit-toggle-secret))

(defproperty limits.presenting-a-sequence-does-not-ask-every-element
    ((count (gen-integer-in 10 2000))
     (kind (gen-member :integer :vector :real :string :character :symbol :boolean :pathname)))
    (:suite :clim3.properties.limits)
  (multiple-value-bind (type object)
      (ecase kind
        (:integer
         (values '(sequence :element integer)
                 (loop for i below count collect i)))
        (:vector
         (values '(sequence :element integer)
                 (coerce (loop for i below count collect i) 'vector)))
        (:real
         (values '(sequence :element real)
                 (loop for i below count collect (/ i 2))))
        (:string
         (values '(sequence :element string)
                 (make-list count :initial-element "x")))
        (:character
         (values '(sequence :element character)
                 (make-list count :initial-element #\a)))
        (:symbol
         (values '(sequence :element symbol)
                 (make-list count :initial-element 'ok)))
        (:boolean
         (values '(sequence :element boolean)
                 (loop for i below count collect (evenp i))))
        (:pathname
         (values '(sequence :element pathname)
                 (make-list count :initial-element #p"a"))))
    (let* ((type (clim3:ptype type))
           (transcript (clim3:transcript :limit 2))
           (stream (clim3:make-text-output-stream transcript))
           (secret-calls 0)
           (history-calls 0)
           (proper-calls 0))
      (setf secret-calls
            (call-counting-calls
             'clim3-presentation:secret-type
             (lambda ()
               (setf history-calls
                     (call-counting-calls
                      'clim3:history-key
                      (lambda ()
                        (setf proper-calls
                              (call-counting-calls
                               'clim3-presentation::proper-list-p
                               (lambda ()
                                 (clim3:present object :type type :view nil :stream stream)
                                 (terpri stream))))))))))
      (holds (<= secret-calls 2) "~D calls to SECRET-TYPE for ~D elements (~S)"
             secret-calls count kind)
      (holds (<= history-calls 2) "~D calls to HISTORY-KEY for ~D elements (~S)"
             history-calls count kind)
      (holds (<= proper-calls (if (eq kind :vector) 0 1))
             "~D calls to PROPER-LIST-P for ~D elements (~S)"
             proper-calls count kind)
      (holds (null (clim3-presentation:secret-type type object)))
      (let ((presentations (zones-in 'clim3:presentation transcript)))
        (holds (= 1 (length presentations)))
        (holds (eq object (clim3:gem (first presentations))))))))

(defproperty limits.a-sequence-still-finds-a-late-secret
    ((kind (gen-member :subclass-secret-type :subclass-history-key
                       :nested-secret :secret-list :or-secret :command
                       :empty-and-improper))
     (count (gen-integer-in 2 40)))
    (:suite :clim3.properties.limits)
  (let ((last (1- count))
        (numbers (loop for i below count collect i)))
    (ecase kind
      (:subclass-secret-type
       (let ((elem-type (clim3:ptype 'limit-flagged-integer))
             (seq-type (clim3:ptype '(sequence :element limit-flagged-integer)))
             (*limit-flagged-secret* last))
         (holds (eq elem-type (clim3-presentation:secret-type seq-type numbers)))
         (holds (equal "***" (clim3-presentation:display-text seq-type numbers nil)))
         (holds (null (clim3-presentation:secret-type seq-type (butlast numbers))))))
      (:subclass-history-key
       (let ((elem-type (clim3:ptype 'limit-toggle-secret))
             (seq-type (clim3:ptype '(sequence :element limit-toggle-secret))))
         (let ((*limit-toggle-secret-p* nil))
           (holds (null (clim3-presentation:secret-type seq-type numbers)))
           (holds (= (1+ count)
                     (call-counting-calls
                      'clim3-presentation:secret-type
                      (lambda () (clim3-presentation:secret-type seq-type numbers))))))
         (let ((*limit-toggle-secret-p* t))
           (holds (eq elem-type (clim3-presentation:secret-type seq-type numbers)))
           (holds (equal "***" (clim3-presentation:display-text seq-type numbers nil)))
           (holds (null (clim3-presentation:secret-type seq-type '())))
           (holds (null (clim3-presentation:secret-type seq-type (cons 1 2)))))))
      (:nested-secret
       (let ((secret-seq (clim3:ptype '(sequence :element (sequence :element typed-secret))))
             (nested (append (make-list last :initial-element '()) (list '("Canary"))))
             (int-seq (clim3:ptype '(sequence :element (sequence :element integer))))
             (nested-ints (make-list count :initial-element (list 1 2))))
         (holds (eq (clim3:ptype 'typed-secret)
                    (clim3-presentation:secret-type secret-seq nested)))
         (holds (equal "***" (clim3-presentation:display-text secret-seq nested nil)))
         (holds (null (clim3-presentation:secret-type int-seq nested-ints)))))
      (:secret-list
       (let* ((seq-type (clim3:ptype '(sequence :element typed-secret)))
              (secrets (make-list count :initial-element "Canary"))
              (transcript (clim3:transcript :limit 2))
              (stream (clim3:make-text-output-stream transcript)))
         (holds (eq (clim3:ptype 'typed-secret)
                    (clim3-presentation:secret-type seq-type secrets)))
         (holds (equal "***" (clim3-presentation:display-text seq-type secrets nil)))
         (clim3:present secrets :type seq-type :view nil :stream stream)
         (terpri stream)
         (holds (null (zones-in 'clim3:presentation transcript)))
         (holds (equal '(("***")) (shown-answers transcript)))))
      (:or-secret
       (let ((seq-type (clim3:ptype '(sequence :element (or :types (integer typed-secret)))))
             (items (append (butlast numbers) (list "Canary"))))
         (holds (null (clim3-presentation:secret-type seq-type numbers)))
         (holds (eq (clim3:ptype 'typed-secret)
                    (clim3-presentation:secret-type seq-type items)))))
      (:command
       (let ((seq-type (clim3:ptype '(sequence :element clim3:command)))
             (actions (append (make-list last :initial-element '(typed-none))
                              (list (list 'typed-login (first *typed-persons*) "Canary")))))
         (holds (null (clim3-presentation:secret-type seq-type (butlast actions))))
         (holds (eq (clim3:ptype 'typed-secret)
                    (clim3-presentation:secret-type seq-type actions)))))
      (:empty-and-improper
       (let ((int-seq (clim3:ptype '(sequence :element integer)))
             (secret-seq (clim3:ptype '(sequence :element typed-secret)))
             (circular-ints (list 1))
             (circular-secrets (list "Canary")))
         (setf (cdr circular-ints) circular-ints
               (cdr circular-secrets) circular-secrets)
         (holds (null (clim3-presentation:secret-type int-seq '())))
         (holds (null (clim3-presentation:secret-type int-seq #())))
         (holds (= 1 (call-counting-calls
                      'clim3-presentation:secret-type
                      (lambda () (clim3-presentation:secret-type int-seq '())))))
         (holds (= 1 (call-counting-calls
                      'clim3-presentation:secret-type
                      (lambda () (clim3-presentation:secret-type int-seq #())))))
         (holds (null (clim3-presentation:secret-type int-seq (cons 1 2))))
         (holds (null (clim3-presentation:secret-type int-seq circular-ints)))
         (holds (null (clim3-presentation:secret-type secret-seq '())))
         (holds (null (clim3-presentation:secret-type secret-seq #())))
         (holds (null (clim3-presentation:secret-type secret-seq (cons "Canary" 1))))
         (holds (null (clim3-presentation:secret-type secret-seq circular-secrets))))))))
