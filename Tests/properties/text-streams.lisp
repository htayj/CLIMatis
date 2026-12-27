;;;; Where the zones of a transcript are, and what they look like. What the lines
;;;; contain is tested in the module TRANSCRIPT.

(cl:in-package #:clim3-properties)

(defun written-pixels (width height scale wrap-p write)
  "The pixels of a transcript as wide as a window, after WRITE has been called with a
stream."
  (let* ((transcript (clim3:transcript :style (aref *text-styles* 0) :wrap wrap-p))
         (stream (clim3:make-text-output-stream transcript)))
    (funcall write stream)
    (call-with-damage-window
     (clim3:vscroll transcript) (* scale width) (* scale height) scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (copy-pixels entry)))))

(defun part-of-pixels (pixels left right)
  "The columns of PIXELS from LEFT to RIGHT."
  (let ((part (make-array (list (array-dimension pixels 0) (- right left)))))
    (dotimes (row (array-dimension part 0) part)
      (dotimes (column (- right left))
        (setf (aref part row column) (aref pixels row (+ left column)))))))

(defun blank-pixels-p (pixels)
  (or (zerop (array-total-size pixels))
      (let ((color (row-major-aref (white-pixels 1 1) 0)))
        (dotimes (i (array-total-size pixels) t)
          (unless (= color (row-major-aref pixels i))
            (return nil))))))

(defproperty text-streams.margins-move-the-output
    ((operations (list (gen-output-operation 0) :max-length 8))
     (left (gen-integer-in 0 30)) (right (gen-integer-in 0 30))
     (width (gen-integer-in 60 200)) (wrap-p (gen-boolean))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.text-streams :cost :heavy)
  "It is as if the window were narrower, and what is in the margins stays blank."
  (let* ((left (* 2 left))
         (right (* 2 right))
         (width (* 2 width))
         (height 160)
         (entire-width (+ left width right)))
    (flet ((write-all (stream)
             (dolist (operation operations)
               (run-output-operation stream operation))))
      (let ((pixels (written-pixels entire-width height scale wrap-p
                                    (lambda (stream)
                                      (clim3:with-margins (stream :left left :right right)
                                        (write-all stream)))))
            (plain (written-pixels width height scale wrap-p #'write-all)))
        (holds (null (first-difference
                      (part-of-pixels pixels (* scale left) (* scale (+ left width)))
                      (part-of-pixels plain 0 (* scale width)))))
        (holds (blank-pixels-p (part-of-pixels pixels 0 (* scale left))))
        (when wrap-p
          (holds (blank-pixels-p (part-of-pixels pixels (* scale (+ left width))
                                                 (* scale entire-width)))))))))

(defproperty text-streams.margins-are-part-of-the-natural-size
    ((text (gen-text)) (left (gen-integer-in 0 50)) (right (gen-integer-in 0 50))
     (wrap-p (gen-boolean)) (block-p (gen-boolean)))
    (:suite :clim3.properties.text-streams)
  (flet ((natural-size (left right)
           (let* ((transcript (clim3:transcript :wrap wrap-p))
                  (stream (clim3:make-text-output-stream transcript)))
             (clim3:with-margins (stream :left left :right right)
               (if block-p
                   (clim3:with-output-as-zone (stream (clim3:paragraph text) :block t))
                   (write-string text stream)))
             (call-with-damage-window
              (clim3:bboard* transcript) 500 100 1
              (lambda (entry)
                (clim3-framebuffer:update-entry entry)
                (list (clim3:width transcript) (clim3:height transcript)))))))
    (destructuring-bind (width height) (natural-size 0 0)
      (holds (equal (list (if (and (string= text "") (not block-p))
                              0
                              (+ width left right))
                          height)
                    (natural-size left right))))))

(defproperty text-streams.filled-output-is-like-that-of-a-narrower-window
    ((operations (list (gen-output-operation 0) :max-length 12))
     (fill-width (gen-integer-in 30 150)) (width (gen-integer-in 30 150))
     (wrap-p (gen-boolean)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.text-streams :cost :heavy)
  (let* ((operations (remove :block operations :key #'first))
         (fill-width (* 2 fill-width))
         (width (* 2 width))
         (shown-width (min fill-width width))
         (height 160))
    (flet ((write-all (stream)
             (dolist (operation operations)
               (run-output-operation stream operation))))
      (let ((least-width (let ((transcript (clim3:transcript
                                            :style (aref *text-styles* 0) :wrap t)))
                           (write-all (clim3:make-text-output-stream transcript))
                           (call-with-damage-window
                            (clim3:bboard* transcript) 500 100 1
                            (lambda (entry)
                              (clim3-framebuffer:update-entry entry)
                              (clim3-sprawl:min-size (clim3:hsprawl transcript)))))))
        (classify (if (<= least-width shown-width) :fits :too-narrow))
        ;; A word that is too wide is not broken when only the output is narrow.
        (when (<= least-width shown-width)
          (let ((pixels (written-pixels width height scale wrap-p
                                        (lambda (stream)
                                          (clim3:with-filled-output
                                              (stream :width fill-width)
                                            (write-all stream)))))
                (plain (written-pixels shown-width height scale t #'write-all)))
            (holds (null (first-difference
                          (part-of-pixels pixels 0 (* scale shown-width))
                          plain)))
            (holds (blank-pixels-p (part-of-pixels pixels (* scale shown-width)
                                                   (* scale width))))))))))

(defproperty text-streams.a-stop-is-a-place-on-the-line
    ((columns (list (tuple (gen-text) (gen-integer-in 0 200)) :min-length 1 :max-length 4))
     (style (gen-text-style)) (left (gen-integer-in 0 30))
     (kind (gen-member :line :wrapped :filled)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.text-streams)
  "Each text is followed by a stop and a zone, which shows where the stop is."
  (let* ((transcript (clim3:transcript :style (aref *text-styles* style)
                                       :wrap (eq kind :wrapped)))
         (stream (clim3:make-text-output-stream transcript))
         (markers (loop for nil in columns collect (clim3:brick 2 5))))
    (flet ((write-columns ()
             (loop for (text stop) in columns
                   for marker in markers
                   do (write-string text stream)
                      (clim3:tab-to stream stop)
                      (clim3:with-output-as-zone (stream marker)))))
      (clim3:with-margins (stream :left left)
        (if (eq kind :filled)
            (clim3:with-filled-output (stream :width 2000)
              (write-columns))
            (write-columns))))
    (call-with-damage-window
     (clim3:vscroll transcript) (* 2000 scale) (* 60 scale) scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let* ((style (aref *text-styles* style))
              (clim3-ext:*scale* scale)
              (port (clim3-framebuffer:port entry))
              ;; Zones are at integer positions, so each can be a unit late.
              (tolerance (if (= scale 1) 0 (1+ (length columns))))
              (font (clim3-ext:text-style-font port style))
              ;; In pixels, and rounded down.
              (ink-end (floor (* scale left)))
              (end left))
         (loop for (text stop) in columns
               for marker in markers
               for first-p = t then nil
               do (incf end (clim3:text-width port style text))
                  (incf ink-end (clim3-fonts::text-width font text))
                  (when first-p
                    (incf end (- (min 0 (clim3:text-ink-extents port style text))))
                    (incf ink-end (- (min 0 (clim3-fonts::text-ink-extents font text)))))
                  (let ((place (max end (+ left stop))))
                    (holds (<= (+ left stop) (clim3:hpos marker) (+ place tolerance)))
                    (holds (<= ink-end (* scale (clim3:hpos marker))))
                    (when (>= (+ left stop) (+ end tolerance))
                      (holds (= (+ left stop) (clim3:hpos marker)))))
                  (setf end (+ 2 (clim3:hpos marker))
                        ink-end (* scale end))))))))

(defproperty text-streams.a-stop-behind-a-break-is-a-space
    ((word-count (gen-integer-in 2 12)) (stop (gen-integer-in 0 300))
     (width (gen-integer-in 60 200)))
    (:suite :clim3.properties.text-streams)
  "No word is lost or outside the paragraph, wherever the stops are."
  (let* ((transcript (clim3:transcript :wrap t))
         (stream (clim3:make-text-output-stream transcript))
         (zones (loop repeat word-count collect (clim3:brick 20 8))))
    (loop for zone in zones
          for i from 1
          do (clim3:with-output-as-zone (stream zone))
             (clim3:tab-to stream (* i stop)))
    (call-with-damage-window
     (clim3:vscroll transcript) width 300 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (loop for zone in zones
             for previous = nil then right
             for row = nil then vpos
             for vpos = (clim3:vpos zone)
             for right = (+ 20 (clim3:hpos zone))
             do (holds (<= right width))
                (if (eql row vpos)
                    (holds (<= previous (clim3:hpos zone)))
                    (holds (= 0 (clim3:hpos zone)))))))))

(defproperty text-streams.a-margin-is-a-number
    ((side (gen-member :left :right)) (value (gen-member -1 1/2 nil :a)))
    (:suite :clim3.properties.text-streams)
  (with-transcript (transcript stream)
    (holds (handler-case (clim3-ext:call-with-margins
                          stream
                          (if (eq side :left) value 0) (if (eq side :right) value 0)
                          (constantly nil))
             (type-error () t)))
    (holds (null (clim3-text::line-format stream)))))

;;; Only the class of a line, its format, or an operation can be different.

(defun written-transcript (wrap-p operations)
  (let ((transcript (clim3:transcript :wrap wrap-p)))
    (dolist (operation operations transcript)
      (run-output-operation (clim3:make-text-output-stream transcript) operation))))

(defproperty text-streams.an-update-shows-what-a-new-transcript-shows
    ((operations (list (gen-output-operation 1) :max-length 6))
     (margins (list (tuple (gen-integer-in 0 20) (gen-integer-in 0 20))
                    :min-length 2 :max-length 4))
     (wrap-p (gen-boolean)))
    (:suite :clim3.properties.text-streams)
  (with-update-window (holder entry)
    (loop for (left right) in margins
          do (let ((operations (list (list :margins left right operations))))
               (update-and-compare holder entry
                                   (lambda () (written-transcript wrap-p operations)))))))

;;; Presentations

(defun zones-of-class (class root)
  "The instances of CLASS below ROOT, each before those inside it."
  (let ((zones '()))
    (labels ((walk (zone)
               (when (typep zone class)
                 (push zone zones))
               (when (typep zone 'clim3-ext:compound-mixin)
                 (clim3-ext:map-over-children #'walk zone))))
      (walk root))
    (nreverse zones)))

(defun call-with-presented-output (operations function)
  "Call FUNCTION with a transcript, its window, and the presentations in it, while integers
are asked for."
  (let* ((clim3-ext:*input-context* (nested-contexts 'integer))
         (clim3-ext:*command-table* nil)
         (transcript (clim3:transcript :style (aref *text-styles* 0)))
         (stream (clim3:make-text-output-stream transcript)))
    (dolist (operation operations)
      (run-output-operation stream operation))
    (call-with-damage-window
     (clim3:vscroll transcript) 300 300 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (funcall function transcript entry
                (zones-of-class 'clim3:presentation transcript))))))

(defun root-of (zone)
  (loop for parent = (clim3-ext:parent zone)
        while (clim3:zone-p parent)
        do (setf zone parent))
  zone)

(defproperty text-streams.the-innermost-presentation-gets-the-click
    ((operations (list (gen-output-operation 3) :max-length 6))
     (indices (list (tuple (gen-natural) (gen-natural) (gen-natural))
                    :min-length 1 :max-length 5)))
    (:suite :clim3.properties.text-streams)
  (call-with-presented-output
   operations
   (lambda (transcript entry presentations)
     (classify (if presentations :presentations :none))
     (dolist (index (if presentations indices '()))
       (destructuring-bind (index column row) index
         (let ((zone (elt presentations (mod index (length presentations)))))
           (multiple-value-bind (hpos vpos) (zone-origin zone)
             (let* ((hpos (+ hpos (mod column (max 1 (clim3:width zone)))))
                    (vpos (+ vpos (mod row (max 1 (clim3:height zone)))))
                    (expected (first (expected-zones (root-of transcript) 300 300
                                                     (list hpos vpos)))))
               (when (and (< hpos 300) (< vpos 300))
                 (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                 (clim3-framebuffer:update-entry entry)
                 (holds (eql (if expected (clim3:gem expected) :nothing)
                             (catch :accept
                               (clim3-framebuffer:handle-button-press entry 1 0)
                               :nothing)))
                 (clim3-framebuffer:handle-button-release entry 1 0))))))))))

(defproperty text-streams.a-highlight-is-a-rectangle-behind-the-text
    ((before (gen-text)) (text (gen-text)) (after (gen-text)) (count (gen-integer-in 0 4)))
    (:suite :clim3.properties.text-streams)
  "Nothing outside the presentation changes, and only the presentation itself is laid out in
addition to what is laid out when nothing changes. Another highlight color is shown at once."
  (call-with-presented-output
   (append (loop repeat count collect '(:terpri))
           (list (list :string before)
                 (list :present 1 (list (list :string "x") (list :string text)))
                 (list :string after)))
   (lambda (transcript entry presentations)
     (declare (ignore transcript))
     (let ((zone (first presentations))
           (idle-work (work-of-an-update entry))
           (plain (copy-pixels entry))
           (highlight (reference-pixel clim3:*presentation-highlight-color*)))
       (holds (= 1 (length presentations)))
       (multiple-value-bind (left top) (zone-origin zone)
         (let ((right (min 300 (+ left (clim3:width zone))))
               (bottom (+ top (clim3:height zone))))
           (when (< left 300)
             (clim3-framebuffer:handle-pointer-position entry left (1- bottom))
             (flet ((check-highlight (color pixels)
                      (dotimes (row 300)
                        (dotimes (column 300)
                          (if (and (<= left column (1- right)) (<= top row (1- bottom)))
                              (when (= #xffffff (aref plain row column))
                                (holds (= color (aref pixels row column))))
                              (holds (= (aref plain row column)
                                        (aref pixels row column))))))))
               (let ((work (work-of-an-update entry)))
                 (holds (<= (getf work :layouts) (1+ (getf idle-work :layouts)))
                        "~S ~S" work idle-work)
                 (check-highlight highlight (copy-pixels entry)))
               (let ((clim3:*presentation-highlight-color* (aref *zone-colors* 3)))
                 (clim3-framebuffer:update-entry entry)
                 (check-highlight (reference-pixel clim3:*presentation-highlight-color*)
                                  (copy-pixels entry)))
               ;; Otherwise every zone is asked when the highlight goes away.
               (clim3-framebuffer:update-entry entry)
               (check-highlight highlight (copy-pixels entry)))
             (clim3-framebuffer:handle-pointer-position entry 299 299)
             (clim3-framebuffer:update-entry entry)
             (holds (null (first-difference plain (copy-pixels entry)))))))))))

(defproperty text-streams.presenting-an-object-writes-its-text
    ((type (gen-simple-type)) (seed (gen-integer-in 0 200)) (before (gen-text)))
    (:suite :clim3.properties.text-streams)
  (with-transcript (transcript stream)
    (let ((object (object-of-type type seed)))
      (write-string before stream)
      (let ((presentation (clim3:present object :type type :view nil :stream stream))
            (text (clim3:present-to-string object type nil)))
        (holds (eql object (clim3:gem presentation)))
        (holds (clim3:ptype-admits-p type (clim3:presentation-label presentation)))
        (holds (eq presentation
                   (alexandria:lastcar (clim3:children (clim3:find-zone transcript 0)))))
        (holds (eq (typep presentation 'clim3-ext:presented-line)
                   (not (find #\Newline text))))
        (when (typep presentation 'clim3-ext:presented-line)
          (holds (string= (remove #\Return text) (clim3-text:line-string presentation))))))))

(defproperty text-streams.a-line-can-be-deleted-under-the-pointer
    ((limit (gen-integer-in 1 5)) (count (gen-integer-in 1 12)) (pressed-p (gen-boolean))
     (row (gen-natural)))
    (:suite :clim3.properties.text-streams)
  "Also while a button is pressed on a presentation in it."
  (let* ((clim3-ext:*input-context* (nested-contexts 'integer))
         (clim3-ext:*command-table* nil)
         (transcript (clim3:transcript :limit limit))
         (stream (clim3:make-text-output-stream transcript)))
    (flet ((write-row (number)
             (clim3:present number :stream stream)
             (terpri stream)))
      (dotimes (i limit)
        (write-row i))
      (call-with-damage-window
       (clim3:vscroll transcript) 100 120 1
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (let* ((height (clim3:height (clim3:find-zone transcript 0)))
                (row (mod row limit))
                (vpos (+ 2 (* row height))))
           (flet ((click ()
                    (prog1 (catch :accept
                             (clim3-framebuffer:handle-button-press entry 1 0)
                             :nothing)
                      (clim3-framebuffer:handle-button-release entry 1 0))))
             (clim3-framebuffer:handle-pointer-position entry 2 vpos)
             (clim3-framebuffer:update-entry entry)
             (when pressed-p
               (catch :accept
                 (clim3-framebuffer:handle-button-press entry 1 0)))
             (dotimes (i count)
               (write-row (+ limit i))
               (clim3-framebuffer:update-entry entry))
             (when pressed-p
               (clim3-framebuffer:handle-button-release entry 1 0))
             (clim3-framebuffer:handle-pointer-position entry 3 vpos)
             (clim3-framebuffer:update-entry entry)
             (holds (eql (+ row count) (click))))))))))
