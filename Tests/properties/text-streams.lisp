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
     (kind (gen-member :line :wrapped :filled)) (scale (gen-member 1 2 3/2))
     (leading-p (gen-boolean)))
    (:suite :clim3.properties.text-streams)
  "Each text is followed by a stop and a zone, which shows where the stop is.  A stop at
the left margin changes nothing."
  (let* ((transcript (clim3:transcript :style (aref *text-styles* style)
                                       :wrap (eq kind :wrapped)))
         (stream (clim3:make-text-output-stream transcript))
         (markers (loop for nil in columns collect (clim3:brick 2 5))))
    (flet ((write-columns ()
             (when leading-p
               (clim3:tab-to stream 0))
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

(defproperty text-streams.a-place-behind-a-stop-is-where-the-zone-is
    ((columns (list (tuple (gen-text) (gen-integer-in 0 200)) :min-length 1 :max-length 4))
     (style (gen-text-style)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.text-streams)
  "Each text is followed by a stop and a zone.  Whatever is nearest to the zone, also on
its left, is found there."
  (let* ((paragraph (clim3:paragraph "" :style (aref *text-styles* style)))
         (stream (clim3:make-text-output-stream paragraph))
         (zones (loop for (text stop) in columns
                      do (write-string text stream)
                         (clim3:tab-to stream stop)
                      collect (clim3:with-output-as-zone (stream (clim3:brick 8 5))))))
    (call-with-damage-window
     (clim3:wrap paragraph) (* 2000 scale) (* 60 scale) scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (loop with index = 0
             for (text) in columns
             for end = 0 then (+ 8 (clim3:hpos zone))
             for zone in zones
             do (incf index (length text))
                (let ((place (clim3-ext:paragraph-index-position paragraph index)))
                  (holds (<= place (clim3:hpos zone) (1+ place)))
                  (holds (= index (clim3-ext:paragraph-index-at
                                   paragraph (+ 2 (clim3:hpos zone)) 2)))
                  (when (string= text "")
                    (holds (= index (clim3-ext:paragraph-index-at
                                     paragraph (floor (+ 1 end (clim3:hpos zone)) 2) 2)))))
                (incf index))))))

(defproperty text-streams.filled-lines-are-as-wide-as-they-may-be
    ((widths (list (gen-integer-in 0 300) :min-length 1 :max-length 12))
     (fill-width (frequency (1 (gen-member nil)) (4 (gen-integer-in 0 400))))
     (left (gen-integer-in 0 40)) (right (gen-integer-in 0 40))
     (wrap-p (gen-boolean)) (inside-p (gen-boolean)) (window-width (gen-integer-in 300 900)))
    (:suite :clim3.properties.text-streams)
  "Zones with a space between them are where a simple reference puts them.  A wide one
does not have an influence on the other lines."
  (let* ((transcript (clim3:transcript :wrap wrap-p))
         (stream (clim3:make-text-output-stream transcript))
         (zones (loop for width in widths collect (clim3:brick width 8))))
    (flet ((write-zones ()
             (loop for (zone . rest) on zones
                   do (clim3:with-output-as-zone (stream zone))
                      (when rest (write-char #\Space stream)))))
      ;; Margins around the filled output do not make it narrower.
      (if inside-p
          (clim3:with-filled-output (stream :width fill-width)
            (clim3:with-margins (stream :left left :right right)
              (write-zones)))
          (clim3:with-margins (stream :left left :right right)
            (clim3:with-filled-output (stream :width fill-width)
              (write-zones)))))
    (call-with-damage-window
     (clim3:vscroll transcript) window-width 400 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let* ((space (clim3:text-width (clim3-framebuffer:port entry)
                                       clim3:*default-text-style* " "))
              (between-margins (- window-width left right))
              (limit (max 0 (min between-margins
                                 (cond ((null fill-width)
                                        (if wrap-p between-margins (- 600 left right)))
                                       (inside-p (- fill-width left right))
                                       (t fill-width)))))
              (previous nil)
              (pen 0))
         (loop for zone in zones
               for width in widths
               do (let* ((after (+ pen space))
                         (fits-p (and previous (<= (+ after width) limit))))
                    (setf pen (if fits-p after 0))
                    (holds (= (+ left pen) (clim3:hpos zone)))
                    (when previous
                      (holds (eq fits-p (= (clim3:vpos previous) (clim3:vpos zone)))))
                    (incf pen width)
                    (setf previous zone))))))))

(defproperty text-streams.half-of-each-space-is-left
    ((words (list (gen-integer-in 1 12) :min-length 2 :max-length 6))
     (stop (gen-integer-in 0 300)) (style (gen-text-style))
     (width (gen-integer-in 60 400)) (scale (gen-scale-factor)))
    (:suite :clim3.properties.text-streams)
  "When a line is closed up, either no space loses more than a half, or all characters
move by the same distance."
  (let* ((transcript (clim3:transcript :wrap t :style (aref *text-styles* style)))
         (stream (clim3:make-text-output-stream transcript)))
    (write-string "a " stream)
    (clim3:tab-to stream stop)
    (format stream "~{~A~^ ~}" (loop for length in words
                                     collect (make-string length :initial-element #\n)))
    (call-with-damage-window
     (clim3:vscroll transcript) (ceiling (* width scale)) 400 scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((clim3-ext:*scale* scale)
             (paragraph (clim3:find-zone transcript 0)))
         (loop for line across (clim3-text::current-lines paragraph)
               for start = (clim3-text::line-start line)
               for end = (clim3-text::line-end line)
               for shifts = (clim3-text::line-shifts line)
               do (when shifts
                    (multiple-value-bind (lefts rights)
                        (clim3-text::character-edges paragraph start end nil)
                      (loop with characters = (clim3-text::characters-between
                                               paragraph start end)
                            with last = (1- (length shifts))
                            for i from 0 below last
                            for step = (- (aref shifts (1+ i)) (aref shifts i))
                            do (holds (<= step
                                          (max (ceiling (aref shifts last) last)
                                               (if (eql #\Space (aref characters i))
                                                   (ceiling (- (aref rights i)
                                                               (aref lefts i))
                                                            2)
                                                   0)))))))))))))

(defproperty text-streams.a-stop-begins-a-line
    ((sink (gen-member :transcript :paragraph :collector)) (position (gen-integer-in 0 90)))
    (:suite :clim3.properties.text-streams)
  (let ((stream (clim3:make-text-output-stream
                 (ecase sink
                   (:transcript (clim3:transcript))
                   (:paragraph (clim3:paragraph ""))
                   (:collector (make-instance 'clim3-text::collector
                                 :style clim3:*default-text-style*
                                 :color clim3:+black+))))))
    (holds (null (fresh-line stream)))
    (clim3:tab-to stream position)
    (holds (zerop (sb-gray:stream-line-column stream)))
    (holds (fresh-line stream))
    (holds (null (fresh-line stream)))))

(5am:test (text-streams.a-block-after-a-stop-begins-a-line
           :suite :clim3.properties.text-streams)
  (let ((paragraph (clim3:paragraph "")))
    (clim3:tab-to (clim3:make-text-output-stream paragraph) 40)
    (clim3-ext:append-block paragraph (clim3:vbrick 20))
    (5am:is (string= (format nil "~2%") (clim3-text:line-string paragraph)))))

(defproperty text-streams.the-view-stays-when-lines-are-deleted
    ((heights (list (gen-integer-in 0 30) :min-length 1 :max-length 12))
     (more (list (gen-integer-in 0 30) :min-length 1 :max-length 12))
     (limit (gen-integer-in 1 12)) (distance (gen-integer-in 0 300))
     (around (gen-member :nothing :border :scaled :below-a-zone :all-of-them))
     (wrap-p (gen-boolean)) (left (gen-member 0 5)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.text-streams)
  "Lines at the top of a transcript are deleted, which can be in other zones.  A view that
is at the end stays there."
  (let* ((transcript (clim3:transcript :limit limit :wrap wrap-p))
         (stream (clim3:make-text-output-stream transcript))
         (factor (if (member around '(:scaled :all-of-them)) 3/2 1))
         (top 0)
         (contents transcript))
    (unless (= factor 1)
      (setf contents (clim3:scaled factor contents)))
    (when (member around '(:border :all-of-them))
      (incf top 3)
      (setf contents (clim3:border 3 contents)))
    (when (member around '(:below-a-zone :all-of-them))
      (incf top 25)
      (setf contents (clim3:vbox* (clim3:brick 10 25) contents)))
    (flet ((write-blocks (heights)
             (clim3:with-margins (stream :left left)
               (dolist (height heights)
                 (clim3:with-output-as-zone (stream (clim3:vbrick height) :block t))))))
      (write-blocks heights)
      (let ((view (clim3:vscroll contents)))
        (call-with-damage-window
         view (* 100 scale) (* 60 scale) scale
         (lambda (entry)
           (clim3-framebuffer:update-entry entry)
           (setf (clim3:vpos contents) (- distance))
           (clim3-framebuffer:update-entry entry)
           (let* ((all (append (last heights limit) more))
                  (deleted (subseq all 0 (max 0 (- (length all) limit))))
                  (position (- (clim3:vpos contents)))
                  (at-end-p (>= position (- (clim3:height contents) (clim3:height view))))
                  (hidden-height (max 0 (min (* factor (reduce #'+ deleted))
                                             (- position top)))))
             (classify (cond (at-end-p :at-the-end) ((plusp hidden-height) :moved) (t :top)))
             (write-blocks more)
             (let ((expected (if at-end-p position (- position hidden-height))))
               (holds (<= expected (- (clim3:vpos contents))
                          (if (= factor 1) expected (+ expected 1))))))))))))

(5am:test (text-streams.a-line-stays-in-the-view :suite :clim3.properties.text-streams)
  "The view does not drift, although the height of a line is not an integer outside."
  (let* ((transcript (clim3:transcript :limit 50))
         (stream (clim3:make-text-output-stream transcript))
         (contents (clim3:vbox* (clim3:brick 10 40)
                                (clim3:border 2 (clim3:scaled 4/3 transcript)))))
    (flet ((write-lines (from to)
             (loop for i from from below to
                   do (format stream "Line ~D~%" i)))
           (place (zone)
             (clim3-ext:ensure-layout-valid (clim3-ext:parent zone))
             (loop with place = 0
                   for child = zone then (clim3-ext:parent child)
                   do (setf place (* (clim3-ext:child-scale (clim3-ext:parent child))
                                     (+ place (clim3:vpos child))))
                   until (eq child contents)
                   finally (return place))))
      (write-lines 0 50)
      (call-with-damage-window
       (clim3:vscroll contents) 200 160 1
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (setf (clim3:vpos contents) -700)
         (clim3-framebuffer:update-entry entry)
         (let* ((line (clim3:find-zone transcript 40))
                (before (place line)))
           (loop for i from 50 below 70
                 do (write-lines i (1+ i))
                    (clim3-framebuffer:update-entry entry)
                    (5am:is (< -2 (- (place line) before) 2)))))))))

(5am:test (text-streams.a-limit-does-not-move-what-can-not-be-moved
           :suite :clim3.properties.text-streams)
  (let* ((transcript (clim3:transcript :limit 5))
         (stream (clim3:make-text-output-stream transcript)))
    (flet ((write-lines ()
             (dotimes (i 5) (format stream "Line ~D~%" i))))
      (write-lines)
      (call-with-damage-window
       (clim3:center transcript) 100 20 1
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (5am:finishes (write-lines)))))))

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

(defproperty text-streams.a-highlight-lays-nothing-out
    ((count (gen-integer-in 1 10)) (index (gen-integer-in 0 9)))
    (:suite :clim3.properties.text-streams)
  (let* ((transcript (clim3:transcript))
         (stream (clim3:make-text-output-stream transcript))
         (presentations (loop for i below count
                              collect (clim3:present i :stream stream)
                              do (terpri stream))))
    (dolist (row (transcript-lines transcript))
      (holds (clim3-ext:changes-noted-p row)))
    (call-with-damage-window
     (clim3:vscroll transcript) 100 300 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (dolist (change (list #'clim3:highlight #'clim3:unhighlight))
         (funcall change (nth (mod index count) presentations))
         (let ((work (work-of-an-update entry)))
           (holds (plusp (getf work :zones-painted)) "~S" work)
           (holds (zerop (getf work :layouts)) "~S" work)))))))

(defclass changing-ink (clim3:ink) ())

(5am:test (text-streams.a-highlight-can-have-any-ink :suite :clim3.properties.text-streams)
  (let ((zone (clim3:present 1 :stream (clim3:make-text-output-stream (clim3:transcript))))
        (clim3:*presentation-highlight-color* (make-instance 'changing-ink)))
    (5am:is (clim3-ext:changes-noted-p zone))
    (clim3:highlight zone)
    (5am:is (not (clim3-ext:changes-noted-p zone)))
    (setf clim3:*presentation-highlight-color* (clim3:make-color 1 0 0))
    (5am:is (clim3-ext:changes-noted-p zone))
    (5am:is (member (clim3-color:ink-appearance (clim3:make-color 1 0 0))
                    (clim3-ext:appearance zone) :test #'equal))))

(defproperty text-streams.zones-in-a-deleted-presentation-can-be-used-again
    ((deletion (gen-member :clear :limit)) (output (gen-member :line :block :fill)))
    (:suite :clim3.properties.text-streams)
  (let* ((transcript (clim3:transcript :limit 1))
         (stream (clim3:make-text-output-stream transcript))
         (zones (loop repeat 3 collect (clim3:brick 5 5)))
         (presentation
           (clim3:with-output-as-presentation (stream 1)
             (write-string "ab" stream)
             (clim3:with-output-as-zone (stream (first zones)))
             (when (eq output :block)
               (clim3:with-output-as-zone (stream (third zones) :block t)))
             (clim3:with-output-as-presentation (stream 2)
               (if (eq output :fill)
                   (clim3:with-filled-output (stream)
                     (clim3:with-output-as-zone (stream (second zones))))
                   (clim3:with-output-as-zone (stream (second zones))))))))
    (terpri stream)
    (ecase deletion
      (:clear (clim3:clear-transcript transcript))
      (:limit (format stream "~2%")))
    (holds (every #'null (mapcar #'clim3-ext:parent zones)))
    ;; What is left of the presentation can be shown again.
    (holds (null (clim3-ext:parent presentation)))
    (clim3:clear-transcript transcript)
    (clim3:with-output-as-zone (stream presentation))
    (dolist (zone zones)
      (clim3:with-output-as-zone (stream zone)))
    (call-with-damage-window
     (clim3:vscroll transcript) 200 100 1
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (holds (plusp (clim3:width presentation)))))))

(5am:test (text-streams.a-zone-in-use-is-not-modified :suite :clim3.properties.text-streams)
  (dolist (make (list (lambda (child) (clim3:border 2 child)) #'clim3:vbox*))
    (let* ((contents (clim3:vbrick 10))
           (zone (funcall make contents))
           (root (clim3:wrap zone))
           (transcript (clim3:transcript))
           (stream (clim3:make-text-output-stream transcript)))
      (5am:signals error
        (clim3:with-output-as-zone (stream zone)
          (write-string "ab" stream)))
      (5am:is (eq root (clim3-ext:parent zone)))
      (5am:is (eq zone (clim3-ext:parent contents)))
      (5am:is (= 1 (length (clim3-ext:described-children zone))))
      (5am:is (zerop (clim3:zone-count transcript))))))

(5am:test (text-streams.the-type-can-be-the-empty-one :suite :clim3.properties.text-streams)
  (let ((stream (clim3:make-text-output-stream (clim3:transcript))))
    (flet ((label-of (zone)
             (clim3:presentation-label zone)))
      (5am:is (eq (label-of (clim3:present 1 :type nil :stream stream))
                  (label-of (clim3:with-output-as-presentation (stream 1 :type nil)))))
      (5am:is (eq (label-of (clim3:present 1 :stream stream))
                  (label-of (clim3:with-output-as-presentation (stream 1))))))))

(5am:test (text-streams.distances-are-checked-first :suite :clim3.properties.text-streams)
  (let* ((transcript (clim3:transcript :wrap t))
         (stream (clim3:make-text-output-stream transcript))
         (largest (1- (expt 2 24))))
    (dolist (value (list (1+ largest) (ash 1 31) (ash 1 64) -1 7/2 3.5))
      (5am:signals type-error (clim3:tab-to stream value))
      (5am:signals type-error (clim3-ext:append-tab transcript value))
      (5am:signals type-error (clim3:with-margins (stream :left value)))
      (5am:signals type-error (clim3:with-margins (stream :right value)))
      (5am:signals type-error (clim3:with-filled-output (stream :width value))))
    (5am:signals type-error
      (clim3:with-margins (stream :left largest)
        (clim3:with-margins (stream :left 1))))
    (5am:is (zerop (clim3:zone-count transcript)))
    (clim3:with-margins (stream :left largest :right largest)
      (clim3:with-filled-output (stream :width largest)
        (clim3:tab-to stream largest)
        (write-line "ab" stream)))
    (loop with root = (clim3:vscroll transcript)
          for scale in '(1 3)
          do (call-with-damage-window
              root 100 100 scale
              (lambda (entry)
                (5am:finishes (clim3-framebuffer:update-entry entry)))))))

(5am:test (text-streams.an-empty-string-has-no-margins :suite :clim3.properties.text-streams)
  (let ((stream (clim3:make-text-output-stream (clim3:transcript))))
    (flet ((write-nothing ()
             (clim3:with-margins (stream :left 50)
               (clim3:with-filled-output (stream :width 120)
                 (write-string "" stream)))))
      (5am:is (null (clim3-text::line-format
                     (clim3:with-output-to-zone (stream) (write-nothing)))))
      (5am:is (typep (clim3:with-output-as-presentation (stream 1) (write-nothing))
                     'clim3-ext:presented-line)))))

(defproperty text-streams.a-sprawl-that-a-client-has-set-stays
    ((kind (gen-member :paragraph :line)) (set (gen-member :hsprawl :vsprawl :both))
     (scale (gen-scale-factor)) (factor (gen-scale-factor)))
    (:suite :clim3.properties.text-streams)
  (let ((row (build-row-of-items kind '((:text "Hello world" 0 0))))
         (sprawl (clim3-sprawl:sprawl 90 90 90)))
    (unless (eq set :vsprawl)
      (setf (clim3:hsprawl row) sprawl))
    (unless (eq set :hsprawl)
      (setf (clim3:vsprawl row) sprawl))
    (let ((scaled (clim3:scaled 1 (clim3:bboard* row))))
      (flet ((check ()
               (unless (eq set :vsprawl)
                 (holds (= 90 (clim3:width row))))
               (unless (eq set :hsprawl)
                 (holds (= 90 (clim3:height row))))))
        (call-with-damage-window
         scaled 1000 400 scale
         (lambda (entry)
           (clim3-framebuffer:update-entry entry)
           (check)
           (setf (clim3:scale-factor scaled) factor)
           (clim3-framebuffer:update-entry entry)
           (check)))))))

(defproperty text-streams.a-drag-stays-in-its-layer ((lines (gen-integer-in 0 4)))
    (:suite :clim3.properties.text-streams)
  "Also when the line that it comes from is deleted."
  (with-translators ('())
    (clim3-ext:add-translator
     (make-random-drag-translator 100 '(integer integer t 0 t 5)))
    (let* ((*highlighted* '())
           (clim3-ext:*input-context* (requests '(integer)))
           (behind (make-instance 'gem-area :gem 5 :type 'integer
                                            :children (clim3:brick 200 100)))
           (target (make-instance 'gem-area :gem 6 :type 'integer
                                            :children (clim3:brick 40 40)))
           (root (clim3:window behind))
           (transcript (clim3:transcript :limit 1))
           (stream (clim3:make-text-output-stream transcript))
           (layer (make-instance 'clim3-ext:layer)))
      (clim3-ext:float-zone layer (clim3:brick 200 100 (clim3:bboard* transcript target)))
      (clim3:present 1234 :stream stream)
      (with-window (entry root 200 100)
        (setf (clim3:hpos target) 100)
        (clim3-ext:add-layer root layer)
        (flet ((point (hpos vpos)
                 (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                 (clim3-framebuffer:update-entry entry)))
          (point 4 4)
          (clim3-framebuffer:handle-button-press entry 1 0)
          (point 60 60)
          (holds (= 2 (length (clim3-ext:layers root))))
          (dotimes (i lines)
            (terpri stream))
          (point 110 10)
          (holds (equal (list target) *highlighted*))
          (point 180 80)
          (holds (null *highlighted*))
          (clim3-ext:remove-layer root layer)
          (point 110 10)
          (holds (null *highlighted*))
          (clim3-framebuffer:handle-button-release entry 1 0))))))

(defun shown-typeout-cells (port)
  (let ((typeouts (clim3-application::shown-typeouts port)))
    (if (null typeouts)
        '()
        (transcript-cells (clim3-application::transcript (first typeouts))))))

(defproperty text-streams.a-typeout-shows-what-a-transcript-shows
    ((before (list (gen-output-operation) :max-length 6))
     (after (list (gen-output-operation) :max-length 6))
     (end (gen-member :clear :dismiss :close)))
    (:suite :clim3.properties.text-streams)
  "Also after the output has gone away, and then the zones in it can be used again. There
is no typeout before there is output, whatever the margins are."
  (let ((window (clim3:window (clim3:brick 10 10)))
        (zone (clim3:brick 5 5)))
    (call-with-damage-window
     window 300 200 1
     (lambda (entry)
       (clim3:with-typeout (stream :window window)
         (let ((port (clim3-framebuffer:port entry))
               (typeout-sink (clim3-text::sink stream))
               (style (clim3-gadgets:gadget-text-style clim3-gadgets:*theme*))
               (color (clim3-gadgets:gadget-text-color clim3-gadgets:*theme*))
               (reference nil))
           (labels ((new-reference ()
                      (setf reference
                            (clim3:make-text-output-stream
                             (clim3:transcript :style style :color color :wrap t))))
                    (check-streams ()
                      (holds (eql (sb-gray:stream-line-column stream)
                                  (sb-gray:stream-line-column reference)))
                      (holds (eq (sb-gray:stream-start-line-p stream)
                                 (sb-gray:stream-start-line-p reference))))
                    (check-lines ()
                      (holds (equal (shown-typeout-cells port)
                                    (transcript-cells (clim3-text::sink reference))))
                      (check-streams))
                    (run (operations check)
                      (dolist (operation operations)
                        (run-output-operation stream operation)
                        (run-output-operation reference operation)
                        (funcall check))))
             (new-reference)
             (clim3:with-margins (stream :left 3)
               (clim3:with-filled-output (stream :width 90)
                 (check-lines)))
             (run before #'check-lines)
             (clim3:with-output-as-zone (stream zone))
             (clim3-framebuffer:update-entry entry)
             (ecase end
               (:clear (clim3-ext:clear-sink typeout-sink))
               (:dismiss (mapc #'clim3-application::hide-typeout
                               (clim3-application::shown-typeouts port)))
               (:close (clim3:disconnect window port)
                       (loop while (clim3-framebuffer:call-posted-function port))))
             (holds (null (clim3-application::shown-typeouts port)))
             (holds (null (clim3-ext:parent zone)))
             (new-reference)
             (check-streams)
             (clim3:with-output-as-zone (stream zone))
             (clim3:with-output-as-zone (reference (clim3:brick 5 5)))
             (cond ((eq end :close)
                    (run after #'values)
                    (holds (null (clim3-application::shown-typeouts port))))
                   (t
                    (check-lines)
                    (run after #'check-lines)
                    (clim3-framebuffer:update-entry entry))))))))))

(5am:test (text-streams.rendition-scopes :suite :clim3.properties.text-streams)
  (let* ((style (clim3:make-text-style :sans :roman 20))
         (large (clim3:make-text-style nil nil :larger))
         (outer (clim3:make-rendition :text-style large :foreground-ink clim3:+red+
                                      :underline t))
         (inner (clim3:make-rendition :text-style large :underline nil))
         (paragraph (clim3:paragraph nil :style style :color clim3:+black+))
         (stream (clim3:make-text-output-stream paragraph)))
    (catch 'done
      (clim3:with-rendition (stream outer)
        (write-string "a" stream)
        (clim3:with-rendition (stream inner)
          (write-string "b" stream)
          (clim3:with-text-color (stream clim3:+white+)
            (write-string "c" stream)
            (throw 'done nil)))))
    (write-string "d" stream)
    (destructuring-bind (a b c d) (coerce (clim3-text::items paragraph) 'list)
      (5am:is (eq t (clim3:rendition-underline (clim3-text::run-value a))))
      (5am:is (null (clim3:rendition-underline (clim3-text::run-value b))))
      (5am:is (eq clim3:+red+ (clim3-text::color b)))
      (5am:is (eq clim3:+white+ (clim3-text::color c)))
      (5am:is (eq clim3:+black+ (clim3-text::color d)))
      (dotimes (i 3)
        (clim3-ext:refresh-rendition paragraph)
        (5am:is (clim3:text-style-equal
                 (clim3:merge-text-styles large (clim3:merge-text-styles large style))
                 (clim3-text:style b))))
      (5am:is (string= "bc" (clim3-text::output-string
                              paragraph (clim3-text::output-place paragraph 1)
                              (clim3-text::output-place paragraph 3)))))))

(5am:test (text-streams.retained-roles :suite :clim3.properties.text-streams)
  (let* ((clim3-gadgets:*theme* (clim3-gadgets:make-theme :default))
         (role 'clim3:warning-message)
         (paragraph (clim3:paragraph (list "aa" (list "bb" :color clim3:+white+))
                                     :rendition role))
         (wrapper (clim3:rendition (clim3:make-rendition :overline t) paragraph))
         (stream (clim3:make-text-output-stream paragraph))
         (presentation (clim3:with-output-as-presentation (stream 7 :wrap t)
                         (write-string "cc" stream)))
         (start (clim3-text::output-place paragraph 1))
         (end (clim3-text::output-place paragraph 5)))
    (dolist (ink (list clim3:+red+ clim3:+black+))
      (setf (clim3:find-rendition role clim3-gadgets:*theme*)
            (clim3:make-rendition :foreground-ink ink))
      (let ((runs (clim3-text::text-items paragraph)))
        (5am:is (eq ink (clim3-text::color (aref runs 0))))
        (5am:is (eq clim3:+white+ (clim3-text::color (aref runs 1))))
        (5am:is (eq ink (clim3-text::color (aref runs 2))))
        (5am:is (eq t (clim3:rendition-overline (clim3-text::run-value (aref runs 0))))))
      (5am:is (eq paragraph (clim3-ext:output-content wrapper)))
      (5am:is (eq presentation (first (clim3:children paragraph))))
      (5am:is (string= "abbc" (clim3-text::output-string paragraph start end))))))

(5am:test (text-streams.decorated-pixels :suite :clim3.properties.text-streams)
  (dolist (wrap '(nil t))
    (dolist (kind '(:solid :double :dotted :wavy))
      (let* ((mark (clim3:make-decoration :ink clim3:+red+ :thickness 2 :style kind))
             (value (clim3:make-rendition :overline mark :underline mark :outline mark
                                          :strike-through mark :baseline-offset 4))
             (pixels (written-pixels 160 80 1 wrap
                                     (lambda (stream)
                                       (clim3:with-rendition (stream value)
                                         (write-string "Run" stream))))))
        (5am:is (loop for i below (array-total-size pixels)
                       thereis (= (reference-pixel clim3:+red+) (row-major-aref pixels i))))))))
