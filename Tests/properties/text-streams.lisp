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
