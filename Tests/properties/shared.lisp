(cl:in-package #:clim3-properties)

(defparameter *gadget-key-codes*
  (append (loop for (name scancode)
                  in '((:home #x4a) (:page-up #x4b) (:end #x4d) (:page-down #x4e)
                       (:right #x4f) (:left #x50) (:down #x51) (:up #x52)
                       (:f4 #x3d))
                collect (cons name (logior (ash 1 30) scancode)))
          '((:space . 32) (:tab . 9) (:escape . 27))))

(defun gadget-modifiers (names)
  (loop for name in names
        sum (ecase name (:shift 1) (:control 64))))

(defun type-gadget-key (entry name &optional modifiers)
  (clim3-framebuffer:handle-key-press
   entry (cdr (assoc name *gadget-key-codes*)) (gadget-modifiers modifiers)))

(defun click-zone (entry zone &optional modifiers)
  (multiple-value-bind (hpos vpos) (zone-origin zone)
    (clim3-framebuffer:handle-pointer-position
     entry (+ hpos (floor (clim3:width zone) 2))
     (+ vpos (floor (clim3:height zone) 2))))
  (clim3-framebuffer:handle-button-press entry 1 (gadget-modifiers modifiers))
  (clim3-framebuffer:handle-button-release entry 1 (gadget-modifiers modifiers)))

(defun copy-pixels (entry)
  (alexandria:copy-array (clim3-framebuffer:pixel-array entry)))

(defun close-pixels-p (a b &optional (tolerance 1))
  (loop for shift in '(0 8 16)
        always (<= (abs (- (ldb (byte 8 shift) a) (ldb (byte 8 shift) b)))
                   tolerance)))

(defun random-image (width height)
  "An image with pixels taken from *RANDOM-STATE*, which a trial fixes."
  (let ((pixels (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (i (* width height) pixels)
      (setf (row-major-aref pixels i)
            (logior (ash (case (random 3) (0 0) (1 255) (t (random 256))) 24)
                    (random (expt 2 24)))))))

(defun argb-inks (pixels)
  (let ((inks (make-array (array-dimensions pixels))))
    (dotimes (i (array-total-size pixels) inks)
      (setf (row-major-aref inks i) (clim3:argb-ink (row-major-aref pixels i))))))

(defun handle-posted-events (port)
  (loop while (clim3-framebuffer:call-posted-function port)))

(defun zones-in (class zone)
  (let ((zones '()))
    (labels ((walk (zone)
               (when (typep zone class)
                 (push zone zones))
               (clim3-ext:map-over-children #'walk zone)))
      (walk zone))
    (nreverse zones)))

(defun scaled-origin (zone)
  "The exact position of ZONE in the window, in pixels."
  (loop with hpos = 0 with vpos = 0
        for parent = (clim3-ext:parent zone)
        while (clim3:zone-p parent)
        do (let ((scale (clim3-ext:child-scale parent)))
             (setf hpos (* scale (+ hpos (clim3:hpos zone)))
                   vpos (* scale (+ vpos (clim3:vpos zone)))
                   zone parent))
        finally (return (list hpos vpos))))

(defun shown-text (zone)
  (format nil "~{~A~}" (mapcar #'clim3-text::chars (zones-in 'clim3-text:text zone))))

(defun area-of (zone)
  (multiple-value-bind (hpos vpos) (zone-origin zone)
    (list hpos vpos (clim3:width zone) (clim3:height zone))))

(defun areas-overlap-p (a b)
  (flet ((overlap-p (start size other-start other-size)
           (and (plusp size) (plusp other-size)
                (< start (+ other-start other-size))
                (< other-start (+ start size)))))
    (and (overlap-p (first a) (third a) (first b) (third b))
         (overlap-p (second a) (fourth a) (second b) (fourth b)))))

;;; What a Wayland compositor can ask for, up to 4, and what users choose.
(define-generator gen-display-scale ()
    (lambda (value)
      (and (typep value '(rational 1 4)) (integerp (* 120 value))))
  (frequency
   (3 (gen-member 1 5/4 3/2 2))
   (1 (map (lambda (n) (/ n 120)) (gen-integer-in 120 480)))))

(defun size-in-pixels (points scale)
  "The size that the protocol for fractional scales prescribes."
  (floor (+ (* points scale) 1/2)))

(defparameter *text-style* (clim3:make-text-style nil nil nil))

(defun line-positions (port string)
  (clim3:text-positions port *text-style* string))

(defun margin-cells (left right)
  (if (= 0 left right) '() (list (list :margins left right))))

(defun brick-size (zone)
  (list (clim3-sprawl:size (clim3:hsprawl zone))
        (clim3-sprawl:size (clim3:vsprawl zone))))

(defun cells-of-row (row)
  (append (let ((format (clim3-text::line-format row)))
            (margin-cells (clim3-text::left-margin format)
                          (clim3-text::right-margin format)))
          (let ((fill-width (clim3-text::wrap-width (clim3-text::line-format row))))
            (if fill-width (list (list :fill fill-width)) '()))
          (item-cells row)))

(defun zone-cells (zone)
  "A list of the cell for a zone in a line."
  (list (etypecase zone
          (clim3:standard-presentation
           (list :framed (clim3:gem zone)
                 (first (zone-cells (find-if-not (lambda (child) (typep child 'clim3:wrap))
                                                 (clim3:children zone))))))
          (clim3:wrap (list :inside (transcript-cells (clim3:child zone))))
          (clim3:transcript (list :inside (transcript-cells zone)))
          (clim3-ext:presented-line (list :presented (clim3:gem zone) (cells-of-row zone)))
          (clim3-text::row (list :row (cells-of-row zone)))
          (clim3:brick (list* :zone (brick-size zone))))))

(defun item-cells (row)
  (loop for item across (clim3-text::items row)
        append (etypecase item
                 (clim3-text::run
                  (loop for char across (clim3-text:chars item)
                        collect (list char (clim3-text:style item)
                                      (clim3-text::color item))))
                 (integer (list (list :tab item)))
                 (clim3:zone (zone-cells item)))))

(defun line-cells (line)
  (etypecase line
    (clim3-text::row (cells-of-row line))
    (clim3-text::indented (append (margin-cells (clim3-text::left line)
                                                (clim3-text::right line))
                                  (line-cells (clim3:child line))))
    (clim3:wrap (list (list :inside-block (transcript-cells (clim3:child line)))))
    (clim3:brick (list (list* :block (brick-size line))))))

(defun transcript-lines (transcript)
  (loop for i below (clim3:zone-count transcript)
        collect (clim3:find-zone transcript i)))

(defun transcript-cells (transcript)
  (mapcar #'line-cells (transcript-lines transcript)))

(defun rectangle-visible-p (zone root)
  "True if all of ZONE is inside every scroll zone that contains it."
  (loop with hpos = 0 and vpos = 0
        with width = (clim3:width zone) and height = (clim3:height zone)
        for child = zone then parent
        for parent = (clim3-ext:parent child)
        until (eq child root)
        do (incf hpos (clim3:hpos child))
           (incf vpos (clim3:vpos child))
        always (or (not (typep parent 'clim3-ext:scroll-mixin))
                   (and (<= 0 hpos (- (clim3:width parent) width))
                        (<= 0 vpos (- (clim3:height parent) height))))))

(defun requests (types)
  (loop for type in types
        collect (make-instance 'clim3:input-context :type (clim3:ptype type)
                                                    :tag :accept)))

(defvar *highlighted*)

(defclass highlight-recorder (clim3:wrap) ())

(defclass gem-area (highlight-recorder clim3:presentation) ())

(defclass action-area (highlight-recorder clim3:action) ())

(defmethod clim3:action ((zone action-area))
  (list (clim3:command-name zone)))

(defmethod clim3:highlight ((zone highlight-recorder))
  (when (member zone *highlighted*)
    (error "~S was highlighted twice." zone))
  (push zone *highlighted*))

(defmethod clim3:unhighlight ((zone highlight-recorder))
  (unless (member zone *highlighted*)
    (error "~S was not highlighted." zone))
  (setf *highlighted* (remove zone *highlighted*)))

(defun view-position (scroll)
  (list (clim3-ext:scroll-position scroll :horizontal)
        (clim3-ext:scroll-position scroll :vertical)))

(defun visible-place (entry zone)
  "The middle of what the window shows of ZONE, or NIL."
  (destructuring-bind (hpos vpos width height) (area-of zone)
    (let ((left (max hpos 0))
          (top (max vpos 0))
          (right (min (+ hpos width) (clim3-framebuffer:width entry)))
          (bottom (min (+ vpos height) (clim3-framebuffer:height entry))))
      (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
            while (clim3:zone-p parent)
            do (destructuring-bind (hpos vpos width height) (area-of parent)
                 (setf left (max left hpos)
                       top (max top vpos)
                       right (min right (+ hpos width))
                       bottom (min bottom (+ vpos height)))))
      (if (and (< left right) (< top bottom))
          (list (floor (+ left right) 2) (floor (+ top bottom) 2))
          nil))))

(defun call-with-application-list (function)
  "Call FUNCTION, and forget the applications that a defect keeps in the list."
  (unwind-protect (funcall function)
    (setf clim3-application::*entries* '())))

(defun open-panels (entry)
  "The open panels, innermost first."
  (let ((layer (first (clim3-ext:layers (clim3-framebuffer:zone entry)))))
    (if layer (clim3-gadgets::panels layer) '())))
