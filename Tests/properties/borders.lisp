(cl:in-package #:clim3-properties)

;;; Zones that decorate another zone. The content is a frame around an opaque
;;; zone, and the pixels are compared with a function of the position.

(defun zone-color (index)
  (aref *zone-colors* index))

(defun call-with-rendered-zone (function zone width height)
  "Call FUNCTION with the pixels of ZONE in a window of the size WIDTH, HEIGHT."
  (let ((port (make-instance 'test-port)))
    (clim3:connect zone port)
    (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (multiple-value-prog1 (funcall function (shown-pixels entry))
        (clim3:disconnect zone port)))))

(defun check-pixels (zone width height expected)
  "Check each pixel of ZONE against the value of EXPECTED for its column and row."
  (call-with-rendered-zone
   (lambda (pixels)
     (dotimes (row height)
       (dotimes (column width)
         (holds (= (aref pixels row column) (funcall expected column row))
                "at column ~D, row ~D" column row))))
   zone width height))

(defun inside-p (column row hpos vpos width height)
  (and (<= hpos column (+ hpos width -1))
       (<= vpos row (+ vpos height -1))))

(defun make-content (hsprawl vsprawl color)
  (make-instance 'clim3:frame
                 :hsprawl (realize hsprawl) :vsprawl (realize vsprawl)
                 :children (clim3:opaque (zone-color color))))

(defun zone-rectangle (zone)
  (list (clim3:hpos zone) (clim3:vpos zone) (clim3:width zone) (clim3:height zone)))

(defun sprawl-values-plus (sprawl space)
  (loop for size in (sprawl-values sprawl)
        collect (and size (+ size space))))

(defproperty borders.outline-paints-a-band
    ((thickness (gen-integer-in 0 50))
     (color (gen-integer-in 0 5))
     (width (gen-window-size))
     (height (gen-window-size)))
    (:suite :clim3.properties.borders)
  (let ((painted (reference-pixel (zone-color color))))
    (check-pixels
     (clim3-gadgets:outline :thickness thickness :color (zone-color color))
     width height
     (lambda (column row)
       (if (< (min column row (- width column 1) (- height row 1)) thickness)
           painted
           #xffffff)))))

(defun edge-inks (column row width height thickness)
  "Which edges of a border cover a pixel, in the order in which they are painted:
0 for the left and the upper edge, and 1 for the others."
  (flet ((edge-p (distance along length)
           (and (< distance thickness) (<= distance along (- length distance 1)))))
    (let ((right (- width column 1)) (bottom (- height row 1)))
      (append (when (edge-p column row height) '(0))
              (when (edge-p right row height) '(1))
              (when (edge-p row column width) '(0))
              (when (edge-p bottom column width) '(1))))))

(defproperty borders.raised-edges-are-lit-from-the-upper-left
    ((raised-p (gen-boolean)) (thickness (gen-integer-in 0 8))
     (width (gen-window-size)) (height (gen-window-size)))
    (:suite :clim3.properties.borders)
  (let ((clim3-gadgets:*theme*
          (make-instance 'clim3-gadgets-default::theme
                         :raise-border-opacity 1/4 :sink-border-opacity 1/4
                         :raise-border-thickness thickness
                         :sink-border-thickness thickness))
        (background (clim3:opaque (zone-color 3)))
        (inks (list clim3:+white+ clim3:+black+)))
    (setf (clim3:depth background) 1000)
    (check-pixels
     (clim3:pile* (if raised-p (clim3-gadgets:raise) (clim3-gadgets:sink)) background)
     width height
     (lambda (column row)
       (let ((pixel (reference-pixel (zone-color 3))))
         (dolist (edge (edge-inks column row width height thickness) pixel)
           (setf pixel (reference-blend pixel
                                        (nth (if raised-p edge (- 1 edge)) inks)
                                        1/4))))))))

(defproperty borders.framed-content-gets-the-rest
    ((hsprawl (gen-sprawl))
     (vsprawl (gen-sprawl))
     (padding (gen-integer-in 0 12))
     (thickness (gen-integer-in 0 12))
     (background-p (gen-boolean))
     (width (gen-window-size))
     (height (gen-window-size)))
    (:suite :clim3.properties.borders)
  (let* ((content (make-content hsprawl vsprawl 1))
         (framed (clim3-gadgets:framed content
                                       :padding padding :thickness thickness
                                       :color (zone-color 2)
                                       :background (and background-p (zone-color 3))))
         (space (+ padding thickness))
         (inner-width (max 0 (- width (* 2 space))))
         (inner-height (max 0 (- height (* 2 space)))))
    (holds (equal (zone-sprawl-values framed)
                  (append (sprawl-values-plus (realize hsprawl) (* 2 space))
                          (sprawl-values-plus (realize vsprawl) (* 2 space)))))
    (check-pixels
     framed width height
     (lambda (column row)
       (flet ((color-pixel (index) (reference-pixel (zone-color index))))
         (cond ((inside-p column row space space inner-width inner-height)
                (color-pixel 1))
               ((< (min column row (- width column 1) (- height row 1)) thickness)
                (color-pixel 2))
               (background-p (color-pixel 3))
               (t #xffffff)))))
    (holds (equal (zone-rectangle content)
                  (list space space inner-width inner-height)))))

(defproperty borders.shadow-is-beside-the-content
    ((hsprawl (gen-sprawl))
     (vsprawl (gen-sprawl))
     (offset (gen-integer-in 0 12))
     (quarters (gen-integer-in 0 4))
     (width (gen-window-size))
     (height (gen-window-size)))
    (:suite :clim3.properties.borders)
  (let* ((content (make-content hsprawl vsprawl 1))
         (shadowed (clim3-gadgets:shadowed content :offset offset
                                                   :opacity (/ quarters 4d0)))
         (inner-width (max 0 (- width offset)))
         (inner-height (max 0 (- height offset)))
         (shadow (reference-blend #xffffff (zone-color 0) (/ quarters 4d0))))
    (holds (equal (zone-sprawl-values shadowed)
                  (append (sprawl-values-plus (realize hsprawl) offset)
                          (sprawl-values-plus (realize vsprawl) offset))))
    (check-pixels
     shadowed width height
     (lambda (column row)
       (cond ((inside-p column row 0 0 inner-width inner-height)
              (reference-pixel (zone-color 1)))
             ((inside-p column row offset offset inner-width inner-height) shadow)
             (t #xffffff))))))

;;; At its natural size, a labelled zone has room for both the label and the
;;; content, and the label is aligned with the edge that was asked for.

(defproperty borders.label-has-its-natural-size
    ((hsprawl (gen-sprawl))
     (vsprawl (gen-sprawl))
     (label-width (gen-integer-in 0 60))
     (label-height (gen-integer-in 0 60))
     (side (gen-member :top :bottom :left :right))
     (align (gen-integer-in 0 2)))
    (:suite :clim3.properties.borders)
  (let* ((content (make-content hsprawl vsprawl 1))
         (label (clim3:brick label-width label-height))
         (vertical-p (and (member side '(:top :bottom)) t))
         (labelled (clim3-gadgets:labelled
                    content label
                    :side side
                    :align (nth align (if vertical-p
                                          '(:left :center :right)
                                          '(:top :center :bottom)))))
         (content-width (clim3-sprawl:size (realize hsprawl)))
         (content-height (clim3-sprawl:size (realize vsprawl)))
         (width (if vertical-p (max content-width label-width)
                    (+ content-width label-width)))
         (height (if vertical-p (+ content-height label-height)
                     (max content-height label-height))))
    (zone-sprawl-values labelled)
    (holds (equal (multiple-value-list (clim3:natural-size labelled))
                  (list width height)))
    (clim3-ext:impose-size labelled width height)
    (lay-out-below labelled)
    (holds (equal (zone-rectangle content)
                  (list (if (eq side :left) label-width 0)
                        (if (eq side :top) label-height 0)
                        (if vertical-p width content-width)
                        (if vertical-p content-height height))))
    (flet ((aligned (size available)
             (ecase align
               (0 0)
               (1 (floor (- available size) 2))
               (2 (- available size)))))
      (multiple-value-bind (hpos vpos) (zone-origin label)
        (holds (equal (list hpos vpos (clim3:width label) (clim3:height label))
                      (list (ecase side
                              ((:top :bottom) (aligned label-width width))
                              (:left 0)
                              (:right content-width))
                            (ecase side
                              ((:left :right) (aligned label-height height))
                              (:top 0)
                              (:bottom content-height))
                            label-width label-height)))))))

(defproperty borders.new-theme-is-shown
    ((first-color (gen-integer-in 0 5))
     (second-color (gen-integer-in 0 5))
     (first-thickness (gen-integer-in 0 9))
     (second-thickness (gen-integer-in 0 9)))
    (:suite :clim3.properties.borders)
  (let ((port (make-instance 'test-port))
        (zone (clim3:wrap (clim3-gadgets:outline))))
    (flet ((theme (color thickness)
             (make-instance 'clim3-gadgets:theme
                            :outline-color (zone-color color)
                            :outline-thickness thickness)))
      (let ((clim3-gadgets:*theme* (theme first-color first-thickness)))
        (clim3:connect zone port)
        (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
          (set-test-entry-size entry 20 20)
          (clim3-framebuffer:update-entry entry)
          (setf clim3-gadgets:*theme* (theme second-color second-thickness))
          (clim3-framebuffer:update-entry entry)
          (holds (null (first-difference
                        (shown-pixels entry)
                        (clim3-framebuffer:render-zone entry 20 20)))))
        (clim3:disconnect zone port)))))

(defproperty borders.refused-label-changes-nothing
    ((side (gen-member :top :bottom :left :right))
     (taken (gen-member :content :label :same)))
    (:suite :clim3.properties.borders)
  (let* ((content (clim3:brick 5 5))
         (label (if (eq taken :same) content (clim3:brick 5 5)))
         (parent (unless (eq taken :same)
                   (clim3:wrap (if (eq taken :label) label content)))))
    (holds (not (accepted-p
                 (lambda () (clim3-gadgets:labelled content label :side side)))))
    (holds (eq (clim3-ext:parent content) (and (eq taken :content) parent)))
    (holds (eq (clim3-ext:parent label) (and (eq taken :label) parent)))))
