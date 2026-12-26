(cl:in-package #:clim3-properties)

;;; What is hidden by a solid color is not painted. The pixels must equal those that
;;; painting everything gives.

;;; It inherits a method on COVERS-P that does not answer for what it paints.
(defclass half-zone (clim3:opaque) ())

(defun left-half (zone)
  (floor (clim3:width zone) 2))

(defmethod clim3-ext:paint ((zone half-zone))
  (clim3:with-area (0 0 (left-half zone) (clim3:height zone))
    (call-next-method)))

;;; It shows only a part of its child.
(defclass shutter (clim3:wrap) ())

(defmethod clim3-ext:paint ((zone shutter))
  (clim3:with-area (0 0 (left-half zone) (clim3:height zone))
    (call-next-method)))

(defun covering-content-p (content)
  (and (consp content)
       (case (first content)
         ((:half :ink) (typep (second content) '(integer 0 5)))
         (:shutter (covering-content-p (second content)))
         (t (zone-descriptor-p content)))))

(defun build-covering-content (content)
  (case (first content)
    (:half (make-instance 'half-zone :color (aref *zone-colors* (second content))))
    (:ink (make-instance 'clim3:opaque :ink (aref *damage-inks* (second content))))
    (:shutter (make-instance 'shutter
                             :children (build-covering-content (second content))))
    (t (build-zone content))))

(define-generator gen-solid-content () #'covering-content-p
  (frequency (5 (tuple :opaque (gen-integer-in 0 5)))
             (2 (tuple :translucent (gen-integer-in 0 5) (gen-integer-in 0 4)))
             (2 (tuple :ink (gen-integer-in 0 5)))
             (2 (tuple :image (gen-integer-in 0 9) (gen-integer-in 0 9)
                       (gen-integer-in 0 5) (gen-member 2 4 4)))
             (1 (tuple :half (gen-integer-in 0 5)))))

(define-generator gen-covering-content () #'covering-content-p
  (frequency (5 (gen-solid-content))
             (1 (tuple :shutter (gen-solid-content)))
             (3 (gen-crowd 0))
             (1 (tuple :scaled (apply #'gen-member *damage-scales*)
                       (tuple :opaque (gen-integer-in 0 5))))))

(defun build-layers (behind layers)
  (clim3:wrap
   (clim3:pile*
    (clim3:bboard (loop for (hpos vpos width height content) in layers
                        collect (placed-zone
                                 hpos vpos
                                 (clim3:brick width height
                                              (build-covering-content content)))))
    (build-zone behind))))

(defun pixels-of-area (entry area)
  "The pixels of the window of ENTRY when only AREA is painted."
  (let ((pixels (make-array (array-dimensions (shown-pixels entry))
                            :element-type '(unsigned-byte 32)
                            :initial-element +poison+)))
    (clim3-framebuffer::paint-area (clim3-framebuffer:zone entry) pixels area #xffffff)
    pixels))

(defun map-over-areas-inside (function areas width height)
  "Call FUNCTION with the part of each of AREAS that is in a window of that size."
  (loop for (left top right bottom) in areas
        for right-end = (min right width)
        for bottom-end = (min bottom height)
        do (when (and (< left right-end) (< top bottom-end))
             (funcall function (list left top right-end bottom-end)))))

(define-generator gen-damaged-areas () #'listp
  (list (map (lambda (left top width height)
               (list left top (+ left width) (+ top height)))
             (gen-integer-in 0 12) (gen-integer-in 0 12)
             (gen-integer-in 1 20) (gen-integer-in 1 20))
        :min-length 1 :max-length 6))

(defproperty cover.equals-painting-everything
    ((behind (gen-crowded-zones))
     (layers (list (tuple (gen-integer-in -3 6) (gen-integer-in -3 6)
                          (gen-integer-in 0 30) (gen-integer-in 0 30)
                          (gen-covering-content))
                   :max-length 6))
     (areas (gen-damaged-areas))
     (width (gen-integer-in 1 24)) (height (gen-integer-in 1 24))
     (scale (apply #'gen-member *damage-scales*)))
    (:suite :clim3.properties.cover)
  (with-zone-registry ()
    (call-with-damage-window
     (build-layers behind layers) width height scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (map-over-areas-inside
        (lambda (area)
          (holds (equalp (pixels-of-area entry area)
                         (let ((clim3-framebuffer:*hidden-zones-painted-p* t))
                           (pixels-of-area entry area)))
                 "~S" area))
        areas width height)))))

;;; Only the first thing that is painted may fill the entire area.

(defun call-recording-fills (function)
  "Call FUNCTION and return the areas that were filled, in that order."
  (let ((areas '()))
    (sb-int:encapsulate 'clim3-framebuffer::fill-clipping-region 'recording-fills
                        (lambda (original pixels value &rest area)
                          (push area areas)
                          (apply original pixels value area)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'clim3-framebuffer::fill-clipping-region 'recording-fills))
    (nreverse areas)))

(defproperty cover.nothing-hidden-is-painted
    ((descriptor (gen-crowded-zones))
     (background-p (gen-boolean))
     (areas (gen-damaged-areas))
     (width (gen-integer-in 1 16)) (height (gen-integer-in 1 16))
     (scale (gen-member 1 2 3/2 5/4)))
    (:suite :clim3.properties.cover)
  (with-zone-registry ()
    (call-with-damage-window
     (clim3:wrap
      (clim3:pile (list* (build-zone descriptor)
                         (if background-p
                             (list (clim3:opaque (aref *zone-colors* 0)))
                             '()))))
     width height scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (map-over-areas-inside
        (lambda (area)
          (holds (not (member area
                              (rest (call-recording-fills
                                     (lambda () (pixels-of-area entry area))))
                              :test #'equal))
                 "~S" area))
        areas width height)))))

;;; This is also true of a part of the area.
(defproperty cover.rows-are-filled-once
    ((row-count (gen-integer-in 1 6)) (depth (gen-integer-in 1 5))
     (background-p (gen-boolean)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.cover)
  (flet ((row ()
           (clim3:brick
            10 4
            (loop with zone = (clim3:opaque (aref *zone-colors* 1))
                  repeat (1- depth)
                  do (setf zone (clim3:wrap
                                 (clim3:pile* zone (clim3:opaque (aref *zone-colors* 2)))))
                  finally (return zone)))))
    (let ((rows (clim3:vbox (loop repeat row-count collect (row)))))
      (call-with-damage-window
       (if background-p
           (clim3:pile* rows (clim3:opaque (aref *zone-colors* 3)))
           (clim3:wrap rows))
       (* 10 scale) (* 4 row-count scale) scale
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (destructuring-bind (height width) (array-dimensions (shown-pixels entry))
           (holds (= (length (call-recording-fills
                              (lambda ()
                                (pixels-of-area entry (list 0 0 width height)))))
                     ;; With one row, that row is as large as the window.
                     (if (= row-count 1) 1 (1+ row-count))))))))))

(defparameter *classes-that-can-cover*
  '(clim3:opaque clim3:translucent clim3:lighten clim3:darken clim3:image
    clim3-gadgets::text-background))

(defproperty cover.classes-of-the-library ((index (gen-natural)))
    (:suite :clim3.properties.cover)
  (let* ((names (zone-classes-of-the-library))
         (class (find-class (nth (mod index (length names)) names))))
    (unless (sb-mop:class-finalized-p class)
      (sb-mop:finalize-inheritance class))
    (holds (eq (eq :asked (clim3-framebuffer::compute-way
                           class (sb-mop:class-precedence-list class)))
               (and (member (class-name class) *classes-that-can-cover*) t))
           "~S" class)))

;;; An image that is updated covers what the new one does.
(defproperty cover.updated-images
    ((images (list (tuple (gen-integer-in 1 9) (gen-integer-in 1 9)
                          (gen-integer-in 0 5) (gen-integer-in 0 4))
                   :min-length 2 :max-length 5)))
    (:suite :clim3.properties.cover)
  (with-zone-registry ()
    (flet ((build (image)
             (clim3:pile* (clim3:brick 9 9 (build-zone (cons :image image)))
                          (clim3:opaque (aref *zone-colors* 5)))))
      (let ((holder (clim3:wrap (build (first images)))))
        (call-with-damage-window
         holder 9 9 1
         (lambda (entry)
           (clim3-framebuffer:update-entry entry)
           (dolist (image (rest images))
             (clim3:update holder (build image))
             (clim3-framebuffer:update-entry entry)
             (let ((area '(0 0 9 9)))
               (holds (equalp (pixels-of-area entry area)
                              (let ((clim3-framebuffer:*hidden-zones-painted-p* t))
                                (pixels-of-area entry area))))))))))))

;;; A solid image that is not smaller than its zone paints each pixel of the zone,
;;; wherever the zone is and whatever the scale is. A zone without the center of a
;;; pixel gets one that is not between its edges, so it never counts as covering.
(defproperty cover.images-reach-every-pixel
    ((width (gen-integer-in 0 9)) (height (gen-integer-in 0 9))
     (more-width (gen-integer-in 0 3)) (more-height (gen-integer-in 0 3))
     (hpos (gen-integer-in 0 60)) (vpos (gen-integer-in 0 60))
     (denominator (gen-member 1 2 3 4 5 7 12 120))
     (scale (gen-member 1 2 3/2 5/4 4/3 1/2 7/3 121/120 1/3 2/7 9/10)))
    (:suite :clim3.properties.cover)
  (let ((zone (clim3:image (make-array (list (+ height more-height)
                                             (+ width more-width))
                                       :element-type '(unsigned-byte 32)
                                       :initial-element #xff336699)))
        (pixels (make-array '(90 90) :element-type '(unsigned-byte 32)
                                     :initial-element +poison+))
        (clim3:*port* (make-instance 'test-port))
        (region nil))
    (clim3-ext:impose-size zone width height)
    (holds (clim3-ext:covers-p zone))
    (clim3-port:with-entire-array (90 90)
      (let ((clim3-framebuffer::*pixel-array* pixels)
            (clim3-port:*hpos* (/ hpos denominator))
            (clim3-port:*vpos* (/ vpos denominator))
            (clim3-ext:*scale* scale))
        (clim3-port:call-with-clipped-area
         (lambda ()
           (when (and (clim3-framebuffer::extent-contains-p
                       (/ hpos denominator) width scale
                       clim3-port:*hstart* clim3-port:*hend*)
                      (clim3-framebuffer::extent-contains-p
                       (/ vpos denominator) height scale
                       clim3-port:*vstart* clim3-port:*vend*))
             (setf region (list clim3-port:*hstart* clim3-port:*vstart*
                                clim3-port:*hend* clim3-port:*vend*))
             (clim3-ext:paint zone)))
         0 0 width height)))
    (classify (if region :covering :thin))
    (dotimes (row 90)
      (dotimes (column 90)
        (holds (= (aref pixels row column)
                  (if (and region (damaged-pixel-p (list region) row column))
                      #x336699
                      +poison+))
               "~S, at row ~D, column ~D" region row column)))))

;;; The client can modify the array that PIXELS returns.  The reference is always a new
;;; image that is made from what the zone is supposed to show.  To paint the zone itself
;;; again would not help, because that could be wrong in the same way.

(defun image-data (number holes-p)
  "An array of 4 by 6 pixels.  With HOLES-P, some are transparent."
  (let ((result (make-array '(4 6) :element-type '(unsigned-byte 32))))
    (dotimes (i 24 result)
      (setf (row-major-aref result i)
            (if (and holes-p (zerop (mod (+ i number) 5)))
                0
                (logior #xff000000 (ldb (byte 24 0) (* (+ i 1) (+ number 3) 1234567))))))))

(defun modify-image (image modification)
  (let ((pixels (clim3:pixels image)))
    (ecase modification
      (:clear (dotimes (i (array-total-size pixels)) (setf (row-major-aref pixels i) 0)))
      (:one-hole (setf (row-major-aref pixels (floor (array-total-size pixels) 2)) 0))
      (:fill (dotimes (i (array-total-size pixels))
               (setf (row-major-aref pixels i) #xff20c040)))
      (:nothing nil))
    (clim3-ext:note-changed image)))

(defun image-on-blue (image)
  (clim3:pile* (clim3:bboard* (clim3:at 1 1 image))
               (clim3:opaque (clim3:make-color 0 0 1))))

(defun pixels-on-blue (image scale)
  (call-with-damage-window (image-on-blue image) 24 20 scale
                           (lambda (entry)
                             (clim3-framebuffer:update-entry entry)
                             (copy-pixels entry))))

(defproperty cover.images-show-the-newest-pixels
    ((operations
      (list (frequency
             (3 (tuple :modify (gen-member :clear :one-hole :fill :nothing)))
             (3 (tuple :update (tuple (gen-integer-in 0 2) (gen-boolean)
                                      (gen-member nil 3 6 12) (gen-member nil 4 8))))
             (2 (tuple :same)))
            :min-length 1 :max-length 7))
     (scale (gen-member 1 2 1/2 3/2)) (hidden-p (gen-boolean)))
    (:suite :clim3.properties.cover)
  (let ((clim3-framebuffer:*hidden-zones-painted-p* hidden-p)
        (description '(0 nil 12 nil))
        (modified-p nil))
    (flet ((described-image ()
             (destructuring-bind (number holes-p width height) description
               (clim3:image (image-data number holes-p) :width width :height height))))
      (let ((holder (clim3:wrap (image-on-blue (described-image)))))
        (call-with-damage-window
         holder 24 20 scale
         (lambda (entry)
           (clim3-framebuffer:update-entry entry)
           (loop with zone = (first (zones-in 'clim3:image holder))
                 for (operation argument) in operations
                 do (let ((pixels (clim3:pixels zone))
                          (revision (clim3-zone::revision zone)))
                      (ecase operation
                        (:modify
                         (modify-image zone argument)
                         (unless (eq argument :nothing) (setf modified-p t)))
                        (:update
                         (setf description argument modified-p nil)
                         (clim3:update holder (image-on-blue (described-image))))
                        (:same
                         (clim3:update holder (image-on-blue (described-image)))
                         (unless (classify modified-p)
                           (holds (eq pixels (clim3:pixels zone)))
                           (holds (= revision (clim3-zone::revision zone))))
                         (setf modified-p nil))))
                    (holds (eq zone (first (zones-in 'clim3:image holder))))
                    (clim3-framebuffer:update-entry entry)
                    (holds (null (first-difference
                                  (shown-pixels entry)
                                  (pixels-on-blue (if modified-p
                                                      (clim3:image (clim3:pixels zone))
                                                      (described-image))
                                                  scale)))))))))))

;;; An image in a button that the user is just pressing keeps its pixels, and everything
;;; that belongs to them.
(defproperty cover.images-of-captured-zones
    ((variants (list (gen-integer-in 0 4) :min-length 1 :max-length 4))
     (scale (gen-member 1 2 1/2)))
    (:suite :clim3.properties.cover)
  (flet ((build (variant)
           (clim3-gadgets:button (clim3:image (image-data variant nil) :width 24)
                                 (constantly nil))))
    (let ((holder (clim3:wrap (build 9))))
      (call-with-damage-window
       holder 60 40 scale
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (let* ((image (first (zones-in 'clim3:image holder)))
                (source (clim3-graphics::source image)))
           (clim3-framebuffer:handle-pointer-position entry 10 10)
           (clim3-framebuffer:handle-button-press entry 1 0)
           (holds (clim3:captured-zone (clim3-framebuffer:port entry)))
           (clim3-framebuffer:update-entry entry)
           (let ((pressed (copy-pixels entry)))
             (dolist (variant variants)
               (clim3:update holder (build variant))
               (clim3-ext:note-changed image)
               (clim3-framebuffer:update-entry entry)
               (holds (eq source (clim3-graphics::current-source image)))
               (holds (null (first-difference pressed (shown-pixels entry))))))
           (clim3-framebuffer:handle-button-release entry 1 0)
           (clim3:update holder (build (first variants)))
           (holds (eq image (first (zones-in 'clim3:image holder))))
           (holds (eq (clim3-graphics::source image)
                      (clim3-graphics::current-source image)))
           (holds (null (first-difference
                         (image-data (first variants) nil)
                         (clim3-graphics::current-source image))))))))))
