(cl:in-package #:clim3-properties)

;;; Zone descriptors
;;;
;;;   (:empty)                      a zone that paints nothing
;;;   (:opaque color)               color is an index into *zone-colors*
;;;   (:translucent color quarters) opacity is quarters/4
;;;   (:image width height color quarters) alternates between two opacities
;;;   (:probe id)                   records ENTER and LEAVE
;;;   (:motion id)                  records pointer motion
;;;   (:brick width height zone)
;;;   (:hbox zones) (:vbox zones) (:pile zones)
;;;   (:bboard ((hpos vpos zone)...))
;;;   (:scroll hpos vpos zone)      the child is placed at -hpos, -vpos
;;;   (:border thickness zone)
;;;   (:slot zone)                  a wrap zone whose child the operations replace

(defparameter *zone-colors*
  (vector (clim3:make-color 0 0 0) (clim3:make-color 1 0 0)
          (clim3:make-color 0 1 0) (clim3:make-color 0 0 1)
          (clim3:make-color 1/2 1/2 1/2) (clim3:make-color 1 1 0)))

;;; What building a hierarchy registers and what its zones log.
(defvar *zone-log*)
(defvar *zone-slots*)
(defvar *zone-movables*)
(defvar *zone-painted*)

(defmacro with-zone-registry (() &body body)
  `(let ((*zone-log* '())
         (*zone-slots* (make-array 0 :adjustable t :fill-pointer t))
         (*zone-movables* (make-array 0 :adjustable t :fill-pointer t))
         (*zone-painted* (make-array 0 :adjustable t :fill-pointer t)))
     ,@body))

(defclass probe-zone (clim3:visit clim3:input)
  ((id :initarg :id :reader probe-id)))

(defmethod clim3:enter progn ((zone probe-zone))
  (push (list :enter (probe-id zone)) *zone-log*))

(defmethod clim3:leave progn ((zone probe-zone))
  (push (list :leave (probe-id zone)) *zone-log*))

(defclass motion-probe-zone (clim3:motion)
  ((id :initarg :id :reader probe-id)))

(defun zone-descriptor-p (descriptor)
  (and (consp descriptor)
       (flet ((index-p (value limit) (typep value `(integer 0 ,limit)))
              (zones-p (list) (and (listp list) (every #'zone-descriptor-p list))))
         (destructuring-bind (kind &rest arguments) descriptor
           (ignore-errors
            (ecase kind
              (:empty (null arguments))
              (:opaque (index-p (first arguments) 5))
              (:translucent (and (index-p (first arguments) 5)
                                 (index-p (second arguments) 4)))
              (:image (and (index-p (first arguments) 9) (index-p (second arguments) 9)
                           (index-p (third arguments) 5) (index-p (fourth arguments) 4)))
              ((:probe :motion) (index-p (first arguments) 9))
              (:brick (and (index-p (first arguments) 60) (index-p (second arguments) 60)
                           (zone-descriptor-p (third arguments))))
              ((:hbox :vbox :pile) (zones-p (first arguments)))
              (:bboard (every (lambda (placed)
                                (and (integerp (first placed)) (integerp (second placed))
                                     (zone-descriptor-p (third placed))))
                              (first arguments)))
              (:scroll (and (integerp (first arguments)) (integerp (second arguments))
                            (zone-descriptor-p (third arguments))))
              (:border (and (index-p (first arguments) 5)
                            (zone-descriptor-p (second arguments))))
              (:slot (zone-descriptor-p (first arguments)))))))
       t))

(defun build-zone (descriptor)
  (destructuring-bind (kind &rest arguments) descriptor
    (flet ((place (zone hpos vpos)
             (setf (clim3:hpos zone) hpos
                   (clim3:vpos zone) vpos)
             (vector-push-extend zone *zone-movables*)
             zone)
           (painted (zone)
             (vector-push-extend zone *zone-painted*)
             zone))
      (ecase kind
        (:empty (clim3:sponge))
        (:opaque (painted (clim3:opaque (aref *zone-colors* (first arguments)))))
        (:translucent
         (painted (clim3:translucent (aref *zone-colors* (first arguments))
                                     (/ (second arguments) 4d0))))
        (:image
         (destructuring-bind (width height color quarters) arguments
           (let ((pixels (make-array (list height width))))
             (dotimes (row height)
               (dotimes (column width)
                 (setf (aref pixels row column)
                       (clim3:make-pixel (aref *zone-colors* color)
                                         (if (evenp (+ row column))
                                             (/ quarters 4d0)
                                             1d0)))))
             (clim3:image pixels))))
        (:probe (make-instance 'probe-zone :id (first arguments)))
        (:motion
         (let ((id (first arguments)))
           (make-instance 'motion-probe-zone
                          :id id
                          :handler (lambda (zone hpos vpos)
                                     (declare (ignore zone))
                                     (push (list :motion id hpos vpos) *zone-log*)))))
        (:brick (clim3:brick (first arguments) (second arguments)
                             (build-zone (third arguments))))
        (:hbox (clim3:hbox (mapcar #'build-zone (first arguments))))
        (:vbox (clim3:vbox (mapcar #'build-zone (first arguments))))
        (:pile (clim3:pile (mapcar #'build-zone (first arguments))))
        (:bboard
         (clim3:bboard (loop for (hpos vpos child) in (first arguments)
                             collect (place (build-zone child) hpos vpos))))
        (:scroll
         (clim3:scroll (place (build-zone (third arguments))
                              (- (first arguments)) (- (second arguments)))))
        (:border (clim3:border (first arguments) (build-zone (second arguments))))
        (:slot
         (let ((zone (clim3:wrap (build-zone (first arguments)))))
           (vector-push-extend zone *zone-slots*)
           zone))))))

;;; Generators

(define-generator gen-zone-leaf () #'zone-descriptor-p
  (frequency (1 (tuple :empty))
             (4 (tuple :opaque (gen-integer-in 0 5)))
             (2 (tuple :translucent (gen-integer-in 0 5) (gen-integer-in 0 4)))
             (2 (tuple :image (gen-integer-in 0 9) (gen-integer-in 0 9)
                       (gen-integer-in 0 5) (gen-integer-in 0 4)))
             (4 (tuple :probe (gen-integer-in 0 9)))
             (1 (tuple :motion (gen-integer-in 0 9)))))

(defun gen-zone-node (depth)
  (flet ((child () (generator (chain () (gen-zone (1- depth))))))
    (generator
     (frequency
      (3 (gen-zone-leaf))
      (3 (tuple :brick (gen-integer-in 0 60) (gen-integer-in 0 60) (child)))
      (2 (tuple :hbox (list (child) :max-length 3)))
      (2 (tuple :vbox (list (child) :max-length 3)))
      (3 (tuple :pile (list (child) :max-length 3)))
      (3 (tuple :bboard (list (tuple (gen-integer-in -30 70) (gen-integer-in -30 70)
                                     (child))
                              :max-length 3)))
      (1 (tuple :scroll (gen-integer-in -20 40) (gen-integer-in -20 40) (child)))
      (1 (tuple :border (gen-integer-in 0 5) (child)))
      (2 (tuple :slot (child)))))))

(define-generator gen-zone (&optional (depth 3)) #'zone-descriptor-p
  (if (plusp depth)
      (gen-zone-node depth)
      (gen-zone-leaf)))

(define-generator gen-window-size () (lambda (value) (typep value '(integer 0 80)))
  (frequency (1 (gen-member 0 1))
             (6 (gen-integer-in 0 80))))

;;; Connecting a hierarchy to a test port

(defmacro with-connected-zone ((zone port entry descriptor width height) &body body)
  "Build the hierarchy of DESCRIPTOR under a slot, connect it to a new test port
and give its window the size WIDTH, HEIGHT."
  `(with-zone-registry ()
     (let* ((,port (make-instance 'test-port))
            (,zone (build-zone (list :slot ,descriptor)))
            (clim3:*port* ,port)
            (clim3:*key-handler* clim3:*null-key-handler*)
            (clim3:*button-handler* clim3:*null-button-handler*))
       (clim3:connect ,zone ,port)
       (let ((,entry (clim3-framebuffer:find-zone-entry ,port ,zone)))
         (declare (ignorable ,entry))
         (set-test-entry-size ,entry ,width ,height)
         (clim3-framebuffer:update-entry ,entry)
         (unwind-protect (progn ,@body)
           (clim3:disconnect ,zone ,port))))))

;;; The reference renderer. It trusts the layout and paints each zone, bottom
;;; to top, into the part of its rectangle that all of its ancestors show.

(defun reference-blend (pixel color opacity)
  (flet ((channel (shift component)
           (let ((old (/ (ldb (byte 8 shift) pixel) 255d0)))
             (ash (round (* 255 (+ (* component opacity) (* old (- 1d0 opacity)))))
                  shift))))
    (+ (channel 16 (clim3:red color))
       (channel 8 (clim3:green color))
       (channel 0 (clim3:blue color)))))

(defun reference-pixel (color)
  (+ (ash (round (* 255 (clim3:red color))) 16)
     (ash (round (* 255 (clim3:green color))) 8)
     (round (* 255 (clim3:blue color)))))

(defun map-visible-zones (function zone width height)
  "Call FUNCTION, bottom to top, with each zone and the rectangle of the window
that shows it, as left, top, right and bottom, and then with the position of the
zone in the window."
  (labels ((walk (zone hpos vpos left top right bottom)
             (let ((left (max left hpos))
                   (top (max top vpos))
                   (right (min right (+ hpos (clim3:width zone))))
                   (bottom (min bottom (+ vpos (clim3:height zone)))))
               (when (and (< left right) (< top bottom))
                 (funcall function zone left top right bottom hpos vpos)
                 (when (typep zone 'clim3-ext:compound-mixin)
                   (clim3-ext:map-over-children-bottom-to-top
                    (lambda (child)
                      (walk child
                            (+ hpos (clim3:hpos child)) (+ vpos (clim3:vpos child))
                            left top right bottom))
                    zone))))))
    (walk zone 0 0 0 0 width height)))

(defun reference-paint (zone hpos vpos)
  "A function of a row, a column and the old pixel that returns the new one, or
NIL if ZONE does not paint."
  (typecase zone
    (clim3:opaque
     (let ((pixel (reference-pixel (clim3:color zone))))
       (lambda (row column old) (declare (ignore row column old)) pixel)))
    (clim3:translucent
     (lambda (row column old)
       (declare (ignore row column))
       (reference-blend old (clim3:color zone) (clim3:opacity zone))))
    (clim3:image
     (let ((pixels (clim3:pixels zone)))
       (lambda (row column old)
         (let ((row (- row vpos)) (column (- column hpos)))
           (if (array-in-bounds-p pixels row column)
               (let ((ink (clim3:argb-ink (aref pixels row column))))
                 (reference-blend old (clim3:color ink)
                                  (coerce (clim3:opacity ink) 'double-float)))
               old)))))))

(defun reference-render (zone width height)
  (let ((pixels (make-array (list height width) :element-type '(unsigned-byte 32)
                                                :initial-element #xffffff)))
    (map-visible-zones
     (lambda (zone left top right bottom hpos vpos)
       (let ((paint (reference-paint zone hpos vpos)))
         (when paint
           (loop for row from top below bottom
                 do (loop for column from left below right
                          do (setf (aref pixels row column)
                                   (funcall paint row column
                                            (aref pixels row column))))))))
     zone width height)
    pixels))

(defun first-difference (a b)
  "NIL if the pixel arrays A and B are equal, else a description of where not."
  (cond ((not (equal (array-dimensions a) (array-dimensions b)))
         (list :dimensions (array-dimensions a) (array-dimensions b)))
        (t
         (dotimes (row (array-dimension a 0))
           (dotimes (column (array-dimension a 1))
             (unless (= (aref a row column) (aref b row column))
               (return-from first-difference
                 (list :row row :column column
                       (aref a row column) (aref b row column)))))))))

(defun zone-origin (zone)
  "The position of ZONE in its window."
  (let ((hpos 0) (vpos 0))
    (loop for parent = (clim3-ext:parent zone)
          while (clim3:zone-p parent)
          do (incf hpos (clim3:hpos zone))
             (incf vpos (clim3:vpos zone))
             (setf zone parent))
    (values hpos vpos)))

;;; The reference for the pointer: the topmost probe that shows the position.

(defun reference-visited (zone width height hpos vpos)
  (let ((visited nil))
    (map-visible-zones
     (lambda (zone left top right bottom zone-hpos zone-vpos)
       (declare (ignore zone-hpos zone-vpos))
       (when (and (typep zone 'clim3:visit)
                  (<= left hpos (1- right))
                  (<= top vpos (1- bottom)))
         (setf visited zone)))
     zone width height)
    visited))

(defun entered-probe (log)
  "The id of the probe that LOG, newest first, says the pointer is in. Signal an
error if the log does not alternate."
  (let ((entered nil))
    (dolist (event (reverse log) entered)
      (destructuring-bind (kind id &rest rest) event
        (declare (ignore rest))
        (ecase kind
          (:enter (when entered
                    (error "Probe ~S was entered while ~S was." id entered))
           (setf entered id))
          (:leave (unless (eql entered id)
                    (error "Probe ~S was left while ~S was entered." id entered))
           (setf entered nil))
          (:motion nil))))))
