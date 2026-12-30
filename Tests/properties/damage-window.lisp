(cl:in-package #:clim3-properties)

;;; Painting only what has changed. Before each update, every pixel of the window
;;; gets a value that no painting gives. Afterwards, the pixels that were presented
;;; as damaged must be those of a complete repaint, the others must still have that
;;; value, and a complete repaint must not have changed them.

(defclass damage-port (test-port)
  (;; The areas that were presented since the last check, or :EVERYTHING.
   (damage :initform '() :accessor port-damage)))

(defmethod clim3-framebuffer:present :after ((port damage-port) entry pixel-array)
  (declare (ignore entry pixel-array))
  (setf (port-damage port) :everything))

(defmethod clim3-framebuffer:present-damage ((port damage-port) entry pixel-array damage)
  (declare (ignore entry pixel-array))
  (holds damage)
  (unless (eq (port-damage port) :everything)
    (setf (port-damage port) (append damage (port-damage port)))))

(defun complete-repaint (entry)
  (let ((pixels (make-array (array-dimensions (shown-pixels entry))
                            :element-type '(unsigned-byte 32)))
        (clim3:*port* (clim3-framebuffer:port entry)))
    (clim3-framebuffer::paint-visible-area (clim3-framebuffer:zone entry) pixels)
    pixels))

(defun damaged-pixel-p (damage row column)
  (or (eq damage :everything)
      (loop for (left top right bottom) in damage
              thereis (and (<= left column) (< column right)
                           (<= top row) (< row bottom)))))

(defvar *old-pixels-stay-p* nil
  "True if an update can use the old pixels. Then nothing shows which ones it paints.")

(defun check-damage (entry before &optional expected-damage)
  "Update the window of ENTRY, which shows BEFORE, and return what it shows then.
EXPECTED-DAMAGE is :EVERYTHING, :NOTHING or NIL."
  (let ((port (clim3-framebuffer:port entry))
        (pixels (shown-pixels entry)))
    (setf (port-damage port) '())
    ;; A window with a new size can keep some of the old pixels.
    (when (multiple-value-bind (width height)
              (clim3-framebuffer::entry-size port entry)
            (equal (array-dimensions pixels) (list height width)))
      (if *old-pixels-stay-p*
          (replace (clim3-runtime:storage-vector pixels) (clim3-runtime:storage-vector before))
          (fill (clim3-runtime:storage-vector pixels) +poison+)))
    (let ((clim3-framebuffer::*check-pixels-p* nil))
      (clim3-framebuffer:update-entry entry))
    (let ((new (shown-pixels entry))
          (expected (complete-repaint entry))
          (damage (port-damage port)))
      (classify (cond ((eq damage :everything) :complete)
                      ((null damage) :nothing)
                      (t :partial)))
      (ecase expected-damage
        ((nil) nil)
        (:nothing (holds (null damage)))
        (:everything
         (holds (or (eq damage :everything) (zerop (array-total-size new))))))
      (unless (equal (array-dimensions new) (array-dimensions before))
        (holds (or (eq damage :everything) (zerop (array-total-size new)))))
      (dotimes (row (array-dimension new 0))
        (dotimes (column (array-dimension new 1))
          (cond ((damaged-pixel-p damage row column)
                 (holds (= (aref new row column) (aref expected row column))
                        "damaged, at row ~D, column ~D" row column))
                (t
                 (holds (= (aref new row column)
                           (if *old-pixels-stay-p* (aref before row column) +poison+))
                        "outside, at row ~D, column ~D" row column)
                 (holds (= (aref before row column) (aref expected row column))
                        "missed, at row ~D, column ~D" row column)))))
      (setf (port-damage port) '())
      (fill (clim3-runtime:storage-vector new) +poison+)
      (let ((clim3-framebuffer::*check-pixels-p* nil))
        (clim3-framebuffer:update-entry entry))
      (holds (null (port-damage port)))
      (holds (every (lambda (pixel) (= pixel +poison+))
                    (clim3-runtime:storage-vector new)))
      (replace (clim3-runtime:storage-vector new)
               (clim3-runtime:storage-vector expected))
      expected)))

(defun call-with-damage-window (root width height scale function)
  (let* ((port (make-instance 'damage-port))
         (clim3:*port* port)
         (clim3-edit:*kill-ring* '())
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (clim3-framebuffer:change-window-scale entry scale)
      (set-test-entry-size entry width height)
      (unwind-protect (funcall function entry)
        (clim3:disconnect root port)))))
