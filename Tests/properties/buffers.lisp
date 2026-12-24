(cl:in-package #:clim3-properties)

;;; Properties of the outputs of the SDL backend that hand over buffers, with a
;;; window system that the test controls. No display is needed.

(defclass model-buffer (clim3-sdl::buffer) ())

(defclass model-output (clim3-sdl::buffered-output)
  ((size :initform '(4 3) :accessor model-size)
   (hidden-p :initform nil :accessor model-hidden-p)
   ;; Each buffer that the window system has, and its pixels at that time.
   (held :initform '() :accessor model-held)
   ;; The pixels on the screen, or NIL.
   (screen :initform nil :accessor model-screen)
   ;; The pixels that were handed over most recently.
   (given :initform nil :accessor model-given)
   (frame-wanted-p :initform nil :accessor model-frame-wanted-p)
   ;; True if the event that says that the window was hidden is on its way.
   (notice-p :initform nil :accessor model-notice-p)
   (live :initform '() :accessor model-live)))

(defun buffer-pixels (buffer)
  (clim3-sdl::pixels-at (clim3-sdl::pointer buffer)
                        (clim3-sdl::buffer-width buffer)
                        (clim3-sdl::buffer-height buffer)
                        (* 4 (clim3-sdl::buffer-width buffer))))

(defmethod clim3-sdl::allocate-buffer ((output model-output) width height)
  (let ((buffer (make-instance 'model-buffer
                               :pointer (cffi:foreign-alloc :uint32 :count (* width height)
                                                                    :initial-element 7)
                               :width width :height height)))
    (push buffer (model-live output))
    buffer))

(defmethod clim3-sdl::free-buffer ((output model-output) buffer)
  (holds (member buffer (model-live output)))
  (setf (model-live output) (remove buffer (model-live output)))
  (cffi:foreign-free (clim3-sdl::pointer buffer)))

(defmethod clim3-sdl::output-size ((output model-output))
  (values-list (model-size output)))

(defmethod clim3-sdl::mapped-p ((output model-output))
  (not (model-hidden-p output)))

(defun given-size-p (output)
  (equal (reverse (array-dimensions (model-given output))) (model-size output)))

(defmethod clim3-sdl::hand-over ((output model-output) buffer)
  (holds (not (model-hidden-p output)))
  (holds (or (not (model-frame-wanted-p output)) (not (given-size-p output))))
  (setf (model-frame-wanted-p output) t)
  (cond (buffer
         (holds (member buffer (model-live output)))
         (holds (not (assoc buffer (model-held output))))
         (holds (equal (list (clim3-sdl::buffer-width buffer)
                             (clim3-sdl::buffer-height buffer))
                       (model-size output)))
         (let ((pixels (buffer-pixels buffer)))
           (push (cons buffer pixels) (model-held output))
           (setf (model-screen output) pixels
                 (model-given output) pixels)))
        ;; This does nothing if the window is new to the window system, and the
        ;; output is about to be told.
        ((model-notice-p output))
        (t
         (holds (model-screen output))
         (holds (equal (reverse (array-dimensions (model-screen output)))
                       (model-size output))))))

(defun resized-pixels (pixels width height)
  "PIXELS in the upper-left corner of a white window."
  (let ((result (make-array (list height width) :element-type '(unsigned-byte 32)
                                                :initial-element #xffffff)))
    (dotimes (row (min height (array-dimension pixels 0)) result)
      (dotimes (column (min width (array-dimension pixels 1)))
        (setf (aref result row column) (aref pixels row column))))))

(defun numbered-pixels (number width height)
  "Pixels that differ from each other and from those of any other NUMBER."
  (let ((pixels (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (index (* width height) pixels)
      (setf (row-major-aref pixels index)
            (logand #xffffff (+ (* 1000 (1+ number)) index))))))

(defun deliver-model-notice (output)
  (when (model-notice-p output)
    (setf (model-notice-p output) nil
          (model-frame-wanted-p output) nil)
    (clim3-sdl::note-hidden output)))

(defun deliver-model-frame (output)
  (when (and (model-frame-wanted-p output) (not (model-hidden-p output)))
    (setf (model-frame-wanted-p output) nil)
    (clim3-sdl::note-frame output)
    (clim3-sdl::advance output)))

(defun deliver-model-release (output index)
  (when (model-held output)
    (let ((buffer (car (nth (mod index (length (model-held output)))
                            (model-held output)))))
      (setf (model-held output) (remove buffer (model-held output) :key #'car))
      (clim3-sdl::note-release output buffer)
      (clim3-sdl::advance output))))

(defun apply-buffer-operation (output operation number)
  "Return the pixels if OPERATION presents some."
  (destructuring-bind (kind &optional a b) operation
    (ecase kind
      (:present
       (destructuring-bind (width height) (model-size output)
         (let ((pixels (numbered-pixels number (max 1 (+ width a)) (max 1 (+ height b)))))
           (clim3-sdl::show-pixels output pixels)
           pixels)))
      (:resize (setf (model-size output) (list a b))
       (clim3-sdl::refresh output)
       nil)
      (:expose (clim3-sdl::refresh output) nil)
      (:hide (unless (or (model-hidden-p output) (model-notice-p output))
               (setf (model-hidden-p output) t
                     (model-screen output) nil
                     (model-notice-p output) t))
       nil)
      (:notice (deliver-model-notice output) nil)
      (:show (when (model-hidden-p output)
               (setf (model-hidden-p output) nil)
               (clim3-sdl::refresh output))
       nil)
      (:frame (deliver-model-frame output) nil)
      (:release (deliver-model-release output a) nil))))

(defun buffer-operation-p (operation)
  (and (consp operation)
       (case (first operation)
         (:present (and (= (length operation) 3) (every #'integerp (rest operation))))
         (:resize (and (= (length operation) 3)
                       (every (lambda (size) (typep size '(integer 1))) (rest operation))))
         (:release (typep (second operation) '(integer 0)))
         ((:expose :hide :notice :show :frame) (null (rest operation))))))

(define-generator gen-buffer-operation () #'buffer-operation-p
  (frequency
   (6 (tuple :present (gen-integer-in 0 0) (gen-integer-in 0 0)))
   (1 (tuple :present (gen-integer-in -2 2) (gen-integer-in -2 2)))
   (2 (tuple :resize (gen-integer-in 1 9) (gen-integer-in 1 9)))
   (1 (tuple :expose))
   (1 (tuple :hide))
   (1 (tuple :notice))
   (2 (tuple :show))
   (6 (tuple :frame))
   (4 (tuple :release (gen-natural)))))

(defun check-model-output (output)
  ;; Nobody writes to what the window system reads.
  (loop for (buffer . pixels) in (model-held output)
        do (holds (null (first-difference (buffer-pixels buffer) pixels))))
  (holds (<= (length (model-live output))
             (+ 3 clim3-sdl::+maximum-busy-buffers+)))
  (when (model-given output)
    ;; A window that has another size gets a buffer without delay.
    (unless (or (model-hidden-p output)
                (>= (length (model-held output)) clim3-sdl::+maximum-busy-buffers+))
      (holds (given-size-p output)))
    (holds (null (first-difference (clim3-sdl::read-output-pixels output)
                                   (model-given output))))))

(defproperty buffers.last-pixels-win
    ((operations (list (gen-buffer-operation))))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil))
        (latest nil))
    (unwind-protect
         (progn
           (loop for operation in operations
                 for number from 0
                 for pixels = (apply-buffer-operation output operation number)
                 do (when pixels (setf latest pixels))
                    (check-model-output output))
           ;; In the end the window can be seen, and the window system is idle.
           (apply-buffer-operation output '(:show) 0)
           (deliver-model-notice output)
           (loop repeat 20
                 do (deliver-model-frame output)
                    (loop while (rest (model-held output))
                          do (deliver-model-release output 1))
                    (check-model-output output))
           (holds (clim3-sdl::settled-p output))
           (classify (if latest :presented :nothing-presented))
           (when latest
             (holds (model-screen output))
             (holds (null (first-difference
                           (model-screen output)
                           (apply #'resized-pixels latest (model-size output)))))))
      (clim3-sdl::free-all-buffers output))
    (holds (null (model-live output)))))

;;; Presenting does not wait, whatever the window system does, and does not take
;;; more memory each time.
(defproperty buffers.silent-window-system-costs-nothing
    ((count (gen-integer-in 1 60)) (hidden-p (gen-boolean)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil)))
    (unwind-protect
         (progn
           (when hidden-p (apply-buffer-operation output '(:hide) 0))
           (loop for number below count
                 do (apply-buffer-operation output '(:present 0 0) number)
                    (holds (<= (length (model-live output)) 2)))
           (holds (= (clim3-sdl::present-count output) (if hidden-p 0 1))))
      (clim3-sdl::free-all-buffers output))
    (holds (null (model-live output)))))
