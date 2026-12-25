(cl:in-package #:clim3-properties)

;;; Properties of the outputs of the SDL backend that hand over buffers, with a
;;; window system that the test controls. No display is needed. The window system
;;; takes only those pixels from a buffer that it is told have changed.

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
   (live :initform '() :accessor model-live)
   ;; The allocations that have been started and are neither done nor canceled.
   (allocations :initform '() :accessor model-allocations)
   ;; The pixels that were presented most recently, or NIL.
   (latest :initform nil :accessor model-latest)))

(defun update-model-screen (output pixels)
  "Copy what has changed from PIXELS to the screen."
  (let ((region (clim3-sdl::changed-region output))
        (screen (model-screen output)))
    ;; A window that is new to the window system shows nothing yet, whether or
    ;; not the output has been told.
    (cond ((or (eq region :everything)
               (and (null screen) (model-notice-p output)))
           (setf (model-screen output) (alexandria:copy-array pixels)))
          (t
           (holds screen)
           (holds (equal (array-dimensions screen) (array-dimensions pixels)))
           (loop for (left top right bottom) in region
                 do (loop for row from top below (min bottom (array-dimension pixels 0))
                          do (loop for column from left
                                     below (min right (array-dimension pixels 1))
                                   do (setf (aref screen row column)
                                            (aref pixels row column)))))))))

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

;;; Memory comes in two steps, and the third one makes the buffer.
(defclass model-allocation (clim3-sdl::allocation)
  ((step-count :initform 0 :accessor model-step-count)))

(defmethod clim3-sdl::start-allocation ((output model-output) width height)
  (let ((allocation (make-instance 'model-allocation :width width :height height)))
    (push allocation (model-allocations output))
    allocation))

(defmethod clim3-sdl::continue-allocation
    ((output model-output) (allocation model-allocation))
  (holds (member allocation (model-allocations output)))
  (cond ((< (model-step-count allocation) 2)
         (incf (model-step-count allocation))
         nil)
        (t
         (setf (model-allocations output)
               (remove allocation (model-allocations output)))
         (call-next-method))))

(defmethod clim3-sdl::cancel-allocation
    ((output model-output) (allocation model-allocation))
  (holds (member allocation (model-allocations output)))
  (setf (model-allocations output) (remove allocation (model-allocations output))))

(defun prepare-model-output (output)
  "Do the next step of preparing a buffer, however small, and without delay."
  (let ((clim3-sdl::*preparation-time* 0)
        (clim3-sdl::*preparation-step* 5)
        (clim3-sdl::*tolerated-stale-count* 0)
        (clim3-sdl::*quiet-time* -1000000)
        (count (length (model-live output))))
    (prog1 (clim3-sdl::prepare output)
      (holds (<= (length (model-live output))
                 (max count clim3-sdl::*buffers-per-window*))))))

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
           (update-model-screen output pixels)
           (setf (model-given output) pixels)
           (holds (null (first-difference (model-screen output) pixels)))))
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

(defun changed-pixels (pixels number left top width height)
  "A copy of PIXELS with other values in an area, and the area."
  (destructuring-bind (rows columns) (array-dimensions pixels)
    (let* ((copy (alexandria:copy-array pixels))
           (left (mod left columns))
           (top (mod top rows))
           (right (min columns (+ left width)))
           (bottom (min rows (+ top height)))
           (other (numbered-pixels number columns rows)))
      (loop for row from top below bottom
            do (loop for column from left below right
                     do (setf (aref copy row column) (aref other row column))))
      (values copy (list left top right bottom)))))

(defun apply-buffer-operation (output operation number)
  "Return the pixels if OPERATION presents some."
  (destructuring-bind (kind &optional a b c d) operation
    (ecase kind
      (:change
       (if (null (model-latest output))
           nil
           (multiple-value-bind (pixels area)
               (changed-pixels (model-latest output) number a b c d)
             (clim3-sdl::show-pixels output pixels (list area))
             (setf (model-latest output) pixels))))
      (:present
       (destructuring-bind (width height) (model-size output)
         (let ((pixels (numbered-pixels number (max 1 (+ width a)) (max 1 (+ height b)))))
           (clim3-sdl::show-pixels output pixels)
           (setf (model-latest output) pixels))))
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
      (:prepare (loop repeat a do (prepare-model-output output)) nil)
      (:release (deliver-model-release output a) nil))))

(defun buffer-operation-p (operation)
  (and (consp operation)
       (case (first operation)
         (:present (and (= (length operation) 3) (every #'integerp (rest operation))))
         (:change (and (= (length operation) 5)
                       (every (lambda (number) (typep number '(integer 0)))
                              (rest operation))))
         (:resize (and (= (length operation) 3)
                       (every (lambda (size) (typep size '(integer 1))) (rest operation))))
         ((:release :prepare) (typep (second operation) '(integer 0)))
         ((:expose :hide :notice :show :frame) (null (rest operation))))))

(define-generator gen-buffer-operation () #'buffer-operation-p
  (frequency
   (3 (tuple :present (gen-integer-in 0 0) (gen-integer-in 0 0)))
   (8 (tuple :change (gen-integer-in 0 8) (gen-integer-in 0 8)
             (gen-integer-in 1 3) (gen-integer-in 1 3)))
   (1 (tuple :present (gen-integer-in -2 2) (gen-integer-in -2 2)))
   (2 (tuple :resize (gen-integer-in 1 9) (gen-integer-in 1 9)))
   (1 (tuple :expose))
   (1 (tuple :hide))
   (1 (tuple :notice))
   (2 (tuple :show))
   (6 (tuple :frame))
   (4 (tuple :release (gen-natural)))
   (6 (tuple :prepare (gen-integer-in 1 4)))))

(defun check-model-output (output)
  ;; Nobody writes to what the window system reads.
  (loop for (buffer . pixels) in (model-held output)
        do (holds (null (first-difference (buffer-pixels buffer) pixels))))
  (holds (<= (length (model-live output))
             (+ 3 clim3-sdl::+maximum-busy-buffers+)))
  (when (and (model-hidden-p output) (not (model-notice-p output)))
    (holds (null (model-allocations output)))
    (holds (subsetp (model-live output)
                    (list* (clim3-sdl::shown output) (clim3-sdl::contents output)
                           (mapcar #'car (model-held output))))))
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
    (holds (null (model-allocations output)))
    (holds (null (model-live output)))))

;;; Once everything has been prepared, a change costs as much as it changes, also
;;; if the window system keeps two buffers.
(defproperty buffers.a-change-of-a-prepared-window-is-cheap
    ((operations (list (gen-buffer-operation)))
     (changes (list (tuple (gen-integer-in 0 8) (gen-integer-in 0 8)
                           (gen-integer-in 1 2) (gen-integer-in 1 2) (gen-boolean))
                    :min-length 1 :max-length 6)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil)))
    (unwind-protect
         (flet ((be-idle ()
                  (deliver-model-frame output)
                  (loop while (rest (model-held output))
                        do (deliver-model-release output 1))
                  (loop repeat 200 while (prepare-model-output output))
                  (holds (null (prepare-model-output output)))))
           (loop for operation in operations
                 for number from 0
                 do (apply-buffer-operation output operation number))
           (apply-buffer-operation output '(:show) 0)
           (deliver-model-notice output)
           (apply-buffer-operation output '(:present 0 0) 90)
           (dotimes (i 3) (be-idle))
           (loop for (left top width height frame-p) in changes
                 for number from 100
                 do (when frame-p (deliver-model-frame output))
                    (loop while (cddr (model-held output))
                          do (deliver-model-release output 2))
                    (loop repeat 200 while (prepare-model-output output))
                    (let ((before (clim3-sdl::copy-count output))
                          (live (length (model-live output))))
                      (apply-buffer-operation
                       output (list :change left top width height) number)
                      (check-model-output output)
                      (holds (<= (- (clim3-sdl::copy-count output) before) 4))
                      (holds (= live (length (model-live output)))))))
      (clim3-sdl::free-all-buffers output))))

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
