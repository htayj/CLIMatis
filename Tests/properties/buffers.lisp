(cl:in-package #:clim3-properties)

;;; Properties of the outputs of the SDL backend that hand over buffers, with a
;;; window system that the test controls. No display is needed. The window system
;;; takes only those pixels from a buffer that it is told have changed.

;;; The memory of a buffer has room for any size, and what is behind the pixels
;;; must stay as it is.
(defparameter *model-capacity* 400)
(defparameter *canary* #xdeadbeef)

;;; Every so many attempts to use memory again fail, or none if this is NIL.
(defvar *refusal-period* nil)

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
   (latest :initform nil :accessor model-latest)
   (patience :initform 0 :accessor model-patience)
   (reshape-count :initform 0 :accessor model-reshape-count)))

(defmethod clim3-sdl::size-patience ((output model-output))
  (model-patience output))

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

(defun make-model-buffer (pointer width height)
  (dotimes (index *model-capacity*)
    (setf (cffi:mem-aref pointer :uint32 index)
          (if (< index (* width height)) 7 *canary*)))
  (make-instance 'model-buffer :pointer pointer :width width :height height))

(defmethod clim3-sdl::allocate-buffer ((output model-output) width height)
  (holds (<= (* width height) *model-capacity*))
  (let ((buffer (make-model-buffer
                 (cffi:foreign-alloc :uint32 :count *model-capacity*) width height)))
    (push buffer (model-live output))
    buffer))

;;; The window system does not have the buffer, and nobody will read it again.
(defmethod clim3-sdl::reshape-buffer ((output model-output) buffer width height)
  (holds (member buffer (model-live output)))
  (holds (not (assoc buffer (model-held output))))
  (holds (not (eq buffer (clim3-sdl::shown output))))
  (incf (model-reshape-count output))
  (cond ((and *refusal-period*
              (zerop (mod (model-reshape-count output) *refusal-period*)))
         nil)
        (t
         (let ((new (make-model-buffer (clim3-sdl::pointer buffer) width height)))
           (setf (model-live output) (substitute new buffer (model-live output)))
           new))))

(defun check-canaries (output)
  (holds (= (length (model-live output))
            (length (remove-duplicates (model-live output)
                                       :key (lambda (buffer)
                                              (cffi:pointer-address
                                               (clim3-sdl::pointer buffer)))))))
  (dolist (buffer (model-live output))
    (loop for index from (* (clim3-sdl::buffer-width buffer)
                            (clim3-sdl::buffer-height buffer))
            below *model-capacity*
          do (holds (= (cffi:mem-aref (clim3-sdl::pointer buffer) :uint32 index)
                       *canary*)))))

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
  "PIXELS in the upper-left corner of a window, continued with the outermost ones."
  (let ((result (make-array (list height width) :element-type '(unsigned-byte 32))))
    (dotimes (row height result)
      (dotimes (column width)
        (setf (aref result row column)
              (aref pixels
                    (min row (1- (array-dimension pixels 0)))
                    (min column (1- (array-dimension pixels 1)))))))))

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
  (check-canaries output)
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

;;; Nothing but the bytes that are asked for is written, wherever they begin.
(defproperty buffers.a-copy-past-the-cache-is-exact
    ((size (gen-integer-in 0 1500)) (to (gen-integer-in 0 70)) (from (gen-integer-in 0 70)))
    (:suite :clim3.properties.buffers)
  (let ((count 1800))
    (cffi:with-foreign-objects ((source :uint8 count) (target :uint8 count))
      (dotimes (index count)
        (setf (cffi:mem-aref source :uint8 index) (mod (* 7 index) 251)
              (cffi:mem-aref target :uint8 index) 255))
      (clim3-sdl::copy-past-cache (cffi:inc-pointer target (+ 100 to))
                                  (cffi:inc-pointer source (+ 100 from)) size)
      (clim3-sdl::finish-copies)
      (dotimes (index count)
        (let ((place (- index 100 to)))
          (holds (= (cffi:mem-aref target :uint8 index)
                    (if (< -1 place size)
                        (cffi:mem-aref source :uint8 (+ 100 from place))
                        255))))))))

;;; Without one of these instructions the window system can see old pixels, which
;;; no other test would notice.
#+x86-64
(5am:def-test buffers.copies-past-the-cache-are-finished
    (:suite :clim3.properties.buffers)
  (let ((code (with-output-to-string (stream)
                (disassemble 'clim3-sdl::finish-copies :stream stream))))
    (5am:is (some (lambda (instruction) (search instruction code))
                  '("MFENCE" "SFENCE" "LOCK ")))))

;;; Whichever way it was copied, a buffer has the most recent pixels outside of
;;; its stale region.
(defproperty buffers.what-is-not-stale-is-the-newest
    ((operations (list (gen-buffer-operation))) (size (gen-integer-in 0 30)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil))
        (clim3-sdl::*past-cache-size* size))
    (unwind-protect
         (loop for operation in operations
               for number from 0
               do (apply-buffer-operation output operation number)
                  (check-model-output output)
                  (let ((contents (clim3-sdl::contents output))
                        (latest (model-latest output)))
                    (when latest
                      (holds (null (first-difference (buffer-pixels contents) latest)))
                      (dolist (buffer (model-live output))
                        (let ((region (clim3-sdl::stale-region buffer))
                              (pixels (buffer-pixels buffer)))
                          (when (and (listp region)
                                     (equal (array-dimensions pixels)
                                            (array-dimensions latest)))
                            (dotimes (row (array-dimension pixels 0))
                              (dotimes (column (array-dimension pixels 1))
                                (unless (loop for (left top right bottom) in region
                                                thereis (and (< (1- left) column right)
                                                             (< (1- top) row bottom)))
                                  (holds (= (aref pixels row column)
                                            (aref latest row column))))))))))))
      (clim3-sdl::free-all-buffers output))))

;;; Memory is used again, or not if that is refused, and nobody can see which.
(defproperty buffers.sizes-in-succession
    ((sizes (list (tuple (gen-integer-in 1 12) (gen-integer-in 1 12) (gen-integer-in 0 5))
                  :min-length 1 :max-length 12))
     (period (gen-member nil 1 2 3)) (limit (gen-member 0 20 1000)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil))
        (*refusal-period* period)
        (clim3-sdl::*past-cache-size* limit))
    (unwind-protect
         (loop for (width height action) in sizes
               for number from 0
               do (apply-buffer-operation output (list :resize width height) number)
                  (check-model-output output)
                  (apply-buffer-operation output '(:present 0 0) number)
                  (check-model-output output)
                  (when (logbitp 0 action) (deliver-model-frame output))
                  (when (logbitp 1 action) (deliver-model-release output 1))
                  (when (= action 5)
                    (loop repeat 200 while (prepare-model-output output)))
                  (check-model-output output)
                  (when (< (length (model-held output)) clim3-sdl::+maximum-busy-buffers+)
                    (deliver-model-frame output)
                    (holds (null (first-difference (model-screen output)
                                                   (model-latest output))))))
      (clim3-sdl::free-all-buffers output))
    (holds (null (model-live output)))))

;;; A window that changes its size again and again needs no new memory if the
;;; window system gives the buffers back.
(defproperty buffers.a-new-size-needs-no-new-memory
    ((sizes (list (tuple (gen-integer-in 1 12) (gen-integer-in 1 12)) :max-length 15)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil))
        (addresses '()))
    (flet ((show (width height number)
             (apply-buffer-operation output (list :resize width height) number)
             (apply-buffer-operation output '(:present 0 0) number)
             (deliver-model-frame output)
             (loop while (rest (model-held output))
                   do (deliver-model-release output 1))
             (dolist (buffer (model-live output))
               (pushnew (cffi:pointer-address (clim3-sdl::pointer buffer)) addresses))))
      (unwind-protect
           (progn
             (dotimes (number 4) (show (+ 3 number) 5 number))
             (let ((count (length addresses)))
               (loop for (width height) in sizes
                     for number from 4
                     do (show width height number))
               (holds (= (length addresses) count))
               (holds (<= count clim3-sdl::*buffers-per-window*))))
        (clim3-sdl::free-all-buffers output)))))

;;; A window system that keeps everything, or gives it back late, does not get more
;;; and more.
(defproperty buffers.new-sizes-without-a-release
    ((sizes (list (tuple (gen-integer-in 1 12) (gen-integer-in 1 12) (gen-integer-in 0 9))
                  :max-length 30))
     (period (gen-member nil 1 3)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (let ((output (make-instance 'model-output :window nil))
        (*refusal-period* period))
    (unwind-protect
         (loop for (width height event) in sizes
               for number from 0
               do (apply-buffer-operation output (list :resize width height) number)
                  (apply-buffer-operation output '(:present 0 0) number)
                  (case event
                    ((0 1 2 3) (deliver-model-frame output))
                    (4 (deliver-model-release output 0)))
                  (prepare-model-output output)
                  (check-canaries output)
                  (holds (<= (length (model-live output))
                             (1+ clim3-sdl::+maximum-busy-buffers+))))
      (clim3-sdl::free-all-buffers output))))

;;; The old pixels do not appear in a window with a new size unless the new ones
;;; take too long.
(defproperty buffers.a-new-size-waits-for-its-pixels
    ((width (gen-integer-in 1 9)) (height (gen-integer-in 1 9)) (late-p (gen-boolean))
     (other-size-p (gen-boolean)))
    (:suite :clim3.properties.buffers :cost :stateful)
  (when (and (= width 4) (= height 3))
    (discard))
  (let ((output (make-instance 'model-output :window nil)))
    (unwind-protect
         (progn
           (apply-buffer-operation output '(:present 0 0) 0)
           (deliver-model-frame output)
           (setf (model-patience output) 1000000)
           (let ((count (clim3-sdl::present-count output))
                 (old (model-latest output)))
             (apply-buffer-operation output (list :resize width height) 1)
             (holds (= (clim3-sdl::present-count output) count))
             (holds (plusp (clim3-sdl::prepare output)))
             (holds (= (clim3-sdl::present-count output) count))
             (cond (late-p
                    (setf (model-patience output) 0)
                    (clim3-sdl::prepare output)
                    (holds (= (clim3-sdl::present-count output) (1+ count)))
                    (holds (null (first-difference (model-screen output)
                                                   (resized-pixels old width height))))
                    ;; That is enough, however long the new ones take.
                    (dotimes (i 5)
                      (deliver-model-frame output)
                      (deliver-model-release output 1)
                      (clim3-sdl::advance output)
                      (clim3-sdl::prepare output))
                    (holds (= (clim3-sdl::present-count output) (1+ count))))
                   (t
                    ;; New pixels are shown even if they have the wrong size.
                    (apply-buffer-operation
                     output (if other-size-p '(:present 1 0) '(:present 0 0)) 2)
                    (holds (= (clim3-sdl::present-count output) (1+ count)))
                    (holds (null (first-difference
                                  (model-screen output)
                                  (resized-pixels (model-latest output) width height))))))))
      (clim3-sdl::free-all-buffers output))))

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

;;; Shared memory, with real files and mappings and without a window system

(define-condition planted-failure (error) ())

(defun open-memory-files ()
  "The number of memory files that this process has open."
  (count-if (lambda (link)
              (search "memfd:clim3"
                      (handler-case (sb-posix:readlink (namestring link))
                        (sb-posix:syscall-error () ""))))
            (directory "/proc/self/fd/*" :resolve-symlinks nil)))

(defun mapped-memory-files ()
  (count-if (lambda (line) (search "memfd:clim3" line))
            (uiop:read-file-lines "/proc/self/maps")))

(defun call-with-encapsulations (function encapsulations)
  "Call FUNCTION while each function that ENCAPSULATIONS names is replaced."
  (if (null encapsulations)
      (funcall function)
      (destructuring-bind ((name replacement) . others) encapsulations
        (sb-int:encapsulate name 'without-window-system replacement)
        (unwind-protect (call-with-encapsulations function others)
          (sb-int:unencapsulate name 'without-window-system)))))

(defproperty buffers.failed-allocations-leave-nothing
    ((width (gen-integer-in 1 5)) (height (gen-integer-in 1 5))
     (failing-step (gen-integer-in 0 14)))
    (:suite :clim3.properties.buffers :cost :stateful)
  "Whichever step fails, no file is closed twice, and no file, mapping, or object of
the window system remains."
  (let ((steps 0)
        (addresses 1000)
        (objects '())
        (files (open-memory-files))
        (mappings (mapped-memory-files))
        (listeners (hash-table-count clim3-sdl::*event-functions*))
        (output (make-instance 'clim3-sdl::shared-memory-output
                               :window nil :surface nil :waker (constantly nil)
                               :connection (make-instance 'clim3-sdl::connection
                                                          :display nil))))
    (labels ((note-step ()
               (when (= steps failing-step)
                 (incf steps)
                 (error 'planted-failure))
               (incf steps))
             (step-first (function &rest arguments)
               (note-step)
               (apply function arguments))
             (send (function proxy opcode arguments &key interface destroy-p
                    &allow-other-keys)
               (declare (ignore function opcode arguments))
               (cond (interface
                      (note-step)
                      (push (incf addresses) objects)
                      (cffi:make-pointer addresses))
                     (destroy-p
                      (holds (member (cffi:pointer-address proxy) objects))
                      (setf objects (remove (cffi:pointer-address proxy) objects)))))
             (add-listener (function &rest arguments)
               (declare (ignore function arguments))
               (note-step))
             (close-file (function descriptor)
               (let ((before (open-memory-files)))
                 (funcall function descriptor)
                 (holds (= (open-memory-files) (1- before))))))
      (setf (clim3-sdl::shm (clim3-sdl::connection output)) (cffi:make-pointer 1000))
      (call-with-encapsulations
       (lambda ()
         (let* ((clim3-sdl::*preparation-step* 2)
                (buffer (handler-case (clim3-sdl::make-buffer output width height)
                          (planted-failure () nil))))
           (classify (if buffer :allocated :failed))
           (holds (eq (null buffer) (< failing-step steps)))
           (holds (= (open-memory-files) (if buffer (1+ files) files)))
           (when buffer
             (holds (= (mapped-memory-files) (1+ mappings)))
             ;; The buffer and the pool.
             (holds (= (length objects) 2)))
           (clim3-sdl::free-all-buffers output)
           (holds (= (open-memory-files) files))
           (holds (= (mapped-memory-files) mappings))
           (holds (null objects))
           (holds (= (hash-table-count clim3-sdl::*event-functions*) listeners))))
       `((clim3-sdl::open-memory-file ,#'step-first)
         (clim3-sdl::extend-memory-file ,#'step-first)
         (clim3-sdl::lengthen-memory-file ,#'step-first)
         (clim3-sdl::seal-memory-file ,#'step-first)
         (clim3-sdl::map-memory ,#'step-first)
         (clim3-sdl::send-request ,#'send)
         (clim3-sdl::wl-proxy-add-listener ,#'add-listener)
         (clim3-sdl::close-memory-file ,#'close-file))))))

(defun call-without-window-system (function encapsulations)
  "Call FUNCTION with an output that uses real memory files and no window system."
  (let ((addresses 1000)
        (files (open-memory-files))
        (mappings (mapped-memory-files))
        (output (make-instance 'clim3-sdl::shared-memory-output
                               :window nil :surface nil :waker (constantly nil)
                               :connection (make-instance 'clim3-sdl::connection
                                                          :display nil))))
    (setf (clim3-sdl::shm (clim3-sdl::connection output)) (cffi:make-pointer 1000))
    (call-with-encapsulations
     (lambda ()
       (unwind-protect (funcall function output)
         (clim3-sdl::free-all-buffers output)))
     (append encapsulations
             `((clim3-sdl::send-request
                ,(lambda (function proxy opcode arguments &key interface &allow-other-keys)
                   (declare (ignore function proxy opcode arguments))
                   (when interface (cffi:make-pointer (incf addresses)))))
               (clim3-sdl::wl-proxy-add-listener ,(constantly 0)))))
    (holds (= (open-memory-files) files))
    (holds (= (mapped-memory-files) mappings))))

(defun fill-shared-buffer (buffer value)
  "Use all of BUFFER. Without memory behind it, this is an error."
  (let ((count (* (clim3-sdl::buffer-width buffer) (clim3-sdl::buffer-height buffer))))
    (dotimes (index count)
      (setf (cffi:mem-aref (clim3-sdl::pointer buffer) :uint32 index) (+ value index)))
    (dotimes (index count)
      (holds (= (cffi:mem-aref (clim3-sdl::pointer buffer) :uint32 index)
                (+ value index))))))

(defun release-all-spare-memory (buffer)
  (loop repeat 1000
        while (clim3-sdl::spare-memory-p buffer)
        do (clim3-sdl::release-spare-memory buffer))
  (holds (not (clim3-sdl::spare-memory-p buffer))))

(defproperty buffers.shared-memory-is-used-again
    ((sizes (list (tuple (gen-integer-in 1 130) (gen-integer-in 1 130) (gen-boolean))
                  :min-length 1 :max-length 10))
     (refused (gen-member nil :lengthen :map :pool :punch :limit)))
    (:suite :clim3.properties.buffers :cost :stateful)
  "Whatever the system refuses, each size gets a buffer all of which can be used."
  (labels ((refuse (function &rest arguments)
             (declare (ignore function arguments))
             (error 'clim3-sdl::sdl-error :message "refused"))
           (refuse-first (function)
             (let ((first-p t))
               (lambda (original &rest arguments)
                 (if (shiftf first-p nil)
                     (funcall function original)
                     (apply original arguments))))))
    (call-without-window-system
     (lambda (output)
       (let ((buffer nil) (largest 0))
         (loop for (width height release-p) in sizes
               for number from 1
               do (let* ((size (* 4 width height)) ; mallet:suppress needless-let* -- the order matters
                         (memory (if buffer (clim3-sdl::memory buffer) nil))
                         (new (if buffer
                                  (clim3-sdl::reshape-buffer output buffer width height)
                                  nil)))
                    (when buffer
                      (holds (eq (null new) (> size (clim3-sdl::capacity memory)))))
                    (cond (new
                           (holds (eq (clim3-sdl::memory new) memory))
                           (setf (clim3-sdl::buffers output)
                                 (substitute new buffer (clim3-sdl::buffers output))))
                          (t
                           (when buffer (fill-shared-buffer buffer 5))
                           (setf new (clim3-sdl::make-buffer output width height))))
                    (setf buffer new)
                    (classify (if (> (clim3-sdl::capacity (clim3-sdl::memory buffer)) size)
                                  :spacious :exact))
                    (fill-shared-buffer buffer (* 1000 number))
                    ;; There is no more memory than some size has needed.
                    (setf largest (max largest size))
                    (holds (<= (clim3-sdl::byte-count (clim3-sdl::memory buffer)) largest))
                    (when release-p
                      (release-all-spare-memory buffer)
                      (unless (eq refused :punch)
                        (holds (< (clim3-sdl::byte-count (clim3-sdl::memory buffer))
                                  (+ size clim3-sdl::+page-size+))))
                      (fill-shared-buffer buffer (* 2000 number)))))))
     (ecase refused
       ((nil) '())
       (:lengthen `((clim3-sdl::lengthen-memory-file ,#'refuse)))
       (:map `((clim3-sdl::map-memory ,(refuse-first #'refuse))))
       (:pool `((clim3-sdl::send-request ,(refuse-first #'refuse))))
       (:punch `((clim3-sdl::punch-memory-file ,(constantly nil))))
       (:limit `((clim3-sdl::file-size-limit ,(constantly 100))))))))

;;; A process that exceeds the limit would not survive.
(defproperty buffers.files-stay-below-the-limit
    ((size (gen-integer-in 1 100000)) (limit (gen-integer-in 1 200000)))
    (:suite :clim3.properties.buffers)
  (call-with-encapsulations
   (lambda ()
     (let ((capacity (clim3-sdl::shared-memory-capacity size)))
       (holds (>= capacity size))
       (holds (or (= capacity size) (<= capacity limit)))))
   `((clim3-sdl::file-size-limit ,(constantly limit)))))
