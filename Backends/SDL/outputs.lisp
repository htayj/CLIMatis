(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Outputs.
;;;
;;; An output shows pixels in a window of SDL.  Only the driver thread
;;; calls the functions in this file.

(defclass output ()
  (;; A pointer to the SDL window.
   (%window :initarg :window :reader window)
   (%present-count :initform 0 :accessor present-count)
   ;; The number of pixels that were copied in order to be shown.
   (%copy-count :initform 0 :accessor copy-count)))

;;; Show PIXEL-ARRAY in the upper-left corner of the window.  If DAMAGE is
;;; not :EVERYTHING, then it is a list of areas, and only pixels inside them
;;; are different from those of the previous call, which had an array of the
;;; same size.
(defgeneric show-pixels (output pixel-array &optional damage))

;;; Show the most recent pixels again, because the window system asks for
;;; it or because the window has a different size.
(defgeneric refresh (output))

;;; Do what was not possible earlier.
(defgeneric advance (output))

(defmethod advance (output)
  nil)

;;; Return true if the window shows the most recent pixels.
(defgeneric settled-p (output))

(defmethod settled-p (output)
  t)

;;; Make what comes next faster, for about as long as *PREPARATION-TIME*.
;;; The driver calls this function when there is nothing else to do.  Return
;;; the number of seconds after which it is to be called again, or NIL if
;;; that is not necessary until something is shown.
(defgeneric prepare (output))

(defmethod prepare (output)
  nil)

;;; SDL has hidden the window.
(defgeneric note-hidden (output))

(defmethod note-hidden (output)
  nil)

;;; Return the pixels that the window system was given, as an array of the
;;; same kind as the arrays that are presented.
(defgeneric read-output-pixels (output))

;;; Destroy the output and its window.
(defgeneric destroy-output (output))

;;; Release what SDL does not release when it ends.
(defgeneric abandon-output (output))

(defmethod abandon-output (output)
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The size and the scale of a window.
;;;
;;; SDL counts in points, except for the pixels of a window.  The size of
;;; a window in points does not depend on the display, and the positions
;;; of the pointer are in points, too.

(defun window-size (window)
  (cffi:with-foreign-objects ((width :int) (height :int))
    (unless (sdl-get-window-size window width height)
      (sdl-failure "SDL_GetWindowSize"))
    (values (cffi:mem-ref width :int) (cffi:mem-ref height :int))))

(defun window-pixel-size (window)
  (cffi:with-foreign-objects ((width :int) (height :int))
    (unless (sdl-get-window-size-in-pixels window width height)
      (sdl-failure "SDL_GetWindowSizeInPixels"))
    (values (max 1 (cffi:mem-ref width :int))
	    (max 1 (cffi:mem-ref height :int)))))

;;; A Wayland compositor gives the scale as a multiple of 1/120.
(defparameter *scale-denominators*
  (loop for i from 1 to 120
	when (zerop (mod 120 i))
	  collect i))

;;; Return the scale of a window with the given sizes in points and in
;;; pixels.  SDL has rounded the size in pixels, so the quotient of the two
;;; sizes is not the scale.  The result is the simplest scale that gives
;;; that size.  It is the only one unless the window is very small.
(defun pixel-scale (width height pixel-width pixel-height)
  (if (or (zerop width) (zerop height))
      1
      (let ((low (max (/ (- pixel-width 1/2) width)
		      (/ (- pixel-height 1/2) height)))
	    (high (min (/ (+ pixel-width 1/2) width)
		       (/ (+ pixel-height 1/2) height))))
	(or (loop for denominator in *scale-denominators*
		  for scale = (/ (ceiling (* low denominator)) denominator)
		  when (<= scale high)
		    return scale)
	    (if (> width height)
		(/ pixel-width width)
		(/ pixel-height height))))))

;;; Return the pixel that contains the position X, Y in points.
(defun pixel-position (x y width height pixel-width pixel-height)
  (values (floor (* (rational x) pixel-width) (max 1 width))
	  (floor (* (rational y) pixel-height) (max 1 height))))

(defun window-pixel-scale (window)
  (multiple-value-call #'pixel-scale
    (window-size window) (window-pixel-size window)))

(defun make-pixel-array (width height)
  (make-array (list height width) :element-type '(unsigned-byte 32)))

;;; Copy rows of pixels from memory to a new pixel array.
(defun pixels-at (pointer width height pitch)
  (let ((result (make-pixel-array width height)))
    (dotimes (row height result)
      (dotimes (column width)
	(setf (aref result row column)
	      (logand #xffffff
		      (cffi:mem-ref pointer :uint32
				    (+ (* row pitch) (* 4 column)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; An output that uses a renderer of SDL.  On Wayland, SDL has only
;;; renderers that use OpenGL or Vulkan.

(defconstant +pixel-format-xrgb8888+ #x16161804)
(defconstant +texture-access-streaming+ 1)

(defclass renderer-output (output)
  ((%renderer :initarg :renderer :reader renderer)
   (%texture :initform nil :accessor texture)
   (%texture-width :initform 0 :accessor texture-width)
   (%texture-height :initform 0 :accessor texture-height)))

(defun make-renderer-output (window)
  (let ((renderer (sdl-create-renderer window (cffi:null-pointer))))
    (when (cffi:null-pointer-p renderer)
      (sdl-failure "SDL_CreateRenderer"))
    ;; We never want to wait for the display in order to present.
    (sdl-set-render-vsync renderer 0)
    (make-instance 'renderer-output :window window :renderer renderer)))

(defun destroy-texture (output)
  (unless (null (texture output))
    (sdl-destroy-texture (texture output))
    (setf (texture output) nil
	  (texture-width output) 0
	  (texture-height output) 0)))

(defmethod destroy-output ((output renderer-output))
  (destroy-texture output)
  (sdl-destroy-renderer (renderer output))
  (sdl-destroy-window (window output)))

;;; Draw the texture of the window, without presenting the result.
(defun draw-texture (output)
  (let ((renderer (renderer output)))
    (sdl-set-render-draw-color renderer 255 255 255 255)
    (sdl-render-clear renderer)
    (unless (null (texture output))
      ;; The texture is drawn at its own size, in the upper-left
      ;; corner of the window.  While the window is being resized,
      ;; the two sizes can differ.
      (cffi:with-foreign-object (rectangle :float 4)
	(setf (cffi:mem-aref rectangle :float 0) 0f0
	      (cffi:mem-aref rectangle :float 1) 0f0
	      (cffi:mem-aref rectangle :float 2)
	      (float (texture-width output) 1f0)
	      (cffi:mem-aref rectangle :float 3)
	      (float (texture-height output) 1f0))
	(sdl-render-texture renderer (texture output)
			    (cffi:null-pointer) rectangle)))))

(defmethod refresh ((output renderer-output))
  (draw-texture output)
  (sdl-render-present (renderer output))
  (incf (present-count output)))

(defmethod show-pixels
    ((output renderer-output) pixel-array &optional damage)
  (declare (ignore damage))
  (let ((height (array-dimension pixel-array 0))
	(width (array-dimension pixel-array 1)))
    (unless (and (not (null (texture output)))
		 (= width (texture-width output))
		 (= height (texture-height output)))
      (destroy-texture output)
      (let ((texture (sdl-create-texture (renderer output)
					 +pixel-format-xrgb8888+
					 +texture-access-streaming+
					 width height)))
	(when (cffi:null-pointer-p texture)
	  (sdl-failure "SDL_CreateTexture"))
	(setf (texture output) texture
	      (texture-width output) width
	      (texture-height output) height)))
    (cffi:with-pointer-to-vector-data
	(pixels (sb-ext:array-storage-vector pixel-array))
      (unless (sdl-update-texture (texture output)
				  (cffi:null-pointer) pixels (* 4 width))
	(sdl-failure "SDL_UpdateTexture")))
    (refresh output)))

(defmethod read-output-pixels ((output renderer-output))
  (draw-texture output)
  (let ((surface (sdl-render-read-pixels (renderer output)
					 (cffi:null-pointer))))
    (when (cffi:null-pointer-p surface)
      (sdl-failure "SDL_RenderReadPixels"))
    (let ((converted (sdl-convert-surface surface +pixel-format-xrgb8888+)))
      (sdl-destroy-surface surface)
      (when (cffi:null-pointer-p converted)
	(sdl-failure "SDL_ConvertSurface"))
      (unwind-protect
	   (pixels-at (cffi:mem-ref converted :pointer 24)
		      (cffi:mem-ref converted :int 8)
		      (cffi:mem-ref converted :int 12)
		      (cffi:mem-ref converted :int 16))
	(sdl-destroy-surface converted)
	(sdl-render-present (renderer output))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; An output that hands over buffers of pixels.
;;;
;;; The window system reads a buffer from the time it is handed over
;;; until it releases it, and nobody may write to it meanwhile.  When the
;;; window system wants another frame, it says so.  Until then, new
;;; pixels replace the ones that wait, so the most recent ones are always
;;; the next to be shown, and nobody waits for the window system.
;;;
;;; This part does not know about Wayland, so that it can be tested with
;;; a window system that the test controls.

(defclass buffer ()
  ((%pointer :initarg :pointer :reader pointer)
   (%width :initarg :width :reader buffer-width)
   (%height :initarg :height :reader buffer-height)
   ;; True from the time the buffer is handed over until it is released.
   (%busy-p :initform nil :accessor busy-p)
   ;; The number of pixels, from the start, for which the memory has been
   ;; used.  The first use of a page takes longer than the later ones.
   (%touched-count :initform 0 :accessor touched-count)
   ;; The region in which the pixels of the buffer can be different from the
   ;; most recent ones, or :EVERYTHING.
   (%stale-region :initform :everything :accessor stale-region)))

(defclass buffered-output (output)
  ((%buffers :initform '() :accessor buffers)
   ;; The buffer with the most recent pixels.  It is as large as the
   ;; pixel array was, which is not always as large as the window.
   (%contents :initform nil :accessor contents)
   ;; The buffer that was handed over most recently.
   (%shown :initform nil :accessor shown)
   ;; True if the window shows the pixels of CONTENTS.
   (%current-p :initform nil :accessor current-p)
   ;; The region in which what the window shows can be different from the
   ;; most recent pixels, or :EVERYTHING.
   (%changed-region :initform :everything :accessor changed-region)
   ;; True if something must be handed over.
   (%due-p :initform nil :accessor due-p)
   ;; True if the window system has not asked for another frame yet.
   (%frame-pending-p :initform nil :accessor frame-pending-p)
   ;; An allocation that has been started, or NIL.
   (%allocation :initform nil :accessor allocation)
   ;; When the pixels had another size than before, when most of them
   ;; changed, and whether that had also happened just before.
   (%size-time :initform 0 :accessor size-time)
   (%change-time :initform 0 :accessor change-time)
   (%restless-p :initform nil :accessor restless-p)
   ;; When the window got the first of the sizes for which there are no new
   ;; pixels yet, or NIL.
   (%waiting-since :initform nil :accessor waiting-since)
   ;; False if there was not enough memory.
   (%preparing-p :initform t :accessor preparing-p)))

;;; Return a new buffer.  Its pixels can be anything.
(defgeneric allocate-buffer (output width height))

;;; A buffer can also be allocated in several steps, so that nothing else has
;;; to wait for all of the memory.
(defclass allocation ()
  ((%width :initarg :width :reader allocation-width)
   (%height :initarg :height :reader allocation-height)))

(defgeneric start-allocation (output width height))

(defmethod start-allocation (output width height)
  (make-instance 'allocation :width width :height height))

;;; Do the next step, and return the buffer if it was the last one, and NIL
;;; otherwise.
(defgeneric continue-allocation (output allocation))

(defmethod continue-allocation (output allocation)
  (allocate-buffer output
		   (allocation-width allocation) (allocation-height allocation)))

;;; Release what ALLOCATION has got so far.
(defgeneric cancel-allocation (output allocation))

(defmethod cancel-allocation (output allocation)
  (declare (ignore output allocation))
  nil)

(defgeneric free-buffer (output buffer))

;;; Return a new buffer that has the memory of BUFFER, which is gone then, or
;;; NIL if that is not possible, in which case BUFFER is as before.
(defgeneric reshape-buffer (output buffer width height))

(defmethod reshape-buffer (output buffer width height)
  (declare (ignore output buffer width height))
  nil)

;;; Return true if BUFFER has more memory than its pixels need.
(defgeneric spare-memory-p (buffer))

(defmethod spare-memory-p (buffer)
  (declare (ignore buffer))
  nil)

;;; Give some of the memory back that BUFFER does not need.
(defgeneric release-spare-memory (buffer))

;;; Return the width and the height that a buffer must have.
(defgeneric output-size (output))

;;; Return true if the window can be given a buffer.
(defgeneric mapped-p (output))

;;; Give BUFFER to the window system, or only what else has changed if
;;; BUFFER is NIL, and ask to be told when to do that again.  The window
;;; system need not look at what is outside of CHANGED-REGION.
(defgeneric hand-over (output buffer))

;;; The number of buffers that the window system can have.  Usually it has
;;; one, or two for a short time.
(defconstant +maximum-busy-buffers+ 3)

;;; The number of buffers that a window has if it has not got too many busy
;;; ones.
(defparameter *buffers-per-window* 3)

(defun buffer-size-p (buffer width height)
  (and (= (buffer-width buffer) width)
       (= (buffer-height buffer) height)))

(defun allocation-size-p (allocation width height)
  (and (= (allocation-width allocation) width)
       (= (allocation-height allocation) height)))

(defun forget-allocation (output)
  (unless (null (allocation output))
    (cancel-allocation output (shiftf (allocation output) nil))))

;;; Do the next step of an allocation, and return the new buffer if it is
;;; there.  If an error is signaled, then the allocation is over.
(defun advance-allocation (output)
  (let* ((allocation (shiftf (allocation output) nil))
	 (done-p nil)
	 (buffer (unwind-protect
		      (prog1 (continue-allocation output allocation)
			(setf done-p t))
		   (unless done-p
		     (cancel-allocation output allocation)))))
    (if (null buffer)
	(setf (allocation output) allocation)
	(push buffer (buffers output)))
    buffer))

(defun make-buffer (output width height)
  (unless (and (not (null (allocation output)))
	       (allocation-size-p (allocation output) width height))
    (forget-allocation output)
    (setf (allocation output) (start-allocation output width height)))
  (loop thereis (advance-allocation output)))

;;; Return the number of pixels that BUFFER does not have yet.
(defun stale-count (buffer)
  (if (eq (stale-region buffer) :everything)
      (* (buffer-width buffer) (buffer-height buffer))
      (reduce #'+ (stale-region buffer) :key #'clim3-framebuffer:area-size)))

;;; Return the buffers that can be written to.  The buffer that was handed
;;; over most recently is left alone even if it was released, because
;;; READ-OUTPUT-PIXELS reads it.
(defun writable-buffers (output width height &optional kept)
  (remove-if-not (lambda (buffer)
		   (and (not (busy-p buffer))
			(not (eq buffer (shown output)))
			(not (eq buffer kept))
			(buffer-size-p buffer width height)))
		 (buffers output)))

;;; Return a buffer that nobody needs and that has another size.
(defun outgrown-buffer (output width height &optional kept)
  (find-if-not (lambda (buffer)
		 (or (busy-p buffer)
		     (eq buffer (shown output))
		     (eq buffer kept)
		     (buffer-size-p buffer width height)))
	       (buffers output)))

;;; Give the memory of a buffer that nobody needs to a new one, and return
;;; that, or NIL if there is none.
(defun reuse-buffer (output width height &optional kept)
  (let* ((old (outgrown-buffer output width height kept))
	 (new (if (null old) nil (reshape-buffer output old width height))))
    (unless (null new)
      (setf (buffers output) (substitute new old (buffers output)))
      (when (eq old (contents output))
	(setf (contents output) nil)))
    new))

;;; Return the writable buffer that needs the fewest pixels.
(defun writable-buffer (output width height &optional kept)
  (let ((buffers (writable-buffers output width height kept)))
    (if (null buffers)
	(or (reuse-buffer output width height kept)
	    (make-buffer output width height))
	(reduce (lambda (buffer1 buffer2)
		  (if (<= (stale-count buffer1) (stale-count buffer2))
		      buffer1
		      buffer2))
		buffers))))

(defun discard-buffer (output buffer)
  (setf (buffers output) (remove buffer (buffers output)))
  (free-buffer output buffer))

;;; Free the buffers that are not going to be used again.  A window that is
;;; hidden does not need any but the ones that show something.  The memory of a
;;; few buffers with another size can be used for the next ones.
(defun free-old-buffers (output)
  (multiple-value-bind (width height) (output-size output)
    (unless (or (null (allocation output))
		(and (mapped-p output)
		     (allocation-size-p (allocation output) width height)))
      (forget-allocation output))
    (loop with mapped-p = (mapped-p output)
	  for buffer in (buffers output)
	  unless (or (busy-p buffer)
		     (eq buffer (shown output))
		     (eq buffer (contents output))
		     (and mapped-p
			  (or (buffer-size-p buffer width height)
			      (<= (length (buffers output))
				  *buffers-per-window*))))
	    do (discard-buffer output buffer))))

(defun free-all-buffers (output)
  (forget-allocation output)
  (loop until (null (buffers output))
	do (free-buffer output (pop (buffers output))))
  (setf (contents output) nil
	(shown output) nil))

;;; Give COUNT pixels the value of the one before them, which is at POINTER.
(defun repeat-pixel (pointer count)
  (declare (type (unsigned-byte 31) count))
  (let ((value (cffi:mem-ref pointer :uint32)))
    (loop for index of-type (unsigned-byte 32) from 1 to count
	  do (setf (cffi:mem-aref pointer :uint32 index) value))))

;;; Copy as much of WIDTH by HEIGHT pixels as BUFFER has room for.  Continue
;;; each row with its last pixel, and repeat the last row, where BUFFER is
;;; larger.  While a window is resized quickly, this is often seen for a
;;; moment, and a background that is the same everywhere then has no edge.
(defun fill-buffer (buffer pixels width height)
  (let* ((buffer-width (buffer-width buffer))
	 (buffer-height (buffer-height buffer))
	 (rows (min height buffer-height))
	 (columns (min width buffer-width)))
    (flet ((place (row column)
	     (cffi:inc-pointer (pointer buffer)
			       (* 4 (+ (* row buffer-width) column))))
	   (copy (to from size)
	     (if (>= (* rows columns) *past-cache-size*)
		 (copy-past-cache to from size)
		 (copy-memory to from size))))
      (if (= width buffer-width)
	  (copy (pointer buffer) pixels (* 4 width rows))
	  (dotimes (row rows)
	    (copy (place row 0)
		  (cffi:inc-pointer pixels (* 4 row width))
		  (* 4 columns))
	    (when (< columns buffer-width)
	      (repeat-pixel (place row (1- columns)) (- buffer-width columns)))))
      (loop for row from rows below buffer-height
	    do (copy-memory (place row 0) (place (1- rows) 0) (* 4 buffer-width)))
      (finish-copies))))

;;; Return a region that contains DAMAGE and REGION.
(defun extend-region (region damage)
  (cond ((or (eq region :everything) (eq damage :everything))
	 :everything)
	(t
	 (dolist (area damage region)
	   (setf region (clim3-framebuffer:add-area area region))))))

;;; Copy the pixels in REGION to BUFFER, which has the same size as PIXELS.
(defun copy-region (buffer pixels region)
  (let* ((width (buffer-width buffer))
	 (past-cache-p (>= (reduce #'+ region :key #'clim3-framebuffer:area-size)
			   *past-cache-size*)))
    (loop for (hstart vstart hend vend) in region
	  do (loop for row from vstart below vend
		   for offset = (* 4 (+ (* row width) hstart))
		   for to = (cffi:inc-pointer (pointer buffer) offset)
		   for from = (cffi:inc-pointer pixels offset)
		   for size = (* 4 (- hend hstart))
		   do (if past-cache-p
			  (copy-past-cache to from size)
			  (copy-memory to from size))))
    (when past-cache-p
      (finish-copies))))

;;; There are several buffers, so the one that is used can be older than
;;; the previous pixels.  It gets everything that has changed since it was
;;; written to.
(defmethod show-pixels ((output buffered-output) pixel-array
			&optional (damage :everything))
  (destructuring-bind (height width) (array-dimensions pixel-array)
    (note-show output width height damage)
    (let ((buffer (writable-buffer output width height)))
      (loop for buffer in (buffers output)
	    do (setf (stale-region buffer)
		     (extend-region (stale-region buffer) damage)))
      (setf (changed-region output)
	    (extend-region (changed-region output) damage))
      (cffi:with-pointer-to-vector-data
	  (pixels (sb-ext:array-storage-vector pixel-array))
	(cond ((eq (stale-region buffer) :everything)
	       (incf (copy-count output) (* width height))
	       (fill-buffer buffer pixels width height))
	      (t
	       (incf (copy-count output)
		     (reduce #'+ (stale-region buffer)
			     :key #'clim3-framebuffer:area-size))
	       (copy-region buffer pixels (stale-region buffer)))))
      (setf (stale-region buffer) '()
	    (touched-count buffer) (* width height)
	    (contents output) buffer
	    (current-p output) nil
	    (due-p output) t)))
  (advance output))

(defmethod refresh ((output buffered-output))
  (unless (null (contents output))
    (setf (due-p output) t)
    (advance output)))

(defmethod settled-p ((output buffered-output))
  (not (due-p output)))

;;; The window system does not ask for a frame of a window that it does not
;;; have any more, and it has none of our buffers when the window comes
;;; back.
(defmethod note-hidden ((output buffered-output))
  (setf (frame-pending-p output) nil
	(current-p output) nil
	(changed-region output) :everything)
  (refresh output))

(defun note-frame (output)
  (setf (frame-pending-p output) nil))

(defun note-release (output buffer)
  (declare (ignore output))
  (setf (busy-p buffer) nil))

;;; Return a buffer that has the size of the window, that shows the most
;;; recent pixels, and that the window system does not have.
(defun buffer-to-hand-over (output)
  (let ((contents (contents output)))
    (multiple-value-bind (width height) (output-size output)
      (if (and (not (busy-p contents)) (buffer-size-p contents width height))
	  contents
	  (let ((buffer (writable-buffer output width height contents)))
	    (incf (copy-count output) (* width height))
	    (fill-buffer buffer (pointer contents)
			 (buffer-width contents) (buffer-height contents))
	    (setf (touched-count buffer) (* width height))
	    (setf (stale-region buffer)
		  (if (buffer-size-p contents width height) '() :everything))
	    buffer)))))

(defun contents-size-p (output)
  (multiple-value-call #'buffer-size-p (contents output) (output-size output)))

(defun shown-size-p (output)
  (multiple-value-call #'buffer-size-p (shown output) (output-size output)))

;;; A buffer with a new size does not wait for the window system to ask for
;;; a frame.  The window system can itself be waiting for that buffer, and
;;; when it does not get one, it gives the window the old size again.
(defun frame-awaited-p (output)
  (and (frame-pending-p output)
       (shown-size-p output)))

;;; How long the window system waits for the new pixels of a window that has
;;; changed its size, in seconds.  Then it gets the old ones, because the
;;; client can be busy for any time.
(defparameter *size-patience* 1/20)

(defgeneric size-patience (output))

(defmethod size-patience (output)
  (declare (ignore output))
  *size-patience*)

;;; Return the number of seconds that are left for the new pixels to come, or
;;; NIL if there is nothing to wait for.  Pixels that have not been shown are
;;; new, even if the window has yet another size meanwhile.
(defun remaining-patience (output)
  (cond ((or (not (current-p output))
	     (null (contents output))
	     (contents-size-p output))
	 (setf (waiting-since output) nil))
	(t
	 (when (null (waiting-since output))
	   (setf (waiting-since output) (seconds)))
	 (let ((remaining (- (+ (waiting-since output) (size-patience output))
			     (seconds))))
	   (if (plusp remaining) remaining nil)))))

(defmethod advance ((output buffered-output))
  (when (and (due-p output)
	     (not (frame-awaited-p output))
	     (mapped-p output)
	     (null (remaining-patience output)))
    (cond ((and (current-p output) (shown-size-p output))
	   (hand-over output nil)
	   (setf (frame-pending-p output) t
		 (due-p output) nil))
	  ((< (count-if #'busy-p (buffers output)) +maximum-busy-buffers+)
	   (let ((buffer (buffer-to-hand-over output)))
	     ;; What continues the pixels to the edge of the window can change
	     ;; together with them, outside of the region.
	     (unless (and (not (null (shown output)))
			  (shown-size-p output)
			  (contents-size-p output))
	       (setf (changed-region output) :everything))
	     (hand-over output buffer)
	     (incf (present-count output))
	     (setf (busy-p buffer) t
		   (shown output) buffer
		   (current-p output) t
		   (waiting-since output) nil
		   (changed-region output) '()
		   (frame-pending-p output) t
		   (due-p output) nil)))))
  (free-old-buffers output))

(defmethod read-output-pixels ((output buffered-output))
  (let ((buffer (shown output)))
    (if (null buffer)
	(make-pixel-array 0 0)
	(pixels-at (pointer buffer)
		   (buffer-width buffer) (buffer-height buffer)
		   (* 4 (buffer-width buffer))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Preparing buffers.
;;;
;;; The window system usually has one buffer, and sometimes two, so with a
;;; third one there is always one that can be written to.  To allocate it, to
;;; use its memory for the first time, and to copy an entire window takes
;;; longer than a frame lasts if the window is large.  So this is done
;;; before the buffer is needed, and in small pieces, because everybody waits
;;; for the driver.
;;;
;;; There is no difference between a buffer that is being prepared and any
;;; other one: its stale region says what it does not have yet.  If it is
;;; needed earlier, then SHOW-PIXELS copies the rest.

;;; How long a piece of the work can take, in seconds, and the number of
;;; pixels that are treated between two looks at the clock.
(defparameter *preparation-time* 1/2000)
(defparameter *preparation-step* 32768)

;;; While a window is resized or while something moves in all of it, what is
;;; prepared is of no use a moment later.  So wait until that has been over
;;; for so many seconds.
(defparameter *quiet-time* 1/20)

;;; Copying so many pixels when they are needed takes no time to speak of.
(defparameter *tolerated-stale-count* 65536)

(defun seconds ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun note-show (output width height damage)
  (let ((contents (contents output))
	(now (seconds)))
    (unless (or (null contents)
		(buffer-size-p contents width height))
      (setf (size-time output) now))
    (when (or (eq damage :everything)
	      (> (* 8 (reduce #'+ damage :key #'clim3-framebuffer:area-size))
		 (* width height)))
      (setf (restless-p output)
	    (< now (+ (change-time output) *quiet-time*)))
      (setf (change-time output) now))))

;;; Use the memory for a number of pixels without changing any.
(defun touch-pixels (buffer)
  (let* ((size (* (buffer-width buffer) (buffer-height buffer)))
	 (start (touched-count buffer))
	 (end (min size (+ start *preparation-step*)))
	 (pointer (pointer buffer)))
    (loop for index from start below end by 1024
	  do (setf (cffi:mem-aref pointer :uint32 index)
		   (cffi:mem-aref pointer :uint32 index)))
    (setf (touched-count buffer) end)))

;;; Copy some of the stale pixels of BUFFER from CONTENTS, which has the same
;;; size and is only read.
(defun copy-stale-pixels (output buffer contents)
  (let ((width (buffer-width buffer))
	(height (buffer-height buffer)))
    (destructuring-bind ((hstart vstart hend vend) . others)
	(if (eq (stale-region buffer) :everything)
	    (list (list 0 0 width height))
	    (stale-region buffer))
      (let* ((row-count (max 1 (floor *preparation-step* (- hend hstart))))
	     (middle (min vend (+ vstart row-count)))
	     (area (list hstart vstart hend middle)))
	(copy-region buffer (pointer contents) (list area))
	(incf (copy-count output) (clim3-framebuffer:area-size area))
	(setf (stale-region buffer)
	      (if (= middle vend)
		  others
		  (cons (list hstart middle hend vend) others)))))))

;;; Return the next step as a function, and the number of seconds until it
;;; ought to be done.  Return NIL if there is nothing to do.
(defun next-preparation (output)
  (let ((contents (contents output)))
    (if (or (not (preparing-p output))
	    (null contents)
	    (not (mapped-p output))
	    (not (multiple-value-call #'buffer-size-p
		   contents (output-size output))))
	nil
	(let* ((width (buffer-width contents))
	       (height (buffer-height contents))
	       (now (seconds))
	       (others (writable-buffers output width height contents))
	       (outgrown (outgrown-buffer output width height contents))
	       (spacious (find-if #'spare-memory-p (buffers output)))
	       (new (find-if (lambda (buffer)
			       (< (touched-count buffer) (* width height)))
			     others))
	       (stale (find-if (lambda (buffer)
				 (> (stale-count buffer) *tolerated-stale-count*))
			       others)))
	  (flet ((once-quiet-since (time function)
		   (values function (max 0 (- (+ time *quiet-time*) now)))))
	    (cond ((< (count-if (lambda (buffer)
				  (or (busy-p buffer)
				      (eq buffer (shown output))
				      (buffer-size-p buffer width height)))
				(buffers output))
		      *buffers-per-window*)
		   (once-quiet-since
		    (size-time output)
		    (lambda ()
		      (cond ((null outgrown)
			     (when (null (allocation output))
			       (setf (allocation output)
				     (start-allocation output width height)))
			     (advance-allocation output))
			    ((null (reuse-buffer output width height contents))
			     (discard-buffer output outgrown))))))
		  ((not (null outgrown))
		   (once-quiet-since
		    (size-time output)
		    (lambda () (discard-buffer output outgrown))))
		  ((not (null spacious))
		   (once-quiet-since
		    (size-time output)
		    (lambda () (release-spare-memory spacious))))
		  ((not (null new))
		   (once-quiet-since
		    (size-time output) (lambda () (touch-pixels new))))
		  ((null stale)
		   nil)
		  (t
		   (once-quiet-since
		    (if (restless-p output) (change-time output) 0)
		    (lambda ()
		      (copy-stale-pixels output stale contents))))))))))

(defmethod prepare ((output buffered-output))
  (unless (null (waiting-since output))
    (let ((remaining (remaining-patience output)))
      (unless (null remaining)
	(return-from prepare remaining)))
    (advance output))
  (loop with end = (+ (seconds) *preparation-time*)
	do (multiple-value-bind (function delay) (next-preparation output)
	     (cond ((null function)
		    (return nil))
		   ((plusp delay)
		    (return delay))
		   (t
		    (handler-bind ((error (lambda (condition)
					    (declare (ignore condition))
					    (setf (preparing-p output) nil))))
		      (funcall function)))))
	until (>= (seconds) end)
	finally (return 0)))
