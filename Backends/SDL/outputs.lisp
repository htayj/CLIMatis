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
   (%frame-pending-p :initform nil :accessor frame-pending-p)))

;;; Return a new buffer.  Its pixels can be anything.
(defgeneric allocate-buffer (output width height))

(defgeneric free-buffer (output buffer))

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

(defun buffer-size-p (buffer width height)
  (and (= (buffer-width buffer) width)
       (= (buffer-height buffer) height)))

;;; Return a buffer that can be written to.  The buffer that was handed
;;; over most recently is left alone even if it was released, because
;;; READ-OUTPUT-PIXELS reads it.
(defun writable-buffer (output width height &optional kept)
  (or (find-if (lambda (buffer)
		 (and (not (busy-p buffer))
		      (not (eq buffer (shown output)))
		      (not (eq buffer kept))
		      (buffer-size-p buffer width height)))
	       (buffers output))
      (let ((buffer (allocate-buffer output width height)))
	(push buffer (buffers output))
	buffer)))

;;; Free the buffers that are not going to be used again.
(defun free-old-buffers (output)
  (multiple-value-bind (width height) (output-size output)
    (loop for buffer in (buffers output)
	  unless (or (busy-p buffer)
		     (eq buffer (shown output))
		     (eq buffer (contents output))
		     (buffer-size-p buffer width height))
	    do (setf (buffers output) (remove buffer (buffers output)))
	       (free-buffer output buffer))))

(defun free-all-buffers (output)
  (loop until (null (buffers output))
	do (free-buffer output (pop (buffers output))))
  (setf (contents output) nil
	(shown output) nil))

(defun copy-memory (to from size)
  (cffi:foreign-funcall "memcpy" :pointer to :pointer from :size size :pointer))

;;; Copy as much of WIDTH by HEIGHT pixels as BUFFER has room for, and make
;;; what remains of BUFFER white.
(defun fill-buffer (buffer pixels width height)
  (let* ((buffer-width (buffer-width buffer))
	 (buffer-height (buffer-height buffer))
	 (rows (min height buffer-height))
	 (columns (min width buffer-width)))
    (flet ((place (row column)
	     (cffi:inc-pointer (pointer buffer)
			       (* 4 (+ (* row buffer-width) column))))
	   (whiten (place count)
	     (cffi:foreign-funcall "memset" :pointer place :int #xff
						  :size (* 4 count) :pointer)))
      (if (= width buffer-width)
	  (copy-memory (pointer buffer) pixels (* 4 width rows))
	  (dotimes (row rows)
	    (copy-memory (place row 0)
			 (cffi:inc-pointer pixels (* 4 row width))
			 (* 4 columns))
	    (when (< columns buffer-width)
	      (whiten (place row columns) (- buffer-width columns)))))
      (when (< rows buffer-height)
	(whiten (place rows 0) (* buffer-width (- buffer-height rows)))))))

;;; Return a region that contains DAMAGE and REGION.
(defun extend-region (region damage)
  (cond ((or (eq region :everything) (eq damage :everything))
	 :everything)
	(t
	 (dolist (area damage region)
	   (setf region (clim3-framebuffer:add-area area region))))))

;;; Copy the pixels in REGION to BUFFER, which has the same size as PIXELS.
(defun copy-region (buffer pixels region)
  (let ((width (buffer-width buffer)))
    (loop for (hstart vstart hend vend) in region
	  do (loop for row from vstart below vend
		   for offset = (* 4 (+ (* row width) hstart))
		   do (copy-memory (cffi:inc-pointer (pointer buffer) offset)
				   (cffi:inc-pointer pixels offset)
				   (* 4 (- hend hstart)))))))

;;; There are several buffers, so the one that is used can be older than
;;; the previous pixels.  It gets everything that has changed since it was
;;; written to.
(defmethod show-pixels ((output buffered-output) pixel-array
			&optional (damage :everything))
  (destructuring-bind (height width) (array-dimensions pixel-array)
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
	    (setf (stale-region buffer)
		  (if (buffer-size-p contents width height) '() :everything))
	    buffer)))))

(defun shown-size-p (output)
  (multiple-value-call #'buffer-size-p (shown output) (output-size output)))

;;; A buffer with a new size does not wait for the window system to ask for
;;; a frame.  The window system can itself be waiting for that buffer, and
;;; when it does not get one, it gives the window the old size again.
(defun frame-awaited-p (output)
  (and (frame-pending-p output)
       (shown-size-p output)))

(defmethod advance ((output buffered-output))
  (when (and (due-p output)
	     (not (frame-awaited-p output))
	     (mapped-p output))
    (cond ((and (current-p output) (shown-size-p output))
	   (hand-over output nil)
	   (setf (frame-pending-p output) t
		 (due-p output) nil))
	  ((< (count-if #'busy-p (buffers output)) +maximum-busy-buffers+)
	   (let ((buffer (buffer-to-hand-over output)))
	     (unless (and (not (null (shown output)))
			  (shown-size-p output))
	       (setf (changed-region output) :everything))
	     (hand-over output buffer)
	     (incf (present-count output))
	     (setf (busy-p buffer) t
		   (shown output) buffer
		   (current-p output) t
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
