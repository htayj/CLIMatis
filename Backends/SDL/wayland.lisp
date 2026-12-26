(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; An output that hands its pixels to a Wayland compositor in shared
;;; memory.
;;;
;;; SDL owns the connection and the surface of the window, and it handles
;;; every event of the compositor.  It attaches no buffer to the surface
;;; unless there is a renderer, and when SDL_CreateWindow or
;;; SDL_ShowWindow returns, the surface has been configured, so that we
;;; can attach one.
;;;
;;; What we create when we connect has an event queue of its own, because
;;; we then have to wait for events, and we must not handle those of SDL.
;;; The events for buffers and frames are in the queue of SDL instead.
;;; While the driver sleeps, SDL reads the events of all queues, but it
;;; wakes the driver up only for an event of its own, so nobody would
;;; notice an event in some other queue.

;;; The library that SDL has loaded, as a pointer, or NIL.
(defvar *wayland-library* nil)

(defvar *wayland-symbols* (make-hash-table :test #'equal))

(defconstant +rtld-lazy+ 1)
(defconstant +rtld-noload+ 4)

(defun open-wayland-library ()
  (when (null *wayland-library*)
    ;; The connection belongs to the copy of the library that SDL uses, so
    ;; we must not load another one.
    (let ((library (cffi:foreign-funcall "dlopen"
					 :string "libwayland-client.so.0"
					 :int (logior +rtld-lazy+ +rtld-noload+)
					 :pointer)))
      (unless (cffi:null-pointer-p library)
	(setf *wayland-library* library))))
  *wayland-library*)

(defun close-wayland-library ()
  (clrhash *wayland-symbols*)
  (unless (null *wayland-library*)
    (cffi:foreign-funcall "dlclose" :pointer (shiftf *wayland-library* nil)
				    :int)))

(defun wayland-symbol (name)
  (or (gethash name *wayland-symbols*)
      (let ((pointer (cffi:foreign-funcall "dlsym" :pointer *wayland-library*
						   :string name :pointer)))
	(when (cffi:null-pointer-p pointer)
	  (error 'sdl-error
		 :message (format nil "libwayland-client has no ~a" name)))
	(setf (gethash name *wayland-symbols*) pointer))))

(defmacro define-wayland-function (name c-name return-type &rest parameters)
  `(defun ,name ,(mapcar #'first parameters)
     (cffi:foreign-funcall-pointer
      (wayland-symbol ,c-name) ()
      ,@(loop for (parameter type) in parameters
	      collect type
	      collect parameter)
      ,return-type)))

(define-wayland-function wl-display-flush "wl_display_flush" :int
  (display :pointer))
(define-wayland-function wl-display-get-error "wl_display_get_error" :int
  (display :pointer))
(define-wayland-function wl-display-create-queue "wl_display_create_queue"
  :pointer
  (display :pointer))
(define-wayland-function wl-event-queue-destroy "wl_event_queue_destroy" :void
  (queue :pointer))
(define-wayland-function wl-display-roundtrip-queue
    "wl_display_roundtrip_queue" :int
  (display :pointer) (queue :pointer))
(define-wayland-function wl-proxy-create-wrapper "wl_proxy_create_wrapper"
  :pointer
  (proxy :pointer))
(define-wayland-function wl-proxy-wrapper-destroy "wl_proxy_wrapper_destroy"
  :void
  (wrapper :pointer))
(define-wayland-function wl-proxy-set-queue "wl_proxy_set_queue" :void
  (proxy :pointer) (queue :pointer))
(define-wayland-function wl-proxy-get-version "wl_proxy_get_version" :uint32
  (proxy :pointer))
(define-wayland-function wl-proxy-add-listener "wl_proxy_add_listener" :int
  (proxy :pointer) (listener :pointer) (data :pointer))
(define-wayland-function wl-proxy-destroy "wl_proxy_destroy" :void
  (proxy :pointer))
(define-wayland-function wl-proxy-marshal-array-flags
    "wl_proxy_marshal_array_flags" :pointer
  (proxy :pointer) (opcode :uint32) (interface :pointer) (version :uint32)
  (flags :uint32) (arguments :pointer))

(defconstant +marshal-flag-destroy+ 1)

;;; Send a request.  ARGUMENTS is a list with a type and a value for each
;;; argument.  If INTERFACE is given, the request creates an object, which
;;; is returned, and its argument for that object is a null pointer.
(defun send-request (proxy opcode arguments
		     &key interface (version (wl-proxy-get-version proxy))
		       destroy-p)
  (cffi:with-foreign-object (array :uint64 (max 1 (/ (length arguments) 2)))
    (loop for (type value) on arguments by #'cddr
	  for offset from 0 by 8
	  do (setf (cffi:mem-ref array type offset) value))
    (let ((result (wl-proxy-marshal-array-flags
		   proxy opcode
		   (if (null interface)
		       (cffi:null-pointer)
		       (wayland-symbol interface))
		   version (if destroy-p +marshal-flag-destroy+ 0) array)))
      (when (and (not (null interface)) (cffi:null-pointer-p result))
	(error 'sdl-error
	       :message (format nil "a ~a could not be created" interface)))
      result)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events.

;;; Maps the address of each of our objects to the function to call with
;;; the arguments of its events.
(defvar *event-functions* (make-hash-table))

(defun call-event-function (proxy &rest arguments)
  (let ((function (gethash (cffi:pointer-address proxy) *event-functions*)))
    (unless (null function)
      (apply function arguments))))

(cffi:defcallback handle-global :void
    ((data :pointer) (registry :pointer) (name :uint32) (interface :pointer)
     (version :uint32))
  (declare (ignore data version))
  (call-event-function registry name (cffi:foreign-string-to-lisp interface)))

(cffi:defcallback handle-global-remove :void
    ((data :pointer) (registry :pointer) (name :uint32))
  (declare (ignore data registry name)))

(cffi:defcallback handle-number :void
    ((data :pointer) (proxy :pointer) (number :uint32))
  (declare (ignore data))
  (call-event-function proxy number))

(cffi:defcallback handle-release :void ((data :pointer) (buffer :pointer))
  (declare (ignore data))
  (call-event-function buffer))

(defun make-listener (&rest callbacks)
  (cffi:foreign-alloc :pointer :initial-contents callbacks))

(defun listen-to (proxy listener function)
  (setf (gethash (cffi:pointer-address proxy) *event-functions*) function)
  (wl-proxy-add-listener proxy listener (cffi:null-pointer)))

(defun forget-proxy (proxy)
  (remhash (cffi:pointer-address proxy) *event-functions*)
  (wl-proxy-destroy proxy))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The connection.

(defclass connection ()
  ((%display :initarg :display :reader display)
   (%shm :initform nil :accessor shm)
   ;; Pointers to the functions for the events of each kind of object.
   (%registry-listener
    :initform (make-listener (cffi:callback handle-global)
			     (cffi:callback handle-global-remove))
    :reader registry-listener)
   (%number-listener
    :initform (make-listener (cffi:callback handle-number))
    :reader number-listener)
   (%release-listener
    :initform (make-listener (cffi:callback handle-release))
    :reader release-listener)))

(defconstant +display-get-registry+ 1)
(defconstant +registry-bind+ 0)
(defconstant +shm-create-pool+ 0)
(defconstant +shm-pool-create-buffer+ 0)
(defconstant +shm-pool-destroy+ 1)
(defconstant +buffer-destroy+ 0)
(defconstant +surface-attach+ 1)
(defconstant +surface-damage+ 2)
(defconstant +surface-frame+ 3)
(defconstant +surface-commit+ 6)
(defconstant +surface-damage-buffer+ 9)

(defconstant +shm-format-xrgb8888+ 1)

(defun close-connection (connection)
  (unless (null (shm connection))
    (forget-proxy (shiftf (shm connection) nil)))
  (cffi:foreign-free (registry-listener connection))
  (cffi:foreign-free (number-listener connection))
  (cffi:foreign-free (release-listener connection))
  (close-wayland-library))

;;; Have the shared memory object of the compositor in CONNECTION if it
;;; has the pixel format that we need.
(defun find-shm (connection queue)
  (let* ((display (display connection))
	 (wrapper (wl-proxy-create-wrapper display))
	 (registry (progn
		     (wl-proxy-set-queue wrapper queue)
		     (unwind-protect
			  (send-request wrapper +display-get-registry+
					(list :pointer (cffi:null-pointer))
					:interface "wl_registry_interface")
		       (wl-proxy-wrapper-destroy wrapper))))
	 (global nil)
	 (formats '()))
    (unwind-protect
	 (progn
	   (listen-to registry (registry-listener connection)
		      (lambda (name interface)
			(when (string= interface "wl_shm")
			  (setf global name))))
	   (when (and (not (minusp (wl-display-roundtrip-queue display queue)))
		      (not (null global)))
	     (let ((shm (cffi:with-foreign-string (name "wl_shm")
			  (send-request registry +registry-bind+
					(list :uint32 global
					      :pointer name
					      :uint32 1
					      :pointer (cffi:null-pointer))
					:interface "wl_shm_interface"
					:version 1))))
	       (setf (shm connection) shm)
	       (listen-to shm (number-listener connection)
			  (lambda (format) (push format formats)))
	       (wl-display-roundtrip-queue display queue)
	       ;; The buffers inherit the queue.
	       (wl-proxy-set-queue shm (cffi:null-pointer))
	       (unless (member +shm-format-xrgb8888+ formats)
		 (forget-proxy (shiftf (shm connection) nil))))))
      (forget-proxy registry))))

;;; Return a connection, or NIL if there is no way to use shared memory.
;;; Signal an error if the compositor is gone, because a library that draws
;;; would then fail in a worse way.
(defun open-connection ()
  (let ((display (sdl-get-pointer-property (sdl-get-global-properties)
					   "SDL.video.wayland.wl_display"
					   (cffi:null-pointer))))
    (unless (or (cffi:null-pointer-p display)
		(null (open-wayland-library)))
      (let ((connection (make-instance 'connection :display display)))
	(handler-case
	    (let ((queue (wl-display-create-queue display)))
	      (unwind-protect (find-shm connection queue)
		(wl-event-queue-destroy queue)))
	  (sdl-error ()
	    nil))
	(cond ((null (shm connection))
	       (let ((lost-p (not (zerop (wl-display-get-error display)))))
		 (close-connection connection)
		 (when lost-p
		   (error 'sdl-error
			  :message "the connection to the window system was lost")))
	       nil)
	      (t
	       connection))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Shared memory.

(defconstant +memfd-close-on-exec+ 1)
(defconstant +memfd-allow-sealing+ 2)
(defconstant +add-seals+ 1033)
(defconstant +seal-shrink+ 2)
(defconstant +protection-read-write+ 3)
(defconstant +map-shared+ 1)
(defconstant +error-interrupted+ 4)
(defconstant +keep-size+ 1)
(defconstant +punch-hole+ 2)
(defconstant +limit-file-size+ 1)
(defconstant +page-size+ 4096)

(defun memory-failure (operation error-number)
  (error 'sdl-error
	 :message (format nil "~a failed: ~a"
			  operation (sb-int:strerror error-number))))

(defun open-memory-file ()
  (let ((descriptor (cffi:foreign-funcall
		     "memfd_create" :string "clim3"
				    :unsigned-int (logior +memfd-close-on-exec+
							  +memfd-allow-sealing+)
				    :int)))
    (when (minusp descriptor)
      (memory-failure "memfd_create" (sb-alien:get-errno)))
    descriptor))

(defun close-memory-file (descriptor)
  (cffi:foreign-funcall "close" :int descriptor :int))

;;; Make the file larger by the bytes from START to END.  The memory is there
;;; from then on, because a process that writes to it later, when there is
;;; none left, gets a signal instead of an error.
(defun extend-memory-file (descriptor start end)
  (loop for result = (cffi:foreign-funcall
		      "posix_fallocate" :int descriptor
					:int64 start :int64 (- end start) :int)
	until (zerop result)
	unless (= result +error-interrupted+)
	  do (memory-failure "posix_fallocate" result)))

;;; Give the file a size without giving it memory.
(defun lengthen-memory-file (descriptor size)
  (when (minusp (cffi:foreign-funcall "ftruncate" :int descriptor
						  :int64 size :int))
    (memory-failure "ftruncate" (sb-alien:get-errno))))

;;; Take the memory from START to END away from the file, which keeps its size.
;;; Return true if that was possible.
(defun punch-memory-file (descriptor start end)
  (zerop (cffi:foreign-funcall "fallocate"
			       :int descriptor
			       :int (logior +keep-size+ +punch-hole+)
			       :int64 start :int64 (- end start) :int)))

;;; Return the largest size that a file can have, or NIL if there is no limit.
;;; A process that tries to exceed it gets a signal that ends it.
(defun file-size-limit ()
  (cffi:with-foreign-object (limits :uint64 2)
    (if (zerop (cffi:foreign-funcall "getrlimit" :int +limit-file-size+
						 :pointer limits :int))
	(let ((limit (cffi:mem-aref limits :uint64 0)))
	  (if (= limit (ldb (byte 64 0) -1)) nil limit))
	nil)))

;;; The compositor need not be afraid that the file gets shorter.
(defun seal-memory-file (descriptor)
  (cffi:foreign-funcall "fcntl" :int descriptor :int +add-seals+
				:int +seal-shrink+ :int))

(defun map-memory (descriptor size)
  (let ((pointer (cffi:foreign-funcall "mmap"
				       :pointer (cffi:null-pointer) :size size
				       :int +protection-read-write+
				       :int +map-shared+
				       :int descriptor :int64 0 :pointer)))
    (when (= (cffi:pointer-address pointer) (ldb (byte 64 0) -1))
      (memory-failure "mmap" (sb-alien:get-errno)))
    pointer))

(defun unmap-memory (pointer size)
  (cffi:foreign-funcall "munmap" :pointer pointer :size size :int))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Memory for a buffer, and for the ones that replace it when the window
;;; changes its size.
;;;
;;; The file, the mapping, and the pool of the compositor are larger than the
;;; first buffer needs, so that a larger one fits as well.  This costs no
;;; memory, because only the first BYTE-COUNT bytes of the file have any.

(defclass shared-memory ()
  ((%descriptor :initarg :descriptor :reader descriptor)
   (%pointer :initarg :pointer :reader pointer)
   (%capacity :initarg :capacity :reader capacity)
   (%pool :initarg :pool :reader pool)
   (%byte-count :initarg :byte-count :accessor byte-count)
   ;; False if the system does not take memory back.
   (%releasable-p :initform t :accessor releasable-p)))

(defparameter *capacity-factor* 4)

;;; A pool has a size with 32 bits and a sign.
(defconstant +maximum-capacity+ (- (expt 2 31) +page-size+))

(defun shared-memory-capacity (size)
  (max size
       (min (* *capacity-factor* size)
	    +maximum-capacity+
	    (or (file-size-limit) +maximum-capacity+))))

;;; Return memory that uses the file DESCRIPTOR, which has SIZE bytes and
;;; belongs to the result.  If the larger capacity is refused, do without.
(defun make-shared-memory (connection descriptor size)
  (flet ((try (capacity)
	   (let ((pointer nil)
		 (memory nil))
	     (unwind-protect
		  (progn
		    (when (> capacity size)
		      (lengthen-memory-file descriptor capacity))
		    (setf pointer (map-memory descriptor capacity))
		    (setf memory
			  (make-instance 'shared-memory
			    :descriptor descriptor :pointer pointer
			    :capacity capacity :byte-count size
			    :pool (send-request
				   (shm connection) +shm-create-pool+
				   (list :pointer (cffi:null-pointer)
					 :int32 descriptor
					 :int32 capacity)
				   :interface "wl_shm_pool_interface"))))
	       (when (and (null memory) (not (null pointer)))
		 (unmap-memory pointer capacity))))))
    (let ((capacity (shared-memory-capacity size)))
      (if (= capacity size)
	  (try size)
	  (handler-case (try capacity)
	    (sdl-error () (try size)))))))

(defun free-shared-memory (memory)
  (unwind-protect
       (send-request (pool memory) +shm-pool-destroy+ '() :destroy-p t)
    (unmap-memory (pointer memory) (capacity memory))
    (close-memory-file (descriptor memory))))

;;; Make sure that the first SIZE bytes have memory.  Return false if there is
;;; not enough.
(defun reserve-memory (memory size)
  (cond ((<= size (byte-count memory))
	 t)
	((> size (capacity memory))
	 nil)
	(t
	 (handler-case
	     (progn (extend-memory-file (descriptor memory)
					(byte-count memory) size)
		    (setf (byte-count memory) size)
		    t)
	   (sdl-error () nil)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The output.

(defclass shared-buffer (buffer)
  ((%proxy :initarg :proxy :reader proxy)
   (%memory :initarg :memory :reader memory)))

(defclass shared-memory-output (buffered-output)
  ((%connection :initarg :connection :reader connection)
   (%surface :initarg :surface :reader surface)
   ;; The object that says when to show another frame, or NIL.
   (%frame :initform nil :accessor frame)
   ;; A function without parameters that wakes the driver up.
   (%waker :initarg :waker :reader waker)))

(defun make-shared-memory-output (connection window waker)
  (let ((surface (sdl-get-pointer-property (sdl-get-window-properties window)
					   "SDL.window.wayland.surface"
					   (cffi:null-pointer))))
    (when (cffi:null-pointer-p surface)
      (error 'sdl-error :message "the window has no Wayland surface"))
    (make-instance 'shared-memory-output
      :window window :connection connection :surface surface :waker waker)))

(defun buffer-memory-size (width height)
  (* 4 width height))

;;; Call FUNCTION with the proxy of a new buffer in MEMORY.  If FUNCTION does
;;; not return, then the proxy is destroyed.
(defun call-with-new-buffer-proxy (function memory width height)
  (let ((proxy (send-request (pool memory) +shm-pool-create-buffer+
			     (list :pointer (cffi:null-pointer)
				   :int32 0
				   :int32 width
				   :int32 height
				   :int32 (* 4 width)
				   :uint32 +shm-format-xrgb8888+)
			     :interface "wl_buffer_interface"))
	(done-p nil))
    (unwind-protect
	 (multiple-value-prog1 (funcall function proxy)
	   (setf done-p t))
      (unless done-p
	(destroy-buffer-proxy proxy)))))

(defun destroy-buffer-proxy (proxy)
  (remhash (cffi:pointer-address proxy) *event-functions*)
  (send-request proxy +buffer-destroy+ '() :destroy-p t))

;;; There is nothing to do for an event unless something waits for it.
(defun wake-if-due (output)
  (when (due-p output)
    (funcall (waker output))))

(defclass shared-memory-allocation (allocation)
  (;; The descriptor of the file, or NIL if it is not open or belongs to a
   ;; buffer.
   (%descriptor :initform nil :accessor descriptor)
   ;; The number of bytes that the file has.
   (%byte-count :initform 0 :accessor byte-count)))

(defmethod start-allocation ((output shared-memory-output) width height)
  (let ((allocation (make-instance 'shared-memory-allocation
		      :width width :height height)))
    (setf (descriptor allocation) (open-memory-file))
    allocation))

;;; Nothing else closes the file, whether or not the allocation succeeds.
(defmethod cancel-allocation
    (output (allocation shared-memory-allocation))
  (declare (ignore output))
  (unless (null (descriptor allocation))
    (close-memory-file (shiftf (descriptor allocation) nil))))

(defun create-shared-buffer (output memory width height)
  (call-with-new-buffer-proxy
   (lambda (proxy)
     (let ((buffer (make-instance 'shared-buffer
		     :pointer (pointer memory) :memory memory :proxy proxy
		     :width width :height height)))
       (listen-to proxy (release-listener (connection output))
		  (lambda ()
		    (note-release output buffer)
		    (if (null (next-preparation output))
			(wake-if-due output)
			(funcall (waker output)))))
       buffer))
   memory width height))

;;; Return a buffer with the memory of the file that ALLOCATION has.
(defun finish-allocation (output allocation)
  (let ((width (allocation-width allocation))
	(height (allocation-height allocation))
	(descriptor (descriptor allocation))
	(memory nil)
	(buffer nil))
    (unwind-protect
	 (progn
	   (setf memory (make-shared-memory (connection output) descriptor
					    (byte-count allocation)))
	   (setf (descriptor allocation) nil)
	   (seal-memory-file descriptor)
	   (setf buffer (create-shared-buffer output memory width height)))
      (when (and (null buffer) (not (null memory)))
	(free-shared-memory memory)))
    buffer))

(defmethod continue-allocation
    ((output shared-memory-output) (allocation shared-memory-allocation))
  (let* ((width (allocation-width allocation))
	 (height (allocation-height allocation))
	 (size (buffer-memory-size width height))
	 (start (byte-count allocation))
	 (end (min size (+ start (* 4 *preparation-step*))))
	 (descriptor (descriptor allocation)))
    (cond ((< start size)
	   (extend-memory-file descriptor start end)
	   (setf (byte-count allocation) end)
	   nil)
	  (t
	   (finish-allocation output allocation)))))

;;; The memory has what BUFFER showed.  Nobody reads it any more, and the
;;; compositor has nothing to do with the proxy after it has released it.
(defmethod reshape-buffer ((output shared-memory-output) buffer width height)
  (let ((memory (memory buffer)))
    (if (reserve-memory memory (buffer-memory-size width height))
	(let ((new (create-shared-buffer output memory width height)))
	  (setf (touched-count new) (touched-count buffer))
	  (destroy-buffer-proxy (proxy buffer))
	  new)
	nil)))

;;; Return the number of bytes of whole pages that BUFFER needs.
(defun needed-memory (buffer)
  (* +page-size+
     (ceiling (buffer-memory-size (buffer-width buffer) (buffer-height buffer))
	      +page-size+)))

(defmethod spare-memory-p ((buffer shared-buffer))
  (let ((memory (memory buffer)))
    (and (releasable-p memory)
	 (> (byte-count memory) (needed-memory buffer)))))

(defmethod release-spare-memory ((buffer shared-buffer))
  (let* ((memory (memory buffer))
	 (end (* +page-size+ (ceiling (byte-count memory) +page-size+)))
	 (start (max (needed-memory buffer)
		     (* +page-size+
			(floor (- end (* 4 *preparation-step*)) +page-size+)))))
    (cond ((punch-memory-file (descriptor memory) start end)
	   (setf (byte-count memory) start
		 (touched-count buffer) (min (touched-count buffer)
					     (floor start 4))))
	  (t
	   (setf (releasable-p memory) nil)))))

(defmethod free-buffer ((output shared-memory-output) buffer)
  (unwind-protect (destroy-buffer-proxy (proxy buffer))
    (free-shared-memory (memory buffer))))

;;; SDL tells the compositor the size of the window in points, by means of a
;;; viewport, or else the scale of the buffer.  A buffer of this size then has
;;; one pixel for each pixel of the display.
(defmethod output-size ((output shared-memory-output))
  (window-pixel-size (window output)))

(defconstant +window-hidden+ #x8)

(defmethod mapped-p ((output shared-memory-output))
  (not (logtest +window-hidden+ (sdl-get-window-flags (window output)))))

(defun forget-frame (output)
  (unless (null (frame output))
    (forget-proxy (shiftf (frame output) nil))))

(defun request-frame (output)
  (forget-frame output)
  (let ((frame (send-request (surface output) +surface-frame+
			     (list :pointer (cffi:null-pointer))
			     :interface "wl_callback_interface")))
    (setf (frame output) frame)
    (listen-to frame (number-listener (connection output))
	       (lambda (time)
		 (declare (ignore time))
		 (forget-frame output)
		 (note-frame output)
		 (wake-if-due output)))))

(defun send-damage (surface area)
  (destructuring-bind (hstart vstart hend vend) area
    (send-request surface
		  (if (>= (wl-proxy-get-version surface) 4)
		      +surface-damage-buffer+
		      +surface-damage+)
		  (list :int32 hstart :int32 vstart
			:int32 (- hend hstart) :int32 (- vend vstart)))))

(defmethod hand-over ((output shared-memory-output) buffer)
  (let ((surface (surface output)))
    (unless (null buffer)
      (send-request surface +surface-attach+
		    (list :pointer (proxy buffer) :int32 0 :int32 0))
      ;; In old versions, the size is in points.  The buffer then has more
      ;; pixels than the window has points, and damage outside the window
      ;; does no harm.
      (if (or (< (wl-proxy-get-version surface) 4)
	      (eq (changed-region output) :everything))
	  (send-damage surface
		       (list 0 0 (buffer-width buffer) (buffer-height buffer)))
	  (loop for area in (changed-region output)
		do (send-damage surface area))))
    (request-frame output)
    (send-request surface +surface-commit+ '())
    ;; This does not wait.  SDL sends later what does not fit now.
    (wl-display-flush (display (connection output)))))

(defmethod note-hidden :before ((output shared-memory-output))
  (forget-frame output))

(defmethod abandon-output ((output shared-memory-output))
  (forget-frame output)
  (free-all-buffers output))

;;; The compositor can show anything once a buffer that it has is destroyed,
;;; so the buffers go away after the window.  SDL handles events while it
;;; destroys the window, and nothing may listen to them any more.
(defmethod destroy-output ((output shared-memory-output))
  (forget-frame output)
  (loop for buffer in (buffers output)
	do (remhash (cffi:pointer-address (proxy buffer)) *event-functions*))
  (sdl-destroy-window (window output))
  (abandon-output output))
