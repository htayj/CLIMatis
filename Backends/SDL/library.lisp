(cl:in-package #:clim3-sdl)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Loading the SDL library and calling its functions.
;;;
;;; The library is loaded the first time a port is made, so loading
;;; this system does not require the library to be present.  The
;;; functions are looked up by name once the library is loaded, and
;;; they are called through the pointers found that way.

(define-condition sdl-error (error)
  ((%message :initarg :message :reader sdl-error-message))
  (:report (lambda (condition stream)
	     (format stream "SDL: ~a" (sdl-error-message condition)))))

(defvar *library* nil)

;;; A table that maps the name of each Lisp function that calls an
;;; SDL function to a function that resolves it, or forgets the address
;;; when called with a true argument.
(defvar *resolvers* (make-hash-table :test #'eq))

;;; Return the names of the files to try, in order.
(defun library-candidates ()
  (let ((explicit (uiop:getenv "CLIM3_SDL3_LIBRARY")))
    (if (and (not (null explicit)) (string/= explicit ""))
	(list explicit)
	(append
	 (list "libSDL3.so.0" "libSDL3.so")
	 (loop for directory in (list (merge-pathnames ".nix-profile/lib/"
						       (user-homedir-pathname))
				      #p"/run/current-system/sw/lib/"
				      #p"/usr/lib64/"
				      #p"/usr/lib/x86_64-linux-gnu/"
				      #p"/usr/local/lib/")
	       for pathname = (merge-pathnames "libSDL3.so.0" directory)
	       when (probe-file pathname)
		 collect (namestring pathname))
	 ;; On a system that uses Nix, a library is only on the search
	 ;; path of a program that was built to use it.  As a last
	 ;; resort, we look for the library in the store.
	 (sort (mapcar #'namestring
		       ;; mallet:suppress no-ignore-errors -- there may be no store
		       (ignore-errors
			(directory #p"/nix/store/*-sdl3-*-lib/lib/libSDL3.so.0")))
	       #'string>)))))

;;; CFFI registers an anonymous library in a shared hash table. Serialize
;;; first loads, and publish the handle only after the last resolution.
(defvar *library-lock* (bt:make-lock "Loading SDL"))

(defun load-sdl-library ()
  (or *library*
      ;; Unwind the lock before the caller's handler or debugger runs.
      (handler-case
	  (bt:with-lock-held (*library-lock*)
	    (or *library* (setf *library* (open-sdl-library))))
	(error (condition) (error condition)))))

(defun open-sdl-library ()
  (let ((library nil))
    (let ((failures '()))
      (dolist (name (library-candidates))
	(handler-case
	    ;; A thread that leaves the loader in the middle keeps its lock,
	    ;; and then no thread can load anything.
	    (progn (setf library
			 (clim3-runtime:without-leaving
			   (cffi:load-foreign-library name)))
		   (return))
	  (cffi:load-foreign-library-error (condition)
	    (push (format nil "~a: ~a" name condition) failures))))
      (when (null library)
	(error 'sdl-error
	       :message (format nil "the library libSDL3 could not be loaded.  ~
                                     Set the environment variable ~
                                     CLIM3_SDL3_LIBRARY to the name of the ~
                                     file.~{~%  ~a~}"
				(reverse failures)))))
    (handler-case (loop for resolver being the hash-values of *resolvers*
			do (funcall resolver))
      (error (condition)
	(cffi:close-foreign-library library)
	(error condition)))
    library))

(defun library-available-p ()
  (or (not (null *library*))
      ;; mallet:suppress no-ignore-errors -- any error means that it is not
      (not (null (ignore-errors (load-sdl-library))))))

;;; True if a function of SDL, or of a library that it uses, accessed
;;; memory that is not there.  Such a function can hold locks and leave
;;; anything in disorder, so SDL is not called again in this process.
(defvar *broken-p* nil)

(defun note-fault (condition)
  (declare (ignore condition))
  (setf *broken-p* t))

;;; Whoever handles a memory fault that BODY signals puts this around BODY.
;;; The cleanup forms in BODY run before that handler does, and they must
;;; already know.
(defmacro noting-faults (&body body)
  `(handler-bind ((memory-fault #'note-fault))
     ,@body))

(cffi:defctype sdl-bool (:boolean :unsigned-char))

;;; Call the function that the form POINTER finds.  Every call to SDL and to
;;; the library for Wayland is made here, except those for loading them.  After
;;; a memory fault, nothing is called, and the value is false, zero, or a null
;;; pointer.  What cleanup forms would have released is given up then.
(defmacro call-library (pointer return-type &rest arguments)
  `(if *broken-p*
       ,(ecase return-type
	  ((:void :string sdl-bool) nil)
	  (:pointer '(cffi:null-pointer))
	  ((:int :uint16 :uint32 :uint64) 0))
       (cffi:foreign-funcall-pointer ,pointer () ,@arguments ,return-type)))

(defmacro define-sdl-function (name c-name return-type &rest parameters)
  (let ((pointer (intern (format nil "*~a-POINTER*" name))))
    `(progn
       (defvar ,pointer nil)
       (setf (gethash ',name *resolvers*)
	     (lambda (&optional forget-p)
	       (setf ,pointer
		     (unless forget-p
		       (or (cffi:foreign-symbol-pointer ,c-name)
			   (error 'sdl-error
				  :message (format nil "the library has no ~
                                                        function named ~a"
						   ,c-name)))))))
       (defun ,name ,(mapcar #'first parameters)
	 (call-library ,pointer ,return-type
		       ,@(loop for (parameter type) in parameters
			       collect type
			       collect parameter))))))

(define-sdl-function sdl-get-error "SDL_GetError" :string)
(define-sdl-function sdl-set-hint "SDL_SetHint" sdl-bool
  (name :string) (value :string))
(define-sdl-function sdl-init "SDL_Init" sdl-bool (flags :uint32))
(define-sdl-function sdl-quit "SDL_Quit" :void)
(define-sdl-function sdl-get-current-video-driver "SDL_GetCurrentVideoDriver"
  :string)
(define-sdl-function sdl-register-events "SDL_RegisterEvents" :uint32
  (count :int))
(define-sdl-function sdl-wait-event-timeout "SDL_WaitEventTimeout" sdl-bool
  (event :pointer) (milliseconds :int32))
(define-sdl-function sdl-poll-event "SDL_PollEvent" sdl-bool (event :pointer))
(define-sdl-function sdl-peep-events "SDL_PeepEvents" :int
  (events :pointer) (count :int) (action :int) (first :uint32) (last :uint32))
(define-sdl-function sdl-push-event "SDL_PushEvent" sdl-bool (event :pointer))
(define-sdl-function sdl-get-mod-state "SDL_GetModState" :uint16)
(define-sdl-function sdl-get-key-from-scancode "SDL_GetKeyFromScancode" :uint32
  (scancode :int) (modifiers :uint16) (key-event sdl-bool))
(define-sdl-function sdl-create-window "SDL_CreateWindow" :pointer
  (title :string) (width :int) (height :int) (flags :uint64))
(define-sdl-function sdl-set-window-title "SDL_SetWindowTitle" sdl-bool
  (window :pointer) (title :string))
(define-sdl-function sdl-set-window-icon "SDL_SetWindowIcon" sdl-bool
  (window :pointer) (icon :pointer))
(define-sdl-function sdl-create-surface-from "SDL_CreateSurfaceFrom" :pointer
  (width :int) (height :int) (format :uint32) (pixels :pointer) (pitch :int))
(define-sdl-function sdl-destroy-window "SDL_DestroyWindow" :void
  (window :pointer))
(define-sdl-function sdl-get-window-id "SDL_GetWindowID" :uint32
  (window :pointer))
(define-sdl-function sdl-get-window-size "SDL_GetWindowSize" sdl-bool
  (window :pointer) (width :pointer) (height :pointer))
(define-sdl-function sdl-set-window-size "SDL_SetWindowSize" sdl-bool
  (window :pointer) (width :int) (height :int))
(define-sdl-function sdl-get-window-size-in-pixels "SDL_GetWindowSizeInPixels"
    sdl-bool
  (window :pointer) (width :pointer) (height :pointer))
(define-sdl-function sdl-get-window-flags "SDL_GetWindowFlags" :uint64
  (window :pointer))
(define-sdl-function sdl-show-window "SDL_ShowWindow" sdl-bool
  (window :pointer))
(define-sdl-function sdl-hide-window "SDL_HideWindow" sdl-bool
  (window :pointer))
(define-sdl-function sdl-get-window-properties "SDL_GetWindowProperties" :uint32
  (window :pointer))
(define-sdl-function sdl-get-global-properties "SDL_GetGlobalProperties"
    :uint32)
(define-sdl-function sdl-get-pointer-property "SDL_GetPointerProperty" :pointer
  (properties :uint32) (name :string) (default :pointer))
(define-sdl-function sdl-create-renderer "SDL_CreateRenderer" :pointer
  (window :pointer) (name :pointer))
(define-sdl-function sdl-get-renderer-name "SDL_GetRendererName" :string
  (renderer :pointer))
(define-sdl-function sdl-destroy-renderer "SDL_DestroyRenderer" :void
  (renderer :pointer))
(define-sdl-function sdl-set-render-vsync "SDL_SetRenderVSync" sdl-bool
  (renderer :pointer) (vsync :int))
(define-sdl-function sdl-set-render-draw-color "SDL_SetRenderDrawColor" sdl-bool
  (renderer :pointer)
  (red :uint8) (green :uint8) (blue :uint8) (alpha :uint8))
(define-sdl-function sdl-render-clear "SDL_RenderClear" sdl-bool
  (renderer :pointer))
(define-sdl-function sdl-render-texture "SDL_RenderTexture" sdl-bool
  (renderer :pointer) (texture :pointer)
  (source :pointer) (destination :pointer))
(define-sdl-function sdl-render-present "SDL_RenderPresent" sdl-bool
  (renderer :pointer))
(define-sdl-function sdl-render-read-pixels "SDL_RenderReadPixels" :pointer
  (renderer :pointer) (rectangle :pointer))
(define-sdl-function sdl-create-texture "SDL_CreateTexture" :pointer
  (renderer :pointer) (format :uint32) (access :int) (width :int) (height :int))
(define-sdl-function sdl-update-texture "SDL_UpdateTexture" sdl-bool
  (texture :pointer) (rectangle :pointer) (pixels :pointer) (pitch :int))
(define-sdl-function sdl-destroy-texture "SDL_DestroyTexture" :void
  (texture :pointer))
(define-sdl-function sdl-convert-surface "SDL_ConvertSurface" :pointer
  (surface :pointer) (format :uint32))
(define-sdl-function sdl-destroy-surface "SDL_DestroySurface" :void
  (surface :pointer))

(define-sdl-function sdl-create-system-cursor "SDL_CreateSystemCursor" :pointer
  (id :int))
(define-sdl-function sdl-set-cursor "SDL_SetCursor" sdl-bool (cursor :pointer))
(define-sdl-function sdl-get-cursor "SDL_GetCursor" :pointer)

(define-sdl-function sdl-start-text-input "SDL_StartTextInput" sdl-bool
  (window :pointer))
(define-sdl-function sdl-start-text-input-with-properties
    "SDL_StartTextInputWithProperties" sdl-bool
  (window :pointer) (properties :uint32))
(define-sdl-function sdl-stop-text-input "SDL_StopTextInput" sdl-bool
  (window :pointer))
(define-sdl-function sdl-text-input-active "SDL_TextInputActive" sdl-bool
  (window :pointer))
(define-sdl-function sdl-set-text-input-area "SDL_SetTextInputArea" sdl-bool
  (window :pointer) (rectangle :pointer) (cursor :int))
(define-sdl-function sdl-get-text-input-area "SDL_GetTextInputArea" sdl-bool
  (window :pointer) (rectangle :pointer) (cursor :pointer))
(define-sdl-function sdl-clear-composition "SDL_ClearComposition" sdl-bool
  (window :pointer))
(define-sdl-function sdl-create-properties "SDL_CreateProperties" :uint32)
(define-sdl-function sdl-set-number-property "SDL_SetNumberProperty" sdl-bool
  (properties :uint32) (name :string) (value :int64))
(define-sdl-function sdl-destroy-properties "SDL_DestroyProperties" :void
  (properties :uint32))

(define-sdl-function sdl-free "SDL_free" :void (memory :pointer))
(define-sdl-function sdl-get-clipboard-text "SDL_GetClipboardText" :pointer)
(define-sdl-function sdl-set-clipboard-text "SDL_SetClipboardText" sdl-bool
  (text :string))
(define-sdl-function sdl-get-primary-selection-text
    "SDL_GetPrimarySelectionText" :pointer)
(define-sdl-function sdl-set-primary-selection-text
    "SDL_SetPrimarySelectionText" sdl-bool
  (text :string))

;;; Signal an error with the message that SDL has for the most recent
;;; failure in this thread.
(defun sdl-failure (operation)
  (error 'sdl-error
	 :message (format nil "~a failed: ~a" operation (sdl-get-error))))
