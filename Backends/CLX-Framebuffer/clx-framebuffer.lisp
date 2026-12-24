(in-package #:clim3-clx-framebuffer)

(defclass clx-framebuffer-port (clim3-framebuffer:framebuffer-port)
  ((%display :accessor display)
   (%screen :accessor screen)
   (%root :accessor root)
   (%white :accessor white)
   (%black :accessor black)))

(defmethod clim3:make-port ((display-server (eql :clx-framebuffer)))
  (let ((port (make-instance 'clx-framebuffer-port)))
    (setf (display port) (xlib:open-default-display))
    (setf (xlib:display-after-function (display port))
	  #'xlib:display-finish-output)
    (setf (screen port) (car (xlib:display-roots (display port))))
    (setf (white port) (xlib:screen-white-pixel (screen port)))
    (setf (black port) (xlib:screen-black-pixel (screen port)))
    (setf (root port) (xlib:screen-root (screen port)))
    port))

(clim3-ext:register-display-server
 :clx-framebuffer 10
 (lambda ()
   (let ((display (uiop:getenv "DISPLAY")))
     (and (not (null display)) (string/= display "")))))

(defclass clx-zone-entry (clim3-framebuffer:zone-entry)
  ((%gcontext :accessor gcontext)
   (%window :accessor window)
   (%image :initform nil :accessor image)))

(defmethod clim3-framebuffer:make-zone-entry
    ((port clx-framebuffer-port) zone)
  (make-instance 'clx-zone-entry :port port :zone zone))

(defmethod clim3-framebuffer:realize-zone-entry
    ((port clx-framebuffer-port) (entry clx-zone-entry) width height)
  (setf (window entry)
	(xlib:create-window :parent (root port)
			    :x 0 :y 0 :width width :height height
			    :class :input-output
			    :visual :copy
			    :background (white port)
			    :bit-gravity :north-west
			    :event-mask
			    '(:key-press :key-release
			      :button-motion :button-press :button-release
			      :enter-window :leave-window
			      :exposure
			      :structure-notify
			      :pointer-motion)))
  (xlib:map-window (window entry))
  (setf (gcontext entry)
	(xlib:create-gcontext :drawable (window entry)
			      :background (white port)
			      :foreground (black port))))

(defmethod clim3-framebuffer:destroy-zone-entry
    ((port clx-framebuffer-port) (entry clx-zone-entry))
  (xlib:free-gcontext (gcontext entry))
  (xlib:destroy-window (window entry))
  (when (null (clim3-framebuffer:zone-entries port))
    (xlib:close-display (display port))))

(defmethod clim3-framebuffer:entry-size
    ((port clx-framebuffer-port) (entry clx-zone-entry))
  (values (xlib:drawable-width (window entry))
	  (xlib:drawable-height (window entry))))

(defmethod clim3-framebuffer:present
    ((port clx-framebuffer-port) (entry clx-zone-entry) pixel-array)
  (let ((height (array-dimension pixel-array 0))
	(width (array-dimension pixel-array 1)))
    (unless (and (not (null (image entry)))
		 (eq (xlib:image-z-pixarray (image entry)) pixel-array))
      (setf (image entry)
	    (xlib:create-image :bits-per-pixel 32
			       :data pixel-array
			       :depth 24
			       :width width :height height
			       :format :z-pixmap)))
    (xlib:put-image (window entry) (gcontext entry) (image entry)
		    :x 0 :y 0 :width width :height height)))

(defun track-pointer (entry)
  (multiple-value-bind (hpos vpos) (xlib:pointer-position (window entry))
    (clim3-framebuffer:handle-pointer-position entry hpos vpos)))

(defun update (entry)
  (clim3-framebuffer:update-entry entry :force t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keycodes, keysyms, etc.

(defparameter *modifier-names*
  #(:shift :lock :control :meta :hyper :super :modifier-4 :modifier-5))

(defparameter +shift-mask+      #b00000001)
(defparameter +lock-mask+       #b00000010)
(defparameter +control-mask+    #b00000100)
(defparameter +meta-mask+       #b00001000)
(defparameter +hyper-mask+      #b00010000)
(defparameter +super-mask+      #b00100000)
(defparameter +modifier-4-mask+ #b01000000)
(defparameter +modifier-5-mask+ #b10000000)

(defun modifier-names (mask)
  (loop for i from 0 below 8
	when (plusp (logand (ash 1 i) mask))
	  collect (aref *modifier-names* i)))

(defun keycode-is-modifier-p (port keycode)
  (some (lambda (modifiers)
	  (member keycode modifiers))
	(multiple-value-list (xlib:modifier-mapping (display port)))))

(defmethod clim3-ext:standard-key-decoder
    ((port clx-framebuffer-port) keycode modifiers)
  (if (keycode-is-modifier-p port keycode)
      nil
      (let ((keysyms (vector (xlib:keycode->keysym (display port) keycode 0)
			     (xlib:keycode->keysym (display port) keycode 1)
			     (xlib:keycode->keysym (display port) keycode 2)
			     (xlib:keycode->keysym (display port) keycode 3))))
	(cond ((= (aref keysyms 0) (aref keysyms 1))
	       ;; FIXME: do this better
	       (if (= (aref keysyms 0) 65293)
		   (cons #\Return
			 (modifier-names modifiers))
		   (cons (code-char (aref keysyms 0))
			 (modifier-names modifiers))))
	      ((plusp (logand +shift-mask+ modifiers))
	       (cons (code-char (aref keysyms 1))
		     (modifier-names
		      (logandc2 modifiers +shift-mask+))))
	      (t
	       (cons (code-char (aref keysyms 0))
		     (modifier-names modifiers)))))))

(defmethod clim3-ext:standard-button-decoder
    ((port clx-framebuffer-port) button-code modifiers)
  (cons (ecase button-code
	  (1 :button-1)
	  (2 :button-2)
	  (3 :button-3)
	  (4 :button-4)
	  (5 :button-5))
	(modifier-names modifiers)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Handling events.

;;; The number of seconds to wait for an event before looking for
;;; functions that other threads have posted.  Waiting for both at once
;;; is not possible with CLX.
(defparameter *poll-seconds* 0.02)

;;; The number of seconds to spend calling functions before the windows
;;; are updated.
(defparameter *batch-seconds* 1/100)

;;; Return the number of functions that were called.
(defun call-posted-functions (port)
  (let ((deadline (+ (get-internal-real-time)
		     (* *batch-seconds* internal-time-units-per-second)))
	(count 0))
    (loop while (clim3-framebuffer:call-posted-function port)
	  do (incf count)
	  until (>= (get-internal-real-time) deadline))
    (unless (zerop count)
      (clim3-framebuffer:update-entries port))
    count))

(defmethod clim3:event-loop ((port clx-framebuffer-port))
  (let ((clim3:*port* port))
    (flet ((find-entry (window)
	     (find window (clim3-framebuffer:zone-entries port)
		   :test #'eq :key #'window)))
      ;; A function that transferred control out of an earlier invocation
      ;; can have modified the zones.
      (clim3-framebuffer:update-entries port)
      (loop do (let ((event (xlib:event-case
				((display port)
				 :timeout (if (zerop (call-posted-functions port))
					      *poll-seconds*
					      0))
			      (:key-press
			       (window code state)
			       `(:key-press ,window ,code ,state))
			      (:key-release
			       (window code state)
			       `(:key-release ,window ,code ,state))
			      (:button-press
			       (window code state)
			       `(:button-press ,window ,code ,state))
			      (:button-release
			       (window code state)
			       `(:button-release ,window ,code ,state))
			      (:exposure
			       (window)
			       `(:exposure ,window))
			      (:enter-notify
			       (window)
			       `(:enter-notify ,window))
			      (:leave-notify
			       (window)
			       `(:leave-notify ,window))
			      (:motion-notify
			       (window display)
			       `(:motion-notify ,display ,window))
			      (t
			       ()
			       `(:other)))))
		 (cond  ((null event)
			 nil)
			((eq (car event) :other)
			 (loop for entry in (copy-list
					     (clim3-framebuffer:zone-entries port))
			       do (track-pointer entry)
				  (update entry)))
			((eq (car event) :motion-notify)
			 (let ((display (cadr event)))
			   (when (null (xlib:event-listen display))
			     (let ((entry (find-entry (caddr event))))
			       (unless (null entry)
				 (track-pointer entry)
				 (update entry))))))
			(t
			 (let ((entry (find-entry (cadr event))))
			   (unless (null entry)
			     (if (eq (car event) :leave-notify)
				 (clim3-framebuffer:handle-pointer-leave entry)
				 (track-pointer entry))
			     (ecase (car event)
			       (:key-press
				(destructuring-bind (code state) (cddr event)
				  (clim3:handle-key-press
				   clim3:*key-handler* code state)))
			       (:key-release
				(destructuring-bind (code state) (cddr event)
				  (clim3:handle-key-release
				   clim3:*key-handler* code state)))
			       (:button-press
				(destructuring-bind (code state) (cddr event)
				  (clim3:handle-button-press
				   clim3:*button-handler* code state)))
			       (:button-release
				(destructuring-bind (code state) (cddr event)
				  (clim3:handle-button-release
				   clim3:*button-handler* code state)))
			       ((:exposure :enter-notify :leave-notify)
				nil))
			     (update entry))))))))))
