(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The pixels of a zone as an image.
;;;
;;; The painting functions do not maintain an opacity.  Therefore, the
;;; zone is painted twice, on black and on white.  What the two results
;;; have in common comes from the zone, and the difference between them
;;; is the part of the background that remains visible.

;;; A port that has no windows.
(defclass offscreen-port (framebuffer-port) ())

;;; Return the pixel that has the values ON-BLACK and ON-WHITE after it
;;; has been painted on black and on white.
(defun solve-opacity (on-black on-white)
  (declare (type (unsigned-byte 32) on-black on-white))
  (flet ((channel (pixel position)
	   (ldb (byte 8 position) pixel)))
    (declare (inline channel))
    (let* ((difference (loop for position of-type (integer 0 16) in '(0 8 16)
			     sum (- (channel on-white position)
				    (channel on-black position))
			       of-type fixnum))
	   (opacity (max 0 (min 255 (- 255 (round difference 3))))))
      (if (zerop opacity)
	  0
	  (flet ((component (position)
		   (ash (min 255 (round (* 255 (channel on-black position))
					opacity))
			position)))
	    (logior (ash opacity 24)
		    (component 16) (component 8) (component 0)))))))

(defun paint-on (zone width height background)
  (let ((pixels (make-array (list height width)
			    :element-type '(unsigned-byte 32))))
    (paint-visible-area zone pixels background)
    pixels))

;;; WIDTH and HEIGHT are in units.
(defun transparent-pixels (zone port width height)
  (let* ((clim3:*port* port)
	 (scale (clim3-ext:scale zone))
	 (units-wide width)
	 (units-high height)
	 (width (edge (* scale width)))
	 (height (edge (* scale height))))
    (clim3-ext:impose-size zone units-wide units-high)
    (layout-visible-zones zone width height)
    (let ((on-black (paint-on zone width height 0))
	  (on-white (paint-on zone width height #xffffff)))
      (dotimes (i (* width height) on-black)
	(setf (row-major-aref on-black i)
	      (solve-opacity (row-major-aref on-black i)
			     (row-major-aref on-white i)))))))

;;; The entry is in the list of PORT while FUNCTION runs.  It gets there
;;; and goes in one step each, which can not be interrupted; FUNCTION can
;;; be, and so can the methods that are called when the zone gets its
;;; parent.  If what ran has given the zone another parent meanwhile, it
;;; keeps that one.
(defun call-with-temporary-connection (function zone port scale)
  (let ((entry (make-instance 'zone-entry :port port :zone zone))
	(mailbox (clim3-ext:event-queue port))
	(clim3:*port* port))
    (setf (window-scale entry) scale)
    (clim3-runtime:without-leaving
      (unwind-protect
	   (progn
	     (clim3-port:with-mailbox-locked (mailbox)
	       (push entry (zone-entries port)))
	     (clim3-runtime:with-leaving-allowed
	       (setf (clim3-ext:parent zone) port)
	       (funcall function)))
	(unwind-protect
	     (when (and (eq (clim3-ext:parent zone) port)
			(only-entry-of-its-zone-p port entry))
	       (setf (clim3-ext:parent zone) nil))
	  (clim3-port:with-mailbox-locked (mailbox)
	    (setf (zone-entries port) (remove entry (zone-entries port)))))))))

;;; Return an array of the kind that the function IMAGE accepts, with the
;;; pixels that ZONE paints.  Where ZONE paints nothing, the image is
;;; transparent.
;;;
;;; A zone that is not connected has the size WIDTH, HEIGHT, or its
;;; natural size, and it uses the text styles of PORT.  A connected zone
;;; keeps the size that it has.
;;;
;;; SCALE is the number of pixels that a unit of ZONE is wide and high.  The
;;; default is 1 if ZONE is not connected.  Otherwise it is the scale that
;;; ZONE has on the screen, and it can not be anything else.  The size of
;;; the image is the size in pixels of ZONE, rounded, with a half rounded
;;; down.
(defun clim3:zone-pixels (zone &key width height port scale)
  (check-type width (or null unsigned-byte))
  (check-type height (or null unsigned-byte))
  (check-type scale (or null (real (0))))
  (cond ((null (clim3-ext:parent zone))
	 (let ((port (or port (make-instance 'offscreen-port))))
	   (check-not-destroyed port)
	   (call-with-temporary-connection
	    (lambda ()
	      (clim3-ext:ensure-hsprawl-valid zone)
	      (clim3-ext:ensure-vsprawl-valid zone)
	      (multiple-value-bind (natural-width natural-height)
		  (clim3:natural-size zone)
		(transparent-pixels zone port
				    (or width natural-width)
				    (or height natural-height))))
	    zone port (rationalize (or scale 1)))))
	((not (typep (connected-port zone) 'framebuffer-port))
	 (error "The zone ~s has a parent, but it is not connected to a port."
		zone))
	((not (and (or (null width) (= width (clim3:width zone)))
		   (or (null height) (= height (clim3:height zone)))))
	 (error "The zone ~s is connected, so its size can not be changed from ~
		 ~d by ~d."
		zone (clim3:width zone) (clim3:height zone)))
	((not (or (null scale) (= (rationalize scale) (clim3-ext:scale zone))))
	 (error "The zone ~s is connected, so its scale can not be changed from ~
		 ~a to ~a."
		zone (clim3-ext:scale zone) scale))
	(t
	 (transparent-pixels zone (connected-port zone)
			     (clim3:width zone) (clim3:height zone)))))
