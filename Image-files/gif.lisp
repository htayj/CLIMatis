(cl:in-package #:clim3-image-files)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; GIF.  Only the first image of an animation is read.

(defun little-endian (octets position)
  (when (> (+ position 2) (length octets))
    (malformed "The file is truncated."))
  (logior (aref octets position) (ash (aref octets (1+ position)) 8)))

;;; Return a file that ends after the first image, after checking the
;;; sizes of the blocks.
(defun first-gif-image (octets)
  (let ((position 0))
    (labels ((next ()
	       (prog1 (big-endian octets position 1)
		 (incf position)))
	     (skip (count)
	       (when (> (incf position count) (length octets))
		 (malformed "The file is truncated.")))
	     (skip-blocks ()
	       (loop for size = (next)
		     until (zerop size)
		     do (skip size)))
	     (skip-colors (flags)
	       (when (logbitp 7 flags)
		 (skip (* 3 (expt 2 (1+ (ldb (byte 3 0) flags))))))))
      (check-size (little-endian octets 6) (little-endian octets 8))
      (skip 10)
      (let ((flags (next)))
	(skip 2)
	(skip-colors flags))
      (loop
	(ecase (next)
	  (#x21
	   (next)
	   (skip-blocks))
	  (#x2c
	   (check-size (little-endian octets (+ position 4))
		       (little-endian octets (+ position 6)))
	   (skip 8)
	   (skip-colors (next))
	   (unless (<= 2 (next) 8)
	     (malformed "The size of the codes is not valid."))
	   (skip-blocks)
	   (return)))))
    (concatenate 'octets (subseq octets 0 position) #(#x3b))))

(defun read-gif (octets)
  (let* ((stream (flexi-streams:make-in-memory-input-stream
		  (first-gif-image octets)))
	 (gif (skippy:read-data-stream stream))
	 (image (aref (skippy:images gif) 0))
	 (colors (or (skippy:color-table image)
		     (skippy:color-table gif)
		     (malformed "There are no colors.")))
	 (left (skippy:left-position image))
	 (top (skippy:top-position image))
	 (pixels (make-pixels (skippy:width gif) (skippy:height gif))))
    ;; The image can be smaller than the screen that it is a part of.
    (loop for row from 0 below (min (skippy:height image)
				    (- (skippy:height gif) top))
	  do (loop for column from 0 below (min (skippy:width image)
						(- (skippy:width gif) left))
		   for index = (skippy:pixel-ref image column row)
		   unless (eql index (skippy:transparency-index image))
		     do (setf (aref pixels (+ top row) (+ left column))
			      (logior #xff000000
				      (skippy:color-table-entry
				       colors index)))))
    pixels))

(clim3-ext:register-image-reader
 "GIF"
 (lambda (octets)
   (or (starts-with-p octets #(71 73 70 56 55 97))
       (starts-with-p octets #(71 73 70 56 57 97))))
 'read-gif)
