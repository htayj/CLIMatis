(cl:in-package #:clim3-gadgets)

(defun enclosing-output-surface (output)
  (loop for zone = (clim3-ext:parent output) then (clim3-ext:parent zone)
	while (clim3:zone-p zone)
	when (typep zone 'output-surface) return zone))

(defun invalidate-output-places (output)
  (let ((surface (enclosing-output-surface output)))
    (when surface (clear-output-selection surface))))

(defmethod clim3-ext:clear-sink :before ((output clim3:transcript))
  (invalidate-output-places output))

(defmethod clim3-ext:clear-sink :before ((output clim3:paragraph))
  (invalidate-output-places output))

(defmethod clim3-ext:take-over :after ((surface output-surface) new)
  (declare (ignore new))
  (clear-output-selection surface))

(defmethod (setf clim3-ext:parent) :before (parent (surface output-surface))
  (when (null parent) (clear-output-selection surface)))

(defmethod clim3:insert-zone :before ((output clim3:transcript) zone position)
  (declare (ignore zone))
  (unless (eql position (clim3:zone-count output))
    (invalidate-output-places output)))

;;; Clip before the tree can release a row, never after it has been reused.
(defmethod clim3:delete-zone :before ((output clim3:transcript) position)
  (let ((surface (enclosing-output-surface output)))
    (when surface
      (clrhash (output-edge-cache surface))
      (cond ((or (not (eq output (document-of surface))) (not (eql position 0))
		 (<= (clim3:zone-count output) 1))
	     (clear-output-selection surface))
	    (t
	     (let ((old (clim3:find-zone output 0)))
	       (flet ((gone (place) (and place (eq old (clim3-text::output-place-row place))))
		      (start () (clim3-text::output-place (clim3:find-zone output 1) 0)))
		 (let ((a (gone (output-anchor surface))) (b (gone (output-point surface))))
		   (cond ((and a b) (clear-output-selection surface))
			 (a (setf (output-anchor surface) (start)))
			 (b (setf (output-point surface) (start))))
		   (when (or a b) (output-changed surface))))))))))

;;; A left-sticky gap ceases to exist when the first new character is
;;; an accent.  Move before the base, not after the newly printed text.
(defun check-appended-accents (output string start end)
  (when (and (< start end) (clim3-characters:combining-p (char string start)))
    (let ((surface (enclosing-output-surface output)))
      (when surface
	(if (not (eq output (document-of surface)))
	    (clear-output-selection surface)
	    (let* ((tail (clim3-text::output-end output))
		   (row (clim3-text::output-place-row tail))
		   (index (- (clim3-text::output-place-index tail) (- end start))))
	      (flet ((snap (place)
		       (if (and place (eq row (clim3-text::output-place-row place))
				(= index (clim3-text::output-place-index place)))
			   (clim3-text::move-output-place output place -1)
			   place)))
		(setf (output-anchor surface) (snap (output-anchor surface))
		      (output-point surface) (snap (output-point surface)))
		(output-changed surface))))))))

(defmethod clim3-ext:append-text :after ((output clim3:transcript) string start end style color)
  (declare (ignore style color))
  (check-appended-accents output string start end))

(defmethod clim3-ext:append-text :after ((output clim3:paragraph) string start end style color)
  (declare (ignore style color))
  (check-appended-accents output string start end))
