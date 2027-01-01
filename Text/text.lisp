(in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text zone.

(defun bidi-direction (base-direction)
  (ecase base-direction
    (:left-to-right :ltr)
    (:right-to-left :rtl)
    (:automatic :auto)))

(defun needs-bidi-p (string direction)
  (or (eq direction :rtl)
      (not (clim3-bidi:simple-ltr-p string :multiple-paragraphs-p t))))

;;; Each hard paragraph gets its own base level.  A stop separates fields
;;; on a line, so a caller can also restrict the range to one field.
(defun map-hard-paragraphs (function string direction start end)
  (flet ((separator-p (char) (eq (clim3-characters:bidi-class char) :b)))
    (loop while (< start end)
	  do (let* ((separator (position-if #'separator-p string :start start :end end))
		    (next (if separator (1+ separator) end))
		    (part (subseq string start next)))
	       (funcall function start part (clim3-bidi:resolve-paragraph part :direction direction))
	       (setf start next)))))

(defun map-displayed-characters (function string line)
  (clim3-bidi:map-visual-characters
   (lambda (i char level)
     (unless (member (char-code char) '(#x61c #x200e #x200f #x2066 #x2067 #x2068 #x2069))
       (funcall function i char level)))
   string line :combine-marks t))

(defclass text (clim3:monochrome)
  ((%style :initarg :style :initform nil :reader local-style)
   (clim3-graphics::%ink :initform nil :reader local-ink)
   (%rendition :initarg :rendition :initform nil :reader clim3-ext:text-rendition)
   (%base-direction :initarg :base-direction :initform :left-to-right :reader base-direction)
   (%display :initform nil :reader display)
   (%chars :initarg :chars
	   :initform (make-array 0 :element-type 'character)
	   :reader chars)))

(defun text-value (zone)
  (resolve-layers (local-layers (clim3-ext:text-rendition zone)
                                (local-style zone) (local-ink zone))
                  zone))

(defmethod style ((zone text))
  (clim3:rendition-text-style (text-value zone)))

(defmethod clim3:ink ((zone text))
  (clim3:rendition-foreground-ink (text-value zone)))

(defmethod clim3-ext:refresh-rendition ((zone text))
  (when clim3::*rendition-metrics-changed-p*
    (when (clim3-zone::hsprawl-computed-p zone) (setf (clim3:hsprawl zone) nil))
    (when (clim3-zone::vsprawl-computed-p zone) (setf (clim3:vsprawl zone) nil))))

;;; Keep CHARS in logical order for copying and updating.  Only a zone
;;; that needs reordering has a second string.
(defmethod initialize-instance :after ((zone text) &key)
  (let ((direction (bidi-direction (base-direction zone))) (string (chars zone)))
    (when (needs-bidi-p string direction)
      (setf (slot-value zone '%display)
	    (with-output-to-string (stream)
	      (map-hard-paragraphs
	       (lambda (start part paragraph)
		 (declare (ignore start))
		 (map-displayed-characters
		  (lambda (i char level)
		    (declare (ignore i level))
		    (write-char char stream))
		  part (clim3-bidi:resolve-line paragraph)))
	       string direction 0 (length string)))))))

(defmethod clim3-ext:slot-roles append ((zone text))
  '((%display :description)))

(defun displayed-text (zone)
  (or (display zone) (chars zone)))

(defmethod (setf clim3-ext:parent) :after ((new-parent null) (zone text))
  (setf (clim3:hsprawl zone) nil)
  (setf (clim3:vsprawl zone) nil))

;;; The zone is wide enough for all of the ink, so the text starts to
;;; the right of the left edge of the zone if the first character
;;; sticks out to the left.
(defun horizontal-extents (port style chars)
  (multiple-value-bind (left right) (clim3:text-ink-extents port style chars)
    (values (min 0 left)
	    (max right (clim3:text-width port style chars)))))

(defmethod clim3-ext:compute-hsprawl ((zone text))
  (setf (clim3-ext:hsprawl zone)
	(multiple-value-bind (left right)
	    (horizontal-extents (clim3-ext:client zone)
				(style zone)
				(displayed-text zone))
	  (let ((width (- right left)))
	    (clim3-sprawl:sprawl width width width)))))

(defmethod clim3-ext:compute-vsprawl ((zone text))
  (setf (clim3-ext:vsprawl zone)
        (multiple-value-bind (above below) (run-dimensions (clim3-ext:client zone) (text-value zone))
          (let ((height (+ above below)))
            (clim3-sprawl:sprawl height height height)))))

;;; STRING is copied, so that it can be modified and then used for another
;;; zone.
(defun text (string style color &key (base-direction :left-to-right) rendition)
  (when rendition (clim3-ext:effective-rendition rendition))
  (make-instance 'text :style style :chars (copy-seq string) :color color :rendition rendition
		 :base-direction base-direction))

;;; The style can have components that come from the default style.
(defmethod clim3-ext:appearance ((zone text))
  (let ((value (text-value zone)))
    (list (displayed-text zone) (clim3:rendition-text-style value)
          (clim3-ext:text-rendition zone) (enclosing-layers zone)
          (clim3::rendition-environment) (feedback-ink zone)
          (mapcar #'clim3-color:ink-appearance (rendition-inks value)))))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone text))
  :clipped)

(defmethod clim3-ext:paint ((zone text))
  (let* ((string (displayed-text zone))
         (value (text-value zone))
         (*feedback-ink* (feedback-ink zone))
         (left (horizontal-extents clim3:*port* (clim3:rendition-text-style value) string))
         (baseline (run-dimensions clim3:*port* value)))
    (clim3:with-position ((- left) 0)
      (paint-run string value baseline t)
      (paint-run string value baseline))))

;;; The text starts at the left edge, and can be shorter than the zone.
(defmethod clim3-ext:areas-to-read ((zone text))
  (clim3-ext:ensure-hsprawl-valid zone)
  (list (list 0 0 (clim3-sprawl:size (clim3:hsprawl zone)) (clim3:height zone))))
