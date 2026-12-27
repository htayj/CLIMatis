(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class COLLECTOR.
;;;
;;; A collector is a sink that makes a zone out of the output.  The zone is
;;; a single row as long as that is possible.  When a line ends, or when a
;;; block is added, the row turns into the first line of a transcript.

(defclass collector ()
  ((%row :initarg :row :reader row)
   (%color :initarg :color :reader color)
   (%wrap-p :initarg :wrap-p :reader wrap-p)
   ;; This is NIL as long as ROW has all of the output.
   (%transcript :initform nil :accessor collected-transcript)))

(defun make-collector (row color wrap)
  (make-instance 'collector :row row :color color :wrap-p wrap))

(defun collected-zone (collector)
  (or (collected-transcript collector)
      (row collector)))

(defun ensure-transcript (collector)
  (or (collected-transcript collector)
      (let* ((row (row collector))
	     (transcript (clim3:transcript :style (style row)
					   :color (color collector)
					   :wrap (wrap-p collector))))
	(unless (zerop (length (items row)))
	  (move-items row (ensure-open-line transcript)))
	(setf (collected-transcript collector) transcript))))

(defmethod clim3-ext:append-text
    ((sink collector) string start end style color)
  (if (null (collected-transcript sink))
      (append-chars (row sink) string start end style color)
      (clim3-ext:append-text
       (collected-transcript sink) string start end style color)))

(defmethod clim3-ext:append-zone ((sink collector) zone)
  (cond ((null (collected-transcript sink))
	 (clim3-ext:check-unconnected (list zone))
	 (append-child (row sink) zone))
	(t
	 (clim3-ext:append-zone (collected-transcript sink) zone))))

(defmethod clim3-ext:append-block ((sink collector) zone)
  (clim3-ext:append-block (ensure-transcript sink) zone))

(defmethod clim3-ext:end-line ((sink collector))
  (clim3-ext:end-line (ensure-transcript sink)))

(defmethod clim3-ext:sink-column ((sink collector))
  (if (null (collected-transcript sink))
      (column (row sink))
      (clim3-ext:sink-column (collected-transcript sink))))

(defmethod clim3-ext:sink-defaults ((sink collector))
  (values (style (row sink)) (color sink)))

(defmethod clim3-ext:clear-sink ((sink collector))
  (if (null (collected-transcript sink))
      (clear-row (row sink))
      (clim3-ext:clear-sink (collected-transcript sink)))
  (setf (collected-transcript sink) nil))
