(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class COLLECTOR.
;;;
;;; A collector is a sink that makes a zone out of the output.  The zone is
;;; a single row as long as that is possible.  When a line ends, or when a
;;; block is added, the contents of the row move to the first line of a
;;; transcript.

(defclass collector ()
  ((%layers :initarg :layers :initform :unsupplied :reader layers)
   (%style :initarg :style :reader style)
   (%color :initarg :color :reader color)
   (%wrap-p :initarg :wrap-p :initform nil :reader wrap-p)
   (%line-format :initform nil :accessor clim3-ext:sink-line-format)
   ;; The class of a row that does not wrap, and more initargs for it.
   (%line-class :initarg :line-class :initform 'line :reader line-class)
   (%line-initargs :initarg :line-initargs :initform '()
		   :reader line-initargs)
   ;; Either NIL, a row, or a transcript.
   (%zone :initform nil :accessor zone)))

(defun make-collector-row (collector)
  (let* ((format (clim3-ext:sink-line-format collector))
	 (wrap-p (wrap-p collector))
	 (row-format (row-format format wrap-p)))
    (ecase (row-class format wrap-p)
      (clim3:paragraph
       (make-instance 'clim3:paragraph
         :layers (layers collector) :style (style collector) :color (color collector)
	 :line-format row-format))
      (line
       (apply #'make-instance (line-class collector)
              :layers (layers collector) :style (style collector) :line-format row-format
	      (line-initargs collector))))))

;;; Return the row or the transcript that all of the output is in.
(defun collected-zone (collector)
  (or (zone collector)
      (setf (zone collector) (make-collector-row collector))))

(defun ensure-transcript (collector)
  (let ((zone (zone collector)))
    (unless (typep zone 'clim3:transcript)
      (setf (zone collector)
            (layered-transcript (if (eq (layers collector) :unsupplied)
                                    (local-layers nil (style collector) (color collector))
                                    (layers collector))
                                (wrap-p collector)))
      (unless (null zone)
	(setf (clim3-ext:sink-line-format (zone collector)) (line-format zone))
	(move-items zone (ensure-open-line (zone collector)))))
    (setf (clim3-ext:sink-line-format (zone collector))
	  (clim3-ext:sink-line-format collector))
    (zone collector)))

(defun collecting-row-p (collector)
  (not (typep (zone collector) 'clim3:transcript)))

(defmethod clim3-ext:append-text
    ((sink collector) string start end style color)
  (when (< start end)
    (if (collecting-row-p sink)
	(append-chars (collected-zone sink) string start end style color)
	(clim3-ext:append-text
	 (ensure-transcript sink) string start end style color))))

(defmethod clim3-ext:append-zone ((sink collector) zone)
  (clim3-ext:check-unconnected (list zone))
  (if (collecting-row-p sink)
      (append-child (collected-zone sink) zone)
      (clim3-ext:append-zone (ensure-transcript sink) zone)))

(defmethod clim3-ext:append-block ((sink collector) zone)
  (clim3-ext:append-block (ensure-transcript sink) zone))

(defmethod clim3-ext:append-tab ((sink collector) position)
  (if (collecting-row-p sink)
      (append-stop (collected-zone sink) position)
      (clim3-ext:append-tab (ensure-transcript sink) position)))

(defmethod clim3-ext:end-line ((sink collector))
  (clim3-ext:end-line (ensure-transcript sink)))

(defmethod clim3-ext:sink-column ((sink collector))
  (let ((zone (zone sink)))
    (cond ((null zone) 0)
	  ((collecting-row-p sink) (column zone))
	  (t (clim3-ext:sink-column zone)))))

(defmethod clim3-ext:sink-start-line-p ((sink collector))
  (let ((zone (zone sink)))
    (cond ((null zone) t)
	  ((collecting-row-p sink) (zerop (length (items zone))))
	  (t (clim3-ext:sink-start-line-p zone)))))

(defmethod clim3-ext:sink-defaults ((sink collector))
  (layered-defaults sink))

(defmethod clim3-ext:clear-sink ((sink collector))
  (let ((zone (zone sink)))
    (cond ((null zone) nil)
	  ((collecting-row-p sink) (clear-row zone))
	  (t (clim3-ext:clear-sink zone))))
  (setf (zone sink) nil))
