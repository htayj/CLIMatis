(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tables and item lists written to a stream.
;;;
;;; The sink of the stream says what can be added next.  A cell or an
;;; item has an ordinary collector of its own, so it can contain anything
;;; that can be written to the stream, including another table.

(defclass report-collector (collector)
  ((%kind :initarg :kind :reader report-kind)
   ;; Completed rows or zones, most recent first.
   (%parts :initform '() :accessor report-parts)
   (%header :initform nil :accessor report-header)))

(defun collect-report (stream kind thunk finish)
  (let ((collector (make-instance 'report-collector
		     :kind kind :layers (layers stream) :style (style stream) :color (color stream))))
    (call-with-sink
     stream collector
     (lambda ()
       (funcall thunk)
       (unless (null (zone collector))
	 (error "Output in a ~s must be inside a cell or an item." kind))
       (setf (report-parts collector) (nreverse (report-parts collector)))
       (funcall finish collector)))))

(defun report-collector-for (stream kind)
  (let ((sink (sink stream)))
    (unless (and (typep sink 'report-collector) (eq (report-kind sink) kind))
      (error "Not collecting a ~s on ~s." kind stream))
    sink))

(defun collect-cell (stream kind thunk wrap)
  (let ((collector (report-collector-for stream kind))
	(cell (clim3-ext:call-with-output-to-zone stream thunk :wrap wrap)))
    (push cell (report-parts collector))
    cell))

;;; The header, if any, is the first row.  TABLE checks the lengths of
;;; the rows and the column descriptions before adopting the cells.
(defun clim3-ext:call-with-output-as-table
    (stream thunk &key columns (hspacing 8) (vspacing 2) row-zone)
  (flet ((finish (collector)
	   (clim3:table (report-parts collector)
			:header (report-header collector) :columns columns
			:hspacing hspacing :vspacing vspacing :row-zone row-zone)))
    (insert-zone-at-cursor stream (collect-report stream :table thunk #'finish)
			   :block t)))

;;; Execute BODY, which gives the rows of a table.  Insert the completed
;;; table as one block on STREAM and return it.  A transfer of control
;;; out of BODY leaves the output of STREAM alone.
(defmacro clim3:with-output-as-table ((stream &rest options) &body body)
  `(clim3-ext:call-with-output-as-table ,stream (lambda () ,@body) ,@options))

(defun clim3-ext:call-with-table-row (stream thunk &key header)
  (let ((table (report-collector-for stream :table)))
    (when (and header (or (report-header table) (report-parts table)))
      (error "Only the first row of a table can be a header."))
    (let ((row (collect-report stream :row thunk #'report-parts)))
      (when (null row)
	(error "A table row must have at least one cell."))
      (if header
	  (setf (report-header table) row)
	  (push row (report-parts table)))
      row)))

(defmacro clim3:with-table-row ((stream &key header) &body body)
  `(clim3-ext:call-with-table-row ,stream (lambda () ,@body) :header ,header))

(defun clim3-ext:call-with-table-cell (stream thunk &key wrap)
  (collect-cell stream :row thunk wrap))

;;; An empty body gives an empty cell, not a missing column.
(defmacro clim3:with-table-cell ((stream &key wrap) &body body)
  `(clim3-ext:call-with-table-cell ,stream (lambda () ,@body) :wrap ,wrap))

(defun clim3-ext:call-with-output-as-item-list
    (stream thunk &key (columns 1) (align :left) (hspacing 8) (vspacing 2))
  (flet ((finish (collector)
	   (clim3:item-list (report-parts collector) :columns columns :align align
			    :hspacing hspacing :vspacing vspacing)))
    (insert-zone-at-cursor stream (collect-report stream :item-list thunk #'finish)
			   :block t)))

;;; The items fill one row after the other, as in ITEM-LIST.
(defmacro clim3:with-output-as-item-list ((stream &rest options) &body body)
  `(clim3-ext:call-with-output-as-item-list ,stream (lambda () ,@body) ,@options))

(defun clim3-ext:call-with-list-item (stream thunk &key wrap)
  (collect-cell stream :item-list thunk wrap))

(defmacro clim3:with-list-item ((stream &key wrap) &body body)
  `(clim3-ext:call-with-list-item ,stream (lambda () ,@body) :wrap ,wrap))
