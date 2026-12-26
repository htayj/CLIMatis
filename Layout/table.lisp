(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TABLE.
;;;
;;; A table is a grid with space between the rows and between the
;;; columns.  In contrast to an ordinary grid, each column is at least as
;;; wide as its widest cell, and each row is at least as high as its
;;; highest cell, when the table has its natural size.

(defclass clim3:table (clim3:grid)
  ((%hspacing :initarg :hspacing :reader hspacing)
   (%vspacing :initarg :vspacing :reader vspacing)
   ;; A list with the smallest width of each column.
   (%min-widths :initarg :min-widths :reader min-widths)
   ;; Either NIL, or a vector with a zone for each row, or with NIL for a
   ;; row that has none.
   (%row-zones :initform nil :initarg :row-zones :reader row-zones)
   ;; Vectors with the vertical position and the height of each row, as of
   ;; the most recent layout.
   (%row-positions :initform #() :accessor row-positions)
   (%row-heights :initform #() :accessor row-heights)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Row zones.
;;;
;;; The zone of a row is behind the cells of the row.  It is as wide as
;;; the table and as high as the row, whatever its own sprawls are.  It is
;;; a child of the table and not a parent of the cells, but the pointer
;;; is inside it when it is inside one of the cells.

;;; The children are painted in this order, so the zones of the rows must
;;; come first.
(defmethod clim3-ext:map-over-children (function (zone clim3:table))
  (loop for row-zone across (or (row-zones zone) #())
	do (unless (null row-zone)
	     (funcall function row-zone)))
  (call-next-method))

(defmethod (setf clim3:children) :before (new-children (zone clim3:table))
  (unless (or (null (row-zones zone))
	      (/= (array-rank new-children) 2)
	      (= (array-dimension new-children 0) (length (row-zones zone))))
    (error "The number of rows of a table with row zones can not change.")))

;;; Return the index of the row at the vertical position VPOS, or NIL if
;;; there is none.  The positions are those of the last layout, and the table
;;; can have lost rows since then.
(defun row-at-position (table vpos)
  (let* ((vpos (clim3-ext:unit-at vpos))
	 (positions (row-positions table))
	 (low 0)
	 (high (min (length positions)
		    (array-dimension (clim3:children table) 0))))
    ;; The rows before LOW start at or above VPOS, and the ones from HIGH
    ;; on start below it.
    (loop while (< low high)
	  do (let ((middle (floor (+ low high) 2)))
	       (if (<= (aref positions middle) vpos)
		   (setf low (1+ middle))
		   (setf high middle))))
    (let ((row (1- low)))
      (if (and (>= row 0)
	       (< vpos (+ (aref positions row) (aref (row-heights table) row))))
	  row
	  nil))))

(defun map-over-cells-at-position (function table row hpos vpos)
  (let ((children (clim3:children table)))
    (loop for col from 0 below (array-dimension children 1)
	  for cell = (aref children row col)
	  for cell-hpos = (- hpos (clim3:hpos cell))
	  do (when (< -1 (clim3-ext:unit-at cell-hpos) (clim3:width cell))
	       (funcall function cell cell-hpos vpos)))))

(defmethod clim3-ext:map-over-children-at-position
    (function (zone clim3:table) hpos vpos)
  (let ((row (row-at-position zone vpos)))
    (unless (null row)
      (let ((row-zone (if (null (row-zones zone))
			  nil
			  (aref (row-zones zone) row)))
	    (row-vpos (- vpos (aref (row-positions zone) row))))
	(if (null row-zone)
	    (map-over-cells-at-position function zone row hpos row-vpos)
	    (funcall function row-zone hpos row-vpos))))))

;;; Any zone can be the zone of a row, so this method is not specialized.
(defmethod clim3-ext:map-over-children-at-position :before
    (function zone hpos vpos)
  (let ((parent (clim3-ext:parent zone)))
    (when (and (typep parent 'clim3:table)
	       (not (null (row-zones parent))))
      (let ((row (position zone (row-zones parent) :test #'eq)))
	(unless (null row)
	  (map-over-cells-at-position function parent row hpos vpos))))))

(defun total-spacing (spacing count)
  (* spacing (max 0 (1- count))))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:table))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let* ((children (clim3:children zone))
	 (row-count (array-dimension children 0))
	 (column-count (array-dimension children 1)))
    (setf (combined-cols zone)
	  (loop for col from 0 below column-count
		for min-width = (or (nth col (min-widths zone)) 0)
		collect (clim3-sprawl:combine-by-maximum
			 (cons (clim3-sprawl:sprawl min-width min-width min-width)
			       (loop for row from 0 below row-count
				     collect (clim3:hsprawl
					      (aref children row col)))))))
    (setf (clim3-ext:hsprawl zone)
	  (if (zerop (array-total-size children))
	      (clim3-sprawl:sprawl 0 0 nil)
	      (add-to-sprawl
	       (clim3-sprawl:combine-in-series (combined-cols zone))
	       (total-spacing (hspacing zone) column-count))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:table))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (let* ((children (clim3:children zone))
	 (row-count (array-dimension children 0))
	 (column-count (array-dimension children 1)))
    (setf (combined-rows zone)
	  (loop for row from 0 below row-count
		collect (clim3-sprawl:combine-by-maximum
			 (loop for col from 0 below column-count
			       collect (clim3:vsprawl
					(aref children row col))))))
    (setf (clim3-ext:vsprawl zone)
	  (if (zerop (array-total-size children))
	      (clim3-sprawl:sprawl 0 0 nil)
	      (add-to-sprawl
	       (clim3-sprawl:combine-in-series (combined-rows zone))
	       (total-spacing (vspacing zone) row-count))))))

;;; Divide SIZE between SPRAWLS with SPACING between them, and return a
;;; list of positions and a list of sizes.
(defun positions-and-sizes (sprawls size spacing)
  (let ((sizes (clim3-sprawl:sizes-in-series
		sprawls
		(max 0 (- size (total-spacing spacing (length sprawls)))))))
    (values (loop for position = 0 then (+ position size spacing)
		  for size in sizes
		  collect position)
	    sizes)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:table) width)
  (clim3-ext:ensure-hsprawl-valid zone)
  (let ((widths (nth-value 1 (positions-and-sizes
			      (combined-cols zone) width (hspacing zone)))))
    (setf (combined-rows zone)
	  (row-vsprawls-for-widths (clim3:children zone) widths
				   #'clim3-sprawl:combine-by-maximum))
    (add-to-sprawl
     (clim3-sprawl:combine-in-series (combined-rows zone))
     (total-spacing (vspacing zone) (length (combined-rows zone))))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:table))
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:vsprawl-for-width zone (clim3:width zone))
  (let ((children (clim3:children zone)))
    (unless (zerop (array-total-size children))
      (multiple-value-bind (hpositions widths)
	  (positions-and-sizes
	   (combined-cols zone) (clim3:width zone) (hspacing zone))
	(multiple-value-bind (vpositions heights)
	    (positions-and-sizes
	     (combined-rows zone) (clim3:height zone) (vspacing zone))
	  (setf (row-positions zone) (coerce vpositions 'vector))
	  (setf (row-heights zone) (coerce heights 'vector))
	  (loop for row-zone across (or (row-zones zone) #())
		for vpos in vpositions
		for height in heights
		do (unless (null row-zone)
		     (setf (clim3-ext:hpos row-zone) 0)
		     (setf (clim3-ext:vpos row-zone) vpos)
		     (clim3-ext:impose-size row-zone
					    (clim3:width zone) height)))
	  (loop for row from 0
		for vpos in vpositions
		for height in heights
		do (loop for col from 0
			 for hpos in hpositions
			 for width in widths
			 do (let ((child (aref children row col)))
			      (setf (clim3-ext:hpos child) hpos)
			      (setf (clim3-ext:vpos child) vpos)
			      (clim3-ext:impose-size child width height)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function TABLE (constructor).
;;;
;;; ROWS is a list of rows, each of which is a list of zones.  HEADER is
;;; either NIL or a list of zones that make up an additional first row.
;;; All rows must have the same length.
;;;
;;; COLUMNS is either NIL or a list with one description for each column.
;;; Such a description is a list of keyword arguments.  The value of
;;; :ALIGN is one of :LEFT (the default), :CENTER, :RIGHT, and :FILL,
;;; where the last one means that the cells are as large as the column is
;;; wide and the row is high.  In all other cases, each cell has its
;;; natural size and is centered vertically.  The value of :MIN-WIDTH is
;;; the smallest width of the column.
;;;
;;; ROW-ZONE is either NIL or a function that is called with the index of
;;; each element of ROWS.  It returns NIL or a zone, for example a
;;; presentation of the object that the row is about.

;;; The key of a cell is given to the zone around it, which is the one that
;;; the other cells are siblings of.
(defun align-cell (zone align)
  (let ((aligned (ecase align
		   (:left (clim3:left zone))
		   (:center (clim3:center zone))
		   (:right (clim3:right zone))
		   (:fill zone))))
    (setf (clim3:key aligned) (clim3:key zone))
    aligned))

(defun parse-column (column)
  (destructuring-bind (&key (align :left) (min-width 0)) column
    (check-type align (member :left :center :right :fill))
    (check-type min-width (integer 0))
    (list align min-width)))

(defun make-row-zones (row-zone header-p row-count)
  (if (null row-zone)
      nil
      (coerce (append (if header-p (list nil) '())
		      (loop for index from 0 below row-count
			    collect (funcall row-zone index)))
	      'vector)))

(defun clim3:table (rows &key header columns (hspacing 8) (vspacing 2)
			   row-zone)
  (check-type hspacing (integer 0))
  (check-type vspacing (integer 0))
  (let* ((all-rows (mapcar #'coerce-to-list-of-zones
			   (if (null header) rows (cons header rows))))
	 (column-count (if (null all-rows)
			   (length columns)
			   (length (first all-rows))))
	 (columns (mapcar #'parse-column
			  (or columns
			      (make-list column-count :initial-element '())))))
    (loop for row in all-rows
	  do (unless (= (length row) column-count)
	       (error "The rows of a table must have the same length: ~s and ~s"
		      (first all-rows) row)))
    (unless (= (length columns) column-count)
      (error "There are ~d column descriptions but ~d columns."
	     (length columns) column-count))
    (clim3-ext:check-unconnected (loop for row in all-rows append row))
    (make-table all-rows columns hspacing vspacing
		(make-row-zones row-zone (not (null header)) (length rows)))))

(defun make-table (all-rows columns hspacing vspacing row-zones)
  (let ((column-count (length columns)))
    (clim3-ext:check-unconnected
     (append (remove nil (coerce row-zones 'list))
	     (loop for row in all-rows append row)))
    (make-instance 'clim3:table
      :row-zones row-zones
      :hspacing hspacing
      :vspacing vspacing
      :min-widths (mapcar #'second columns)
      :children
      (make-array
       (list (length all-rows) column-count)
       :initial-contents
       (loop for row in all-rows
	     collect (loop for zone in row
			   for (align) in columns
			   collect (align-cell zone align)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function ITEM-LIST.
;;;
;;; Return a table that shows the zones in the list ITEMS in COLUMNS
;;; columns.  The items fill one row after the other.

(defun clim3:item-list (items &key (columns 1) (align :left)
				(hspacing 8) (vspacing 2))
  (check-type columns (integer 1))
  (let ((items (coerce-to-list-of-zones items)))
    (clim3:table
     (loop for rest = items then (nthcdr columns rest)
	   until (null rest)
	   collect (loop for column from 0 below columns
			 collect (or (nth column rest) (clim3:wrap))))
     :columns (make-list columns :initial-element (list :align align))
     :hspacing hspacing
     :vspacing vspacing)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Updating a table.
;;;
;;; If the zone of a row has a key, then the entire row can move.  The
;;; cells of a row without such a zone correspond to those in the same
;;; place.  The key of a cell tells it from all other cells.

(defmethod clim3-ext:slot-roles append ((zone clim3:table))
  '((%row-zones :derived) (%row-positions :derived) (%row-heights :derived)))

(defun existing-row-zones (table)
  (remove nil (coerce (row-zones table) 'list)))

(defmethod clim3-ext:described-children ((zone clim3:table))
  (append (existing-row-zones zone)
	  (clim3-update::matrix-zones (clim3:children zone))))

(defmethod clim3-ext:sibling-groups ((zone clim3:table))
  (list (existing-row-zones zone)
	(clim3-update::matrix-zones (clim3:children zone))))

;;; Return a function that maps the index of a row of NEW to the index of
;;; the row of OLD that corresponds to it, or to NIL.  The Nth row without a
;;; key corresponds to the Nth one without a key.
(defun row-map (old new)
  (if (or (null (row-zones new)) (null (row-zones old)))
      #'identity
      (let ((with-key (make-hash-table :test #'equal))
	    (without-key '())
	    (map (make-array (length (row-zones new)))))
	(flet ((row-key (row-zone)
		 (if (null row-zone) nil (clim3:key row-zone))))
	  (loop for row-zone across (row-zones old)
		for row from 0
		for key = (row-key row-zone)
		do (if (null key)
		       (push row without-key)
		       (setf (gethash key with-key) row)))
	  (setf without-key (nreverse without-key))
	  (loop for row-zone across (row-zones new)
		for row from 0
		for key = (row-key row-zone)
		do (setf (aref map row)
			 (if (null key)
			     (pop without-key)
			     (gethash key with-key))))
	  (lambda (row) (aref map row))))))

(defmethod clim3-ext:visit-children ((old clim3:table) new)
  (multiple-value-bind (different-row-p moved-row-p)
      (clim3-update::visit-siblings (existing-row-zones old)
				    (existing-row-zones new) old)
    (multiple-value-bind (different-p moved-p)
	(clim3-update::visit-matrix (clim3:children old) (clim3:children new)
				    (row-map old new) old)
      (values (or different-row-p different-p)
	      (or moved-row-p moved-p
		  (not (equal (map 'list #'null (row-zones old))
			      (map 'list #'null (row-zones new)))))))))

(defun install-row-zones (zone new)
  (let ((old-zones (if (eq zone new) '() (existing-row-zones zone)))
	(new-zones (if (null (row-zones new))
		       nil
		       (map 'vector
			    (lambda (row-zone)
			      (if (null row-zone)
				  nil
				  (clim3-ext:successor-for row-zone zone)))
			    (row-zones new)))))
    (unless (equalp new-zones (row-zones zone))
      (clim3-ext:note-changed zone))
    (setf (slot-value zone '%row-zones) new-zones)
    (loop for row-zone in old-zones
	  do (unless (find row-zone new-zones :test #'eq)
	       (when (eq (clim3-ext:parent row-zone) zone)
		 (setf (clim3-ext:parent row-zone) nil))))
    (loop for row-zone in (existing-row-zones zone)
	  do (when (null (clim3-ext:parent row-zone))
	       (setf (clim3-ext:parent row-zone) zone)))))

(defmethod clim3-ext:install-children ((zone clim3:table) new)
  (install-row-zones zone new)
  (call-next-method))
