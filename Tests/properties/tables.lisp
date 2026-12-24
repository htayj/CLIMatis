(cl:in-package #:clim3-properties)

;;; A table descriptor is a list of rows of cells, and a cell is a list of the
;;; sprawls of its two dimensions. A column descriptor is a list of an alignment
;;; and a smallest width. The rows are cut or repeated to the number of columns.

(defun gen-cell ()
  (generator (tuple (gen-sprawl) (gen-sprawl))))

(defun gen-cells ()
  (generator (list (gen-cell) :min-length 1 :max-length 6)))

(defun gen-columns ()
  (generator (list (tuple (gen-member :left :center :right :fill)
                          (frequency (2 (gen-member 0)) (1 (gen-integer-in 0 80))))
                   :min-length 1 :max-length 4)))

(defun cell-rows (cells column-count)
  "A list of rows of COLUMN-COUNT elements of CELLS, each element at least once."
  (loop with cells = (coerce cells 'vector)
        for row from 0 below (ceiling (length cells) column-count)
        collect (loop for column from 0 below column-count
                      collect (aref cells (mod (+ (* row column-count) column)
                                               (length cells))))))

(defun make-cell (cell)
  (make-instance 'clim3:frame :hsprawl (realize (first cell))
                              :vsprawl (realize (second cell))))

(defun column-initargs (columns)
  (loop for (align min-width) in columns
        collect (list :align align :min-width min-width)))

(defun preferred-size (sprawl)
  (clim3-sprawl:size (realize sprawl)))

(defun running-positions (sizes spacing)
  (loop for position = 0 then (+ position size spacing)
        for size in sizes
        collect position))

(defun sum-with-spacing (sizes spacing)
  (+ (reduce #'+ sizes) (* spacing (1- (length sizes)))))

(defun expected-cell-rectangle (align cell hpos vpos width height)
  "The rectangle of a cell in the table, given the area that it is aligned in."
  (let ((cell-width (preferred-size (first cell)))
        (cell-height (preferred-size (second cell))))
    (if (eq align :fill)
        (list hpos vpos width height)
        (list (+ hpos (ecase align
                        (:left 0)
                        (:center (floor (- width cell-width) 2))
                        (:right (- width cell-width))))
              (+ vpos (floor (- height cell-height) 2))
              cell-width cell-height))))

(defun rectangle-in-root (zone)
  (multiple-value-bind (hpos vpos) (zone-origin zone)
    (list hpos vpos (clim3:width zone) (clim3:height zone))))

(defproperty tables.cells-are-where-a-reference-puts-them
    ((cells (gen-cells))
     (columns (gen-columns))
     (header-p (gen-boolean))
     (hspacing (gen-integer-in 0 12))
     (vspacing (gen-integer-in 0 12)))
    (:suite :clim3.properties.tables)
  (when (or (null cells) (null columns))
    (discard))
  (let* ((rows (cell-rows cells (length columns)))
         (zones (loop for row in rows collect (mapcar #'make-cell row)))
         (table (clim3:table (if header-p (rest zones) zones)
                             :header (and header-p (first zones))
                             :columns (column-initargs columns)
                             :hspacing hspacing :vspacing vspacing))
         (widths (loop for (nil min-width) in columns
                       for column from 0
                       collect (loop for row in rows
                                     maximize (max min-width
                                                   (preferred-size
                                                    (first (nth column row)))))))
         (heights (loop for row in rows
                        collect (loop for cell in row
                                      maximize (preferred-size (second cell)))))
         (width (sum-with-spacing widths hspacing))
         (height (sum-with-spacing heights vspacing)))
    (zone-sprawl-values table)
    (holds (equal (multiple-value-list (clim3:natural-size table))
                  (list width height)))
    (clim3-ext:impose-size table width height)
    (lay-out-below table)
    (loop for row in rows
          for zone-row in zones
          for vpos in (running-positions heights vspacing)
          for row-height in heights
          do (loop for cell in row
                   for zone in zone-row
                   for (align) in columns
                   for hpos in (running-positions widths hspacing)
                   for column-width in widths
                   do (holds (equal (rectangle-in-root zone)
                                    (expected-cell-rectangle
                                     align cell hpos vpos
                                     column-width row-height)))))))

;;; Whatever the size of the table, the cells of a column are aligned, and the
;;; columns and the space between them fill the table.

(defproperty tables.columns-fill-the-table
    ((cells (gen-cells))
     (columns (gen-columns))
     (hspacing (gen-integer-in 0 12))
     (vspacing (gen-integer-in 0 12))
     (width (gen-integer-in 0 400))
     (height (gen-integer-in 0 400)))
    (:suite :clim3.properties.tables)
  (when (or (null cells) (null columns))
    (discard))
  (let* ((rows (cell-rows cells (length columns)))
         (table (clim3:table (loop for row in rows collect (mapcar #'make-cell row))
                             :columns (column-initargs columns)
                             :hspacing hspacing :vspacing vspacing))
         (children (clim3:children table)))
    (zone-sprawl-values table)
    (clim3-ext:impose-size table width height)
    (lay-out-below table)
    (flet ((check (count other-count child position size spacing available)
             (let ((positions (loop for index below count
                                    collect (funcall position (funcall child index 0))))
                   (sizes (loop for index below count
                                collect (funcall size (funcall child index 0)))))
               (holds (equal positions (running-positions sizes spacing)))
               (holds (= (sum-with-spacing sizes spacing)
                         (max available (* spacing (1- count)))))
               (loop for index below count
                     for expected-position in positions
                     for expected-size in sizes
                     do (loop for other below other-count
                              for zone = (funcall child index other)
                              do (holds (= (funcall position zone) expected-position))
                                 (holds (= (funcall size zone) expected-size)))))))
      (check (length columns) (length rows)
             (lambda (column row) (aref children row column))
             #'clim3:hpos #'clim3:width hspacing width)
      (check (length rows) (length columns)
             (lambda (row column) (aref children row column))
             #'clim3:vpos #'clim3:height vspacing height))))

;;; A table with rows of different lengths, with a cell that is in use or with
;;; one that occurs twice, is refused, and no cell gets a parent.

(defproperty tables.refused-table-changes-nothing
    ((row-count (gen-integer-in 1 4))
     (column-count (gen-integer-in 1 4))
     (position (gen-natural))
     (fault (gen-member :short-row :connected :twice :columns)))
    (:suite :clim3.properties.tables)
  (let* ((zones (loop repeat (* row-count column-count) collect (clim3:brick 5 5)))
         (index (mod position (length zones)))
         (extra (clim3:brick 5 5))
         (parent (clim3:wrap extra))
         (rows (loop for rest on zones by (lambda (rest) (nthcdr column-count rest))
                     collect (subseq rest 0 column-count)))
         (row (nth (floor index column-count) rows))
         (columns nil))
    (when (and (member fault '(:short-row :twice)) (= (length zones) 1))
      (discard))
    (when (and (eq fault :short-row) (= row-count 1))
      (discard))
    (ecase fault
      (:short-row (setf (nth (floor index column-count) rows) (rest row)))
      (:connected (setf (nth (mod index column-count) row) extra))
      (:twice (setf (nth (mod index column-count) row)
                    (nth (mod (1+ index) (length zones)) zones)))
      (:columns (setf columns (make-list (1+ column-count) :initial-element '()))))
    (holds (not (accepted-p (lambda () (clim3:table rows :columns columns)))))
    (holds (every #'null (mapcar #'clim3-ext:parent zones)))
    (holds (eq (clim3-ext:parent extra) parent))))

(defproperty tables.items-fill-one-row-after-the-other
    ((sizes (list (gen-integer-in 0 30)))
     (columns (gen-integer-in 1 6))
     (hspacing (gen-integer-in 0 12))
     (vspacing (gen-integer-in 0 12)))
    (:suite :clim3.properties.tables)
  (let* ((items (loop for size in sizes collect (clim3:brick size 10)))
         (zone (clim3:item-list items :columns columns
                                      :hspacing hspacing :vspacing vspacing)))
    (zone-sprawl-values zone)
    (multiple-value-call #'clim3-ext:impose-size zone (clim3:natural-size zone))
    (lay-out-below zone)
    (loop for item in items
          for index from 0
          for (row column) = (multiple-value-list (floor index columns))
          for (hpos vpos width height) = (rectangle-in-root item)
          for size in sizes
          do (holds (equal (list width height) (list size 10)))
             (holds (= vpos (* row (+ 10 vspacing))))
             (holds (= hpos
                       (loop for before below column
                             sum (+ hspacing
                                    (loop for size in (nthcdr before sizes)
                                            by (lambda (rest) (nthcdr columns rest))
                                          maximize size))))))))

;;; Row zones. The pointer is in the cell and in the zone of the row, which is
;;; found from the vertical position alone.

(defproperty tables.rows-contain-their-cells
    ((heights (list (gen-integer-in 0 15) :min-length 1 :max-length 6))
     (widths (list (gen-integer-in 0 20) :min-length 1 :max-length 4))
     (header-p (gen-boolean))
     (skipped (gen-integer-in 0 6))
     (spacing (gen-integer-in 0 6))
     (positions (list (tuple (gen-integer-in 0 109) (gen-integer-in 0 129)))))
    (:suite :clim3.properties.tables)
  ;; The largest table fits, so that the rows have their natural sizes.
  (with-connected-zone (root port entry '(:empty) 110 130)
    (let* ((rows (loop for height in heights
                       for row from 0
                       collect (loop for width in widths
                                     for column from 0
                                     collect (clim3:brick
                                              width height
                                              (make-instance 'probe-zone
                                                             :id (list row column))))))
           (header-count (if header-p 1 0))
           (table (clim3:table
                   (if header-p (rest rows) rows)
                   :header (and header-p (first rows))
                   :columns (loop for nil in widths collect '(:align :fill))
                   :hspacing spacing :vspacing spacing
                   :row-zone (lambda (index)
                               (if (= index skipped)
                                   nil
                                   (make-instance 'probe-zone
                                                  :id (+ index header-count)))))))
      (setf (clim3:children root)
            (clim3:top-left (clim3:hsnug (clim3:vsnug table))))
      (clim3-framebuffer:update-entry entry)
      (let ((total-width (sum-with-spacing widths spacing)))
        (loop for (hpos vpos) in positions
              do (clim3-framebuffer:handle-pointer-position entry hpos vpos)
                 (flet ((index-at (position sizes)
                          (loop for start in (running-positions sizes spacing)
                                for size in sizes
                                for index from 0
                                when (< -1 (- position start) size) return index)))
                   (let* ((row (and (< hpos total-width) (index-at vpos heights)))
                          (column (index-at hpos widths))
                          (row-zone-p (and row (>= row header-count)
                                           (/= (- row header-count) skipped))))
                     (classify (cond ((null row) :no-row)
                                     ((null row-zone-p) :row-without-zone)
                                     (column :cell)
                                     (t :between-cells)))
                     (holds (null (set-exclusive-or
                                   (mapcar #'probe-id (entered-zones *zone-log*))
                                   (append (and row column (list (list row column)))
                                           (and row-zone-p (list row)))
                                   :test #'equal)))))))
      (when (> (length rows) header-count)
        (holds (not (accepted-p
                     (lambda ()
                       (setf (clim3:children table)
                             (make-array (list 0 (length widths))))))))))))
