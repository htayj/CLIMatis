(cl:in-package #:clim3-demo-test)

(in-suite :table)

(define-standard-tests clim3-demo-table:table)

;;; Return a list of the widths of the cells in COLUMN.
(defun table-column-widths (demo column)
  (let ((cells (clim3:children (clim3:child (clim3-demo-table::grid-wrap demo)))))
    (loop for row from 0 below (array-dimension cells 0)
	  collect (clim3:width (aref cells row column)))))

(defun table-row-count (demo)
  (array-dimension (clim3:children (clim3:child (clim3-demo-table::grid-wrap demo))) 0))

(test table.lengthen
  (let ((before '()))
    (flet ((widths (demo)
	     (loop for column from 0 below 4
		   collect (table-column-widths demo column))))
      (run-script
       'clim3-demo-table:table
       `((:call ,(lambda (demo)
		   (setf before (widths demo))
		   (list (click-action 'clim3-demo-table::lengthen-cell))))
	 (:snapshot "lengthened")
	 (:call ,(lambda (demo)
		   (loop for old in before
			 for new in (widths demo)
			 for column from 0
			 do (is (= 1 (length (remove-duplicates new))))
			    (if (= column 1)
				(is (< (first old) (first new)))
				(is (= (first old) (first new)))))
		   nil)))))))

(test table.long-cells-can-be-reached
  (run-script
   'clim3-demo-table:table
   `(,@(loop repeat 5 collect (click-event 'clim3-demo-table::lengthen-cell))
     (:snapshot "wide")
     ,@(scrollbar-events :horizontal))))

(test table.rows
  (flet ((check (count)
	   `(:call ,(lambda (demo)
		      (is (= count (table-row-count demo)))
		      nil)))
	 (click (command)
	   `(:call ,(lambda (demo)
		      (declare (ignore demo))
		      (list (click-action command))))))
    (run-script 'clim3-demo-table:table
		`(,(check 5)
		  ,(click 'clim3-demo-table::add-row)
		  ,(check 6)
		  ,(click 'clim3-demo-table::remove-row)
		  ,(check 5)
		  ,@(loop repeat 6 collect '(:key #\a))
		  (:snapshot "full")
		  ,(check 9)
		  ,@(loop repeat 10 collect '(:key #\r))
		  ,(check 1)
		  (:key #\l)
		  (:snapshot "empty")
		  ,(check 1)
		  (:key #\a)
		  ,(check 2)))))

(test table.keys-move-the-view
  (run-script 'clim3-demo-table:table
	      `(,@(loop repeat 4 collect '(:key #\a))
		(:key #\l) (:key #\l)
		,@(view-key-events)
		(:key :right)
		,(check (lambda (demo)
			  (is (plusp (clim3-ext:scroll-position
				      (clim3-demo:follower demo) :horizontal)))))
		(:key :left)
		,(check (lambda (demo)
			  (is (= 0 (clim3-ext:scroll-position
				    (clim3-demo:follower demo) :horizontal))))))
	      :width 500 :height 300))
