(cl:in-package #:clim3-demo-transcript)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.  Everything that the transcript shows is written by
;;; ordinary output functions to a stream.

(define-demo transcript
    ((%transcript :initform (clim3:transcript :color *ink* :wrap t)
		  :reader transcript-zone)
     (%output :accessor output)
     (%scroller :accessor follower))
  :title "Transcript"
  :group :graphics
  :page-width 1000
  :documentation "Text written to a stream, with styles, colors, and zones."
  :command-table *command-table*
  :commands (write-styles write-table write-zones write-long-line
	     write-report write-items write-graph describe-dialect clear-text
	     view-lines view-pages view-oldest jump-to-bottom)
  :keystrokes (((:up) (view-lines -1))
	       ((:down) (view-lines 1))
	       ((:page-up) (view-pages -1))
	       ((:page-down) (view-pages 1))
	       ((:home) view-oldest)
	       ((:end) jump-to-bottom)
	       ((#\s) write-styles)
	       ((#\t) write-table)
	       ((#\z) write-zones)
	       ((#\l) write-long-line)
	       ((#\r) write-report)
	       ((#\i) write-items)
	       ((#\g) write-graph)
	       ((#\c) clear-text)))

(defmethod initialize-instance :after ((demo transcript) &key)
  (setf (output demo)
	(clim3:make-text-output-stream (transcript-zone demo))))

;;; Move the transcript so that its last line is visible.
(defun show-end (demo)
  (setf (clim3:vpos (contents-of (follower demo)))
	(bottom-position (follower demo))))

(defparameter *bold* (clim3:make-text-style nil :bold nil))

(defparameter *italic* (clim3:make-text-style :serif :italic nil))

(defparameter *larger* (clim3:make-text-style nil nil :larger))

(clim3:define-command write-styles ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (fresh-line stream)
    (write-string "Text can be " stream)
    (clim3:with-text-style (stream *bold*)
      (write-string "bold" stream)
      (clim3:with-text-style (stream *larger*)
	(write-string " and larger" stream)
	(clim3:with-text-style (stream *larger*)
	  (write-string " and larger" stream))))
    (write-string ", in another " stream)
    (clim3:with-text-style (stream *italic*)
      (write-string "family" stream))
    (write-string ", or in " stream)
    (clim3:with-text-color (stream *accent*)
      (write-string "color" stream))
    (format stream ".~%")
    (show-end demo)))

;;; The columns are in the same place in every line, although the font is
;;; proportional and nothing knows how many lines there will be.
(clim3:define-command write-table ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (flet ((write-row (&rest columns)
	     (loop for column in columns
		   for stop in '(0 60 130)
		   do (clim3:tab-to stream stop)
		      (princ column stream))
	     (terpri stream)))
      (fresh-line stream)
      (clim3:with-text-style (stream *bold*)
	(write-row "n" "square" "in words"))
      (loop for n from 8 to 12
	    do (write-row n (* n n) (format nil "~r" (* n n)))))
    (show-end demo)))

(defparameter *highlight-color* (clim3:make-color 1.0 0.9 0.6))

;;; Return a zone that has a background and room for some output.
(defun highlight-zone ()
  (let ((background (clim3:opaque *highlight-color*)))
    (setf (clim3:depth background) 1000)
    (clim3:pile* background)))

(clim3:define-command write-zones ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (fresh-line stream)
    (write-string "A line can contain a color " stream)
    (clim3:with-output-as-zone
	(stream (clim3:brick 40 24 (clim3:opaque *accent*))))
    (write-string " or a button " stream)
    (clim3:with-output-as-zone
	(stream (command-button "Clear" 'clear-text)))
    (write-string " or " stream)
    (clim3:with-output-as-zone
	(stream (highlight-zone))
      (write-string "output of its own" stream))
    (format stream ".~%")
    (show-end demo)))

(clim3:define-command write-long-line ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (format stream "~&A line that is too long is wrapped:~{ ~r~}.~%"
	    (loop for n from 1 to 60 collect n))
    (show-end demo)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Output that consists of presentations.

(defclass dialect ()
  ((%name :initarg :name :reader name)
   (%year :initarg :year :reader year)
   ;; The names of the dialects that come from this one.
   (%successors :initarg :successors :reader successors)))

(defparameter *dialects*
  (loop for (name year . successors)
	  in '(("Lisp 1.5" 1962 "MacLisp" "Interlisp")
	       ("MacLisp" 1966 "Lisp Machine Lisp" "Scheme" "Franz Lisp")
	       ("Interlisp" 1967 "Common Lisp")
	       ("Lisp Machine Lisp" 1976 "Common Lisp")
	       ("Scheme" 1975 "Common Lisp")
	       ("Franz Lisp" 1980)
	       ("Common Lisp" 1984))
	collect (make-instance 'dialect
		  :name name :year year :successors successors)))

(defun find-dialect (name)
  (find name *dialects* :key #'name :test #'string=))

(defmethod clim3:unparse (type (object dialect) stream view)
  (declare (ignore type view))
  (write-string (name object) stream))

;;; Clicking on a dialect, wherever it is shown, writes a line about it.
(clim3:define-command describe-dialect ((dialect dialect))
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (fresh-line stream)
    (clim3:present dialect :stream stream)
    (format stream " is from ~d" (year dialect))
    (loop for name in (successors dialect)
	  for separator = ". It led to " then ", "
	  do (write-string separator stream)
	     (clim3:present (find-dialect name) :stream stream))
    (format stream ".~%")
    (show-end demo)))

(clim3:define-translator describe-dialect (dialect clim3:command)
    (:command-table *command-table*
     :documentation (lambda (dialect stream)
		      (format stream "Describe ~a" (name dialect))))
  (dialect)
  `(describe-dialect ,dialect))

(defun cell (stream object)
  (clim3:with-output-to-zone (stream)
    (princ object stream)))

(defun dialect-table (stream)
  (clim3:table
   (loop for dialect in *dialects*
	 collect (list (cell stream (name dialect))
		       (cell stream (year dialect))))
   :header (clim3:with-text-style (stream *bold*)
	     (list (cell stream "Dialect") (cell stream "Year")))
   :columns '(() (:align :right))
   :hspacing 24
   ;; The text of a row is in its cells.
   :row-zone (lambda (index)
	       (make-instance 'clim3:standard-presentation
		 :gem (nth index *dialects*)))))

(clim3:define-command write-report ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (fresh-line stream)
    (clim3:with-text-style (stream *bold*)
      (format stream "A report~%"))
    (clim3:with-margins (stream :left 24 :right 24)
      (clim3:with-filled-output (stream :width 360)
	(format stream "This paragraph has margins, and its lines are filled ~
			up to a width of its own, however wide the window ~
			is.  The table below is a single zone, and each of ~
			its rows is a presentation.~%"))
      (clim3:with-output-as-zone
	  (stream (clim3:left (dialect-table stream)) :block t)))
    (show-end demo)))

;;; There are as many columns as there is space for.
(clim3:define-command write-items ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (clim3:with-output-as-zone
	(stream (clim3:flow (mapcar #'clim3:present *dialects*)
			    :hspacing 16 :uniform t)
	 :block t))
    (show-end demo)))

(clim3:define-command write-graph ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (clim3:with-output-as-zone
	(stream (clim3:left
		 (clim3:graph (list (first *dialects*))
			      :children (lambda (dialect)
					  (mapcar #'find-dialect
						  (successors dialect)))
			      :merge-duplicates t
			      :ink *accent*))
	 :block t))
    (show-end demo)))

(clim3:define-command clear-text ()
  (let ((demo (current-demo)))
    (clim3:clear-transcript (transcript-zone demo))
    (show-end demo)))

(defmethod make-zone ((demo transcript))
  (let ((stream (output demo)))
    (format stream "This text was written using FORMAT.~%")
    (format stream "The value of ~s is ~s.~%"
	    '(expt 2 100) (expt 2 100)))
  (setf (follower demo)
	(make-instance 'follow-scroll
	  :children (clim3:selectable-output (transcript-zone demo))))
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Styles" 'write-styles)
	     (command-button "Table" 'write-table)
	     (command-button "Zones" 'write-zones)
	     (command-button "Long line" 'write-long-line)
	     (command-button "Report" 'write-report)
	     (command-button "Items" 'write-items)
	     (command-button "Graph" 'write-graph)
	     (command-button "Clear" 'clear-text))
    (clim3:vbrick 12)
    (clim3:hbox*
     (panel (clim3:border 8 (follower demo)) (clim3:make-color 1 1 1))
     (clim3-gadgets:vscrollbar (follower demo))))))
