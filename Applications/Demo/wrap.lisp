(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Cutting a text into lines.
;;;
;;; The lines contain every character of the text, so the spaces
;;; between two words are at the end of a line.

;;; The number of characters to measure at first.  Measuring the entire
;;; remaining text for each line would take a long time for a long
;;; text.
(defparameter *measured-length* 64)

;;; Return the largest number of characters of STRING from START that
;;; fit in WIDTH.
(defun fitting-length (port style string start width)
  (let ((available (- (length string) start)))
    (loop for measured = *measured-length* then (* 2 measured)
	  for length = (min measured available)
	  for fitting = (clim3:text-prefix-length
			 port style (subseq string start (+ start length)) width)
	  when (or (< fitting length) (= length available))
	    return fitting)))

;;; Return the position after the last character of the line that
;;; starts at START.
(defun line-end (port style string start width)
  (let ((end (+ start (fitting-length port style string start width))))
    (if (= end (length string))
	end
	(let ((space (position #\Space string
			       :start start :end end :from-end t)))
	  (if (null space)
	      ;; Not even one word fits, so it has to be cut.
	      (max end (1+ start))
	      (1+ space))))))

;;; Return a list of strings, none of which is wider than WIDTH unless
;;; it is a single character.  The list has at least one element.
(defun wrap-lines (port style string width)
  (if (string= string "")
      (list "")
      (loop with start = 0
	    for end = (line-end port style string start width)
	    collect (subseq string start end)
	    do (setf start end)
	    until (= start (length string)))))

;;; Return what WRAP-LINES returns for the text that LINES were made
;;; from, followed by STRING.  Where a line ends depends only on the
;;; characters up to the first one that does not fit, so all lines but
;;; the last one remain.
(defun extend-lines (port style lines string width)
  (append (butlast lines)
	  (wrap-lines port style
		      (concatenate 'string (first (last lines)) string)
		      width)))

;;; The distance between the tops of two lines.
(defun line-height (port style)
  (+ (clim3:text-style-ascent port style)
     (clim3:text-style-descent port style)
     3))

;;; Paint LINES below each other.
(defun paint-lines (lines style color)
  (loop with height = (line-height clim3:*port* style)
	for line in lines
	for vpos from 0 by height
	do (clim3:with-position (0 vpos)
	     (clim3:paint-text line style color))))
