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
  :commands (write-styles write-table write-zones write-long-line
	     clear-text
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
	       ((#\c) clear-text)))

(defmethod initialize-instance :after ((demo transcript) &key)
  (setf (output demo)
	(clim3:make-text-output-stream (transcript-zone demo))))

;;; Move the transcript so that its last line is visible.
(defun show-end (demo)
  (setf (clim3:vpos (transcript-zone demo))
	(bottom-position (follower demo))))

(defparameter *bold* (clim3:make-text-style nil :bold nil))

(defparameter *italic* (clim3:make-text-style :serif :italic nil))

(defparameter *fixed* (clim3:make-text-style :fixed nil nil))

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

(clim3:define-command write-table ()
  (let* ((demo (current-demo))
	 (stream (output demo)))
    (clim3:with-text-style (stream *fixed*)
      (format stream "~&~a~8t~a~20t~a~%" "n" "square" "in words")
      (loop for n from 8 to 12
	    do (format stream "~d~8t~d~20t~r~%" n (* n n) (* n n))))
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
	(make-instance 'follow-scroll :children (transcript-zone demo)))
  (clim3:border
   16
   (clim3:vbox*
    (toolbar (command-button "Styles" 'write-styles)
	     (command-button "Table" 'write-table)
	     (command-button "Zones" 'write-zones)
	     (command-button "Long line" 'write-long-line)
	     (command-button "Clear" 'clear-text))
    (clim3:vbrick 12)
    (clim3:hbox*
     (panel (clim3:border 8 (follower demo)) (clim3:make-color 1 1 1))
     (clim3-gadgets:vscrollbar (follower demo))))))
