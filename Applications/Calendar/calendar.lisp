(cl:in-package #:clim3-calendar)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Date manipulation.

;;; This function is similar to DECODE-UNIVERSAL-TIME, except that it
;;; does not return seconds and minutes; only hour, day, month, year,
;;; and day-of-week.
(defun dut (universal-time)
  (multiple-value-bind (ss mm hh d m y dow)
      (decode-universal-time universal-time 0)
    (declare (ignore ss mm))
    (values hh d m y dow)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; GUI.

;;; The value is the current absolute week number, where the first
;;; week of year 1900 is considered to be absolute week number 0.
;;; Lucky for us, the first week of 1900 started on a Monday, and that
;;; is also how ISO 8601 defines the week.
(defparameter *current-week* 0)

(defparameter *follow-hour-space* 5)

;;; Rules and icon masks use the same inks as their labels.
(defclass grid-rule (clim3:opaque) ())
(defclass toolbar-icon (clim3:masked) ())

(defmethod clim3:ink ((zone grid-rule))
  (clim3:rendition-foreground-ink (clim3-ext:effective-rendition 'clim3:ordinary-text)))

(defmethod clim3:ink ((zone toolbar-icon))
  (clim3:rendition-foreground-ink (clim3-ext:effective-rendition 'clim3:button-label)))

(defun hour-zone ()
  (clim3:sponge))

(defun vline ()
  (clim3:hbrick 1 (make-instance 'grid-rule)))

(defun hline ()
  (clim3:vbrick 1 (make-instance 'grid-rule)))

(defun number-to-month-name (number)
  (elt '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (1- number)))

(defun month-year-zone ()
  (let* ((utime (* *current-week* #.(* 7 24 60 60)))
         (mstart (third (multiple-value-list (dut utime)))))
    (multiple-value-bind (hh d mend year) (dut (+ utime (* 6 #.(* 24 60 60))))
      (declare (ignore hh d))
      (clim3-text:text (if (= mstart mend)
			   (format nil "~a ~d" (number-to-month-name mstart) year)
			   (format nil "~a/~a ~d"
				   (number-to-month-name mstart)
				   (number-to-month-name mend)
				   year))
		       nil nil :rendition 'clim3:subheading))))

(defun day-number (day-of-week)
  (second (multiple-value-list
	   (dut (* (+ (* *current-week* 7) day-of-week) #.(* 24 60 60))))))

(defun dayname-zone (name number)
  (clim3:vbrick
   40
   (clim3:vbox*
    (clim3:sponge)
    (clim3:hbox*
     (clim3:hbrick 5)
     (clim3:hbrick
      40
      (clim3:vbox*
       (clim3:sponge)
       (clim3-text:text (format nil "~2,'0d" number)
			nil nil :rendition 'clim3:heading)))
     (clim3:hbrick
      40
      (clim3:vbox*
       (clim3:sponge)
       (clim3-text:text name nil nil :rendition 'clim3:gadget-label)
       (clim3:sponge)))
     (clim3:sponge))
    (clim3:vbrick 2))))

(defun day-names ()
  (clim3:hbox
   (loop for name in '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
	 for day-of-week from 0
	 collect (dayname-zone name (day-number day-of-week)))))

(defun day-zone ()
  (clim3:hbox*
   (clim3:vbox
    (cons (hline)
	  (loop repeat 24
		collect (hour-zone)
		collect (hline))))
   (vline)))

(defun grid-zones ()
  (clim3:hbox
   (cons (vline)
	 (loop repeat 7
	       collect (day-zone)))))

(defun hours ()
  (clim3:vbox
   (loop for hour from 0 to 24
	 unless (zerop hour) collect (clim3:sponge)
	 collect (clim3-text:text (format nil "~2,'0d:00" (mod hour 24))
				 nil nil :rendition 'clim3:fixed-pitch))))

(defun time-plane ()
  (clim3:hbox*
   (hours)
   (clim3:hbrick *follow-hour-space*)
   (clim3:vbox*
    (clim3:vbrick 10)
    (grid-zones)
    (clim3:vbrick 10))))

(defun calendar-zones ()
  (clim3:pile*
   (clim3:brick
    1000 700
    (clim3:hbox*
     (clim3:vbox*
      (clim3:hbox*
       (clim3:hbrick 60)
       (day-names))
      (time-plane))
     (clim3:hbrick 10)))
   (clim3-gadgets:themed-background)))

(defun previous-week ()
  (decf *current-week*)
  (show-week))

(defun next-week ()
  (incf *current-week*)
  (show-week))

(defparameter *icons* (clim3-icons:make-icons 20))

(defun icon-button (icon-name function)
  (clim3:hsnug
   (clim3-gadgets:butcon (make-instance 'toolbar-icon
					:opacities (clim3-icons:find-icon *icons* icon-name))
			 (lambda (gadget)
			   (declare (ignore gadget))
			   (funcall function)))))

(defun toolbar ()
  (clim3:pile*
   (clim3:hbox*
    (clim3:sponge)
    (icon-button :left #'previous-week)
    (clim3:hbrick 200 (clim3:center (month-year-zone)))
    (icon-button :right #'next-week)
    (clim3:sponge))
   (clim3-gadgets:themed-background)))

;;; A WRAP that contains everything.
(defvar *window*)

(defun show-week ()
  (clim3:update *window* (clim3:vbox* (toolbar) (calendar-zones))))

(defun calendar ()
  (let ((*window* (clim3:wrap)))
    (setf *current-week* (floor (get-universal-time) #.(* 7 24 60 60)))
    (show-week)
    (clim3:with-port (port)
      (clim3:connect *window* port)
      (loop for keystroke = (clim3:read-keystroke)
	    until (eql (car keystroke) #\q)))))
