(cl:in-package #:clim3-demo-fields)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(define-demo fields
    ((%name-field :reader name-field)
     (%age-field :reader age-field)
     (%password-field :reader password-field)
     (%editor :reader editor)
     ;; Wraps that contain a text.
     (%age-message :initform (clim3:wrap) :reader age-message)
     (%size-message :initform (clim3:wrap) :reader size-message)
     (%report :initform (clim3:wrap) :reader report))
  :title "Text fields"
  :group :input
  :page-width 1100
  :page-height 460
  :documentation "Type, select, copy, and paste. The return key sends the form."
  :commands (send-form clear-form))

(defun set-message (wrap string &optional (color *ink*))
  (setf (clim3:children wrap)
	(clim3:left (label string *label-style* color))))

(defun report-text (demo control &rest arguments)
  (set-message (report demo) (apply #'format nil control arguments)))

(defun text-of (control)
  (clim3-gadgets:value control))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A field that reports an error while the user types.

(defparameter *error-color* (clim3:make-color 0.7 0.1 0.1))

(defparameter *age-hint* "A number of years.")

;;; Return NIL if STRING is an age, or a CONS of the start and the end of
;;; what is wrong with it, and as a second value what to tell the user.
(defun age-error (string)
  (let ((start (position-if-not #'digit-char-p string)))
    (cond ((not (null start))
	   (values (cons start (or (position-if #'digit-char-p string
						:start start)
				   (length string)))
		   "An age only has digits."))
	  ((string= string "")
	   (values (cons 0 0) "The age is missing."))
	  ((> (parse-integer string) 150)
	   (values (cons 0 (length string)) "Nobody is that old."))
	  (t
	   nil))))

(defun show-age-error (demo &optional range message)
  (setf (clim3-gadgets:wrong-range (age-field demo)) range)
  (if (null range)
      (set-message (age-message demo) *age-hint*)
      (set-message (age-message demo) message *error-color*)))

;;; A field that is still empty is not an error yet.
(defun check-age-while-typing (demo string)
  (if (string= string "")
      (show-age-error demo)
      (multiple-value-call #'show-age-error demo (age-error string))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(clim3:define-command send-form ()
  (let* ((demo (current-demo))
	 (name (text-of (name-field demo)))
	 (age (text-of (age-field demo))))
    (multiple-value-bind (range message) (age-error age)
      (show-age-error demo range message)
      (cond ((string= name "")
	     (report-text demo "The name is missing.")
	     (clim3:focus (name-field demo)))
	    ((not (null range))
	     (report-text demo "The form was not sent.")
	     (clim3:focus (age-field demo)))
	    (t
	     (report-text demo "Sent: ~a, ~d, with a password of ~d character~:p."
			  name (parse-integer age)
			  (length (text-of (password-field demo)))))))))

(clim3:define-command clear-form ()
  (let ((demo (current-demo)))
    (loop for field in (list (name-field demo) (age-field demo)
			     (password-field demo))
	  do (setf (clim3-gadgets:value field) ""))
    (show-age-error demo)
    (clim3:focus (name-field demo))
    (report-text demo "The form is empty again.")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The zone of the demo.

(defparameter *notes*
  "This is an editor with several lines.

Double click a word, or triple click a line, and drag to select more. Hold the shift key to extend the selection by means of the arrow keys.

Control-Z takes back what you did, and with the shift key it is done again.")

(defun show-size (demo string)
  (set-message (size-message demo)
	       (format nil "~d line~:p, ~d character~:p"
		       (1+ (count #\Newline string)) (length string))))

(defun make-controls (demo)
  (flet ((field (&rest arguments)
	   (apply #'clim3-gadgets:text-field
		  :on-activate 'send-form arguments)))
    (setf (slot-value demo '%name-field)
	  (field :prompt "First and last name"))
    (setf (slot-value demo '%age-field)
	  (field :on-change (lambda (field value)
			      (declare (ignore field))
			      (check-age-while-typing demo value))))
    (setf (slot-value demo '%password-field)
	  (field :hidden-p t))
    (setf (slot-value demo '%editor)
	  (clim3-gadgets:text-editor
	   :value *notes*
	   :on-change (lambda (editor value)
			(declare (ignore editor))
			(show-size demo value)))))
  (show-size demo *notes*)
  (show-age-error demo)
  (report-text demo "Nothing has been sent yet."))

(defun line-of-text (zone)
  (clim3:vbrick 20 zone))

(defun row (title field &optional message)
  (clim3:vbox
   (list* (line-of-text (clim3:left (label title)))
	  field
	  (if (null message)
	      (list (clim3:vbrick 12))
	      (list (clim3:vbrick 2) (line-of-text message)
		    (clim3:vbrick 8))))))

(defun form-zone (demo)
  (clim3:vbox*
   (heading "A form")
   (clim3:vbrick 8)
   (row "Name" (name-field demo))
   (row "Age" (age-field demo) (age-message demo))
   (row "Password, which can not be copied" (password-field demo))
   (row "A text that can only be read and copied"
	(clim3-gadgets:text-field :value "Account 4711-0815" :editable-p nil))
   (row "An inactive field"
	(clim3-gadgets:text-field :value "Not available" :enabled-p nil))
   (toolbar (command-button "Send" 'send-form)
	    (command-button "Clear" 'clear-form))
   (clim3:vbrick 12)
   (line-of-text (report demo))
   (clim3:sponge)))

(defmethod make-zone ((demo fields))
  (make-controls demo)
  (clim3:border
   16
   (clim3:hbox*
    (clim3:hframe 0 400 nil (form-zone demo))
    (clim3:hbrick 24)
    (clim3:hframe
     0 400 nil
     (clim3:vbox*
      (heading "An editor")
      (clim3:vbrick 8)
      (editor demo)
      (clim3:vbrick 4)
      (clim3:vbrick
       26
       (clim3:left
	(clim3-gadgets:toggle
	 "Wrap long lines"
	 :on-change (lambda (toggle wrap-p)
		      (declare (ignore toggle))
		      (setf (clim3-gadgets:wrap-p (editor demo)) wrap-p)))))
      (clim3:vbrick 4)
      (line-of-text (size-message demo)))))))
