(cl:in-package #:clim3-demo-calculator)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A calculator with four operators that are applied from left to
;;; right.  It calculates with rational numbers.

(define-demo calculator
    (;; The number being entered, as a string, or NIL if no number is
     ;; being entered.
     (%entry :initform nil :accessor entry)
     (%result :initform 0 :accessor result)
     ;; The operator that waits for its second operand, or NIL.
     (%pending :initform nil :accessor pending)
     (%failure :initform nil :accessor failure)
     (%display :initform (clim3:wrap) :reader display))
  :title "Calculator"
  :page-height 460
  :group :input
  :documentation "Click on the buttons, or use the keyboard."
  :commands (digit decimal-point operator equals clear erase)
  :keystrokes (((#\0) (digit 0))
	       ((#\1) (digit 1))
	       ((#\2) (digit 2))
	       ((#\3) (digit 3))
	       ((#\4) (digit 4))
	       ((#\5) (digit 5))
	       ((#\6) (digit 6))
	       ((#\7) (digit 7))
	       ((#\8) (digit 8))
	       ((#\9) (digit 9))
	       ((#\.) decimal-point)
	       ((#\+) (operator +))
	       ((#\-) (operator -))
	       ((#\*) (operator *))
	       ((#\/) (operator /))
	       ((#\=) equals)
	       ((#\Return) equals)
	       ((#\c) clear)
	       ((#\Backspace) erase)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Reading and printing numbers.

(defparameter *max-entry-length* 12)

(defun parse-entry (string)
  (let* ((point (position #\. string))
	 (digits (remove #\. string))
	 (scale (if (null point) 0 (- (length digits) point))))
    (/ (parse-integer digits) (expt 10 scale))))

;;; Return the integer E such that NUMBER, which is positive, is at
;;; least 10^E and less than 10^(E+1).
(defun decimal-exponent (number)
  (let ((exponent (floor (* (- (integer-length (numerator number))
			       (integer-length (denominator number)))
			    (log 2d0 10)))))
    (loop while (< number (expt 10 exponent)) do (decf exponent))
    (loop while (>= number (expt 10 (1+ exponent))) do (incf exponent))
    exponent))

;;; Return the digits of NUMBER, which is positive, rounded to ten
;;; digits, and as a second value the exponent of the first digit.
(defun significant-digits (number)
  (let* ((exponent (decimal-exponent number))
	 (digits (round number (expt 10 (- exponent 9)))))
    (if (= digits (expt 10 10))
	(values "1000000000" (1+ exponent))
	(values (format nil "~d" digits) exponent))))

;;; Return a string of the digits with a decimal point after the first
;;; COUNT digits, and without any zeros at the end of the fraction.
(defun place-point (digits count)
  (let ((fraction (string-right-trim "0" (subseq digits count))))
    (format nil "~a~:[.~a~;~]"
	    (subseq digits 0 count) (string= fraction "") fraction)))

(defun format-positive-number (number)
  (if (and (integerp number) (< number (expt 10 *max-entry-length*)))
      (format nil "~d" number)
      (multiple-value-bind (digits exponent) (significant-digits number)
	(cond ((<= 0 exponent 8)
	       (place-point digits (1+ exponent)))
	      ((<= -5 exponent -1)
	       (place-point (format nil "~v,,,'0@a~a" (- exponent) "" digits)
			    1))
	      (t
	       (format nil "~ae~d" (place-point digits 1) exponent))))))

(defun format-number (number)
  (cond ((zerop number) "0")
	((minusp number)
	 (concatenate 'string "-" (format-positive-number (- number))))
	(t (format-positive-number number))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The display.

(defparameter *display-style* (clim3:text-style :free :fixed :bold 30))

;;; This style is for strings that are too long for the other one.
(defparameter *small-display-style*
  (clim3:text-style :free :fixed :bold 20))

(defparameter *display-color* (clim3:make-color 0.90 0.95 0.88))

;;; Return the string that the display shows.
(defun display-string (demo)
  (or (failure demo)
      (entry demo)
      (format-number (result demo))))

(defparameter *operator-signs*
  '((+ . "+") (- . "−") (* . "×") (/ . "÷")))

(defun update-display (demo)
  (clim3:update
   (display demo)
   (let ((string (display-string demo)))
     (clim3:vbox*
      (clim3:vbrick
       20 (clim3:right
	   (label (if (null (pending demo))
		      ""
		      (format nil "~a ~a" (format-number (result demo))
			      (cdr (assoc (pending demo) *operator-signs*))))
                  'clim3:ordinary-text *ink*)))
      (clim3:sponge
       (clim3:right
	(clim3-text:text string
			 (if (> (length string) 14) *small-display-style* *display-style*)
			 *ink* :rendition (if (failure demo)
				    'clim3:error-message
				    'clim3:fixed-pitch))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Commands.

(defun reset (demo)
  (setf (entry demo) nil
	(result demo) 0
	(pending demo) nil
	(failure demo) nil))

;;; Execute BODY with DEMO bound to the current demo and then show the
;;; new state.  Any command after a failure starts over.  The focus is
;;; taken from the button in the header, so that the return key does not
;;; press it.
(defmacro with-calculator ((demo) &body body)
  `(let ((,demo (current-demo)))
     (unless (null (failure ,demo))
       (reset ,demo))
     ,@body
     (setf (clim3:focused-zone (clim3-ext:root-zone (display ,demo))) nil)
     (update-display ,demo)))

(defun add-to-entry (demo character)
  (let ((entry (or (entry demo) "0")))
    (when (< (length entry) *max-entry-length*)
      (setf (entry demo)
	    (if (and (string= entry "0") (char/= character #\.))
		(string character)
		(format nil "~a~a" entry character))))))

(clim3:define-command digit (digit)
  (with-calculator (demo)
    (add-to-entry demo (digit-char digit))))

(clim3:define-command decimal-point ()
  (with-calculator (demo)
    (unless (find #\. (entry demo))
      (add-to-entry demo #\.))))

;;; Apply the pending operator to the result and to the number that
;;; was entered, if there is one.
(defun apply-pending (demo)
  (unless (null (entry demo))
    (let ((operand (parse-entry (entry demo)))
	  (pending (pending demo)))
      (cond ((null pending)
	     (setf (result demo) operand))
	    ((and (eq pending '/) (zerop operand))
	     (setf (failure demo) "Division by zero"))
	    (t
	     (setf (result demo)
		   (funcall pending (result demo) operand)))))
    (setf (entry demo) nil))
  (setf (pending demo) nil))

(clim3:define-command operator (operator)
  (with-calculator (demo)
    (apply-pending demo)
    (when (null (failure demo))
      (setf (pending demo) operator))))

(clim3:define-command equals ()
  (with-calculator (demo)
    (apply-pending demo)))

(clim3:define-command clear ()
  (with-calculator (demo)
    (reset demo)))

(clim3:define-command erase ()
  (with-calculator (demo)
    (let ((entry (entry demo)))
      (unless (null entry)
	(setf (entry demo)
	      (if (= (length entry) 1)
		  "0"
		  (subseq entry 0 (1- (length entry)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The demo.

(defparameter *keys*
  '((("7" (digit 7)) ("8" (digit 8)) ("9" (digit 9)) ("÷" (operator /)))
    (("4" (digit 4)) ("5" (digit 5)) ("6" (digit 6)) ("×" (operator *)))
    (("1" (digit 1)) ("2" (digit 2)) ("3" (digit 3)) ("−" (operator -)))
    (("0" (digit 0)) ("." decimal-point) ("=" equals) ("+" (operator +)))))

;;; What a key does can be typed, so it does not need the focus.  If it
;;; had the focus, the return key would press it instead of giving the
;;; result.
(defclass key (clim3-gadgets:button) ())

(defmethod clim3:accepts-focus-p ((zone key))
  nil)

(defun key (string action)
  (clim3:frame
   0 40 nil 0 85 nil
   (clim3:border 2 (make-instance 'key
		     :label (label string 'clim3:button-label)
		     :action action))))

(defun keypad ()
  (let ((keys (make-array '(4 4))))
    (loop for descriptions in *keys*
	  for row from 0
	  do (loop for (string action) in descriptions
		   for column from 0
		   do (setf (aref keys row column) (key string action))))
    (clim3:grid keys)))

(defmethod make-zone ((demo calculator))
  (update-display demo)
  (clim3:center
   (clim3:brick
    360 480
    (clim3:vbox*
     (clim3:vframe
      66 90 90
      (clim3:border
       2
       (clim3:pile*
	(clim3-gadgets:sink)
	(panel (clim3:border 8 (display demo)) *display-color*))))
     (clim3:vframe 26 50 50 (clim3:hbox* (key "Clear" 'clear)
					(key "Erase" 'erase)))
     (keypad)))))
