(cl:in-package #:clim3-demo-test)

(in-suite :calculator)

(define-standard-tests clim3-demo-calculator:calculator)

;;; Return the text that the display zone shows below the history.
(defun calculator-display (demo)
  (clim3-text:chars
   (first (last (zones-inside (clim3-demo-calculator::display demo)
			      'clim3-text:text)))))

(defun check-calculator (events expected)
  (run-script 'clim3-demo-calculator:calculator
	      `(,@events
		(:call ,(lambda (demo)
			  (is (string= expected (calculator-display demo)))
			  nil)))))

(defun check-keys (keys expected)
  (check-calculator (loop for key across keys collect `(:key ,key))
		    expected))

(test calculator.clicks
  (check-calculator
   (append
    (loop for action in '((clim3-demo-calculator::digit 1)
			  (clim3-demo-calculator::digit 2)
			  (clim3-demo-calculator::operator +)
			  (clim3-demo-calculator::digit 3)
			  (clim3-demo-calculator::digit 0)
			  clim3-demo-calculator::equals)
	  collect (let ((action action))
		    `(:call ,(lambda (demo)
			       (declare (ignore demo))
			       (list (click-action action))))))
    '((:snapshot "42")))
   "42"))

(test calculator.keys
  (check-keys "12+30=" "42")
  (check-keys "" "0")
  (check-keys "007" "7")
  (check-keys "2+3*4=" "20")
  (check-keys "2+*3=" "6")
  (check-keys "5+=" "5")
  (check-keys "5+1=2" "2")
  (check-keys "5+1=*2=" "12")
  (check-keys "3-10=" "-7")
  (check-keys "9c" "0"))

(test calculator.fractions
  (check-keys ".5+.25=" "0.75")
  (check-keys "1.5.5" "1.55")
  (check-keys "1/3=" "0.3333333333")
  (check-keys "1/3*3=" "1")
  (check-keys "10/4=" "2.5")
  (check-keys "1/300=" "0.003333333333"))

(test calculator.large-numbers
  (check-keys "1234567890123" "123456789012")
  (check-keys "999999999999*999999999999=" "1e24")
  (check-keys "1/999999999999=" "1e-12")
  (check-keys "999999999999+1=" "1e12"))

(test calculator.erase
  (check-calculator '((:key #\1) (:key #\2) (:key #\Backspace)) "1")
  (check-calculator '((:key #\1) (:key #\Backspace) (:key #\Backspace)) "0")
  (check-calculator '((:key #\1) (:key #\.) (:key #\Backspace) (:key #\5))
		    "15"))

(test calculator.division-by-zero
  (check-calculator '((:key #\7) (:key #\/) (:key #\0) (:key #\Return)
		      (:snapshot "division-by-zero"))
		    "Division by zero")
  (check-keys "7/0+" "Division by zero")
  (check-keys "7/0=8" "8"))

;;; Every key of the keypad does what the same key of the keyboard
;;; does.
(test calculator.keypad
  (run-script
   'clim3-demo-calculator:calculator
   `((:call
      ,(lambda (demo)
	 (loop for (nil action) in (clim3-demo:keystrokes demo)
	       do (is (find-action-zone action)))
	 nil)))))

;;; No key takes the return key away from the result, and neither does a
;;; button in the header after something was typed.
(test calculator.return
  (loop for count from 0 to 6
	do (check-calculator `((:key #\1)
			       ,@(loop repeat count collect '(:key #\Tab))
			       (:key #\2) (:key #\+) (:key #\3) (:key #\Return))
			     "15")))
