(cl:in-package #:clim3-demo-stream)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generating a response, which is a string that contains several
;;; paragraphs, a list, and a block of code.  Each line of the string
;;; is a paragraph, an element of the list if it starts with a hyphen
;;; and a space, or a line of code if it is between two lines that
;;; start with three grave accents.

(defparameter *things*
  #("tide table" "beehive" "tram schedule" "seed drawer" "harbor crane"
    "bread oven" "weather kite" "clock tower"))

(defparameter *sentences*
  #("Start with the part of the ~a that you can see, because that is the
part that people will ask about."
    "A ~a is easier to understand when it is taken apart slowly and put back
together on the same day."
    "Most of the trouble comes from the edges, where one piece of the ~a
meets another and neither of them is in charge."
    "It helps to write down what you expect before you look, since the ~a
will happily agree with whatever you believe afterwards."
    "If two explanations for the behavior of the ~a are equally good, prefer
the one that you can test before lunch."
    "Nobody has ever regretted labeling the drawers next to the ~a."
    "The numbers do not have to be exact, but they do have to be wrong in the
same direction every time."
    "After a week or so the ~a stops being a mystery and becomes a chore,
which is a kind of progress."
    "Keep the old one around until the new ~a has survived a storm."
    "This is also the moment to ask who used the ~a before you, and why they
stopped."))

(defparameter *advice*
  #("Measure the ~a twice, and write down both results."
    "Leave a gap that is wide enough for a hand."
    "Replace one thing at a time, even when you are in a hurry, and
especially when somebody is waiting for the ~a to be ready."
    "Listen for a change in the sound."
    "Tell the next person what you did not finish."
    "Put the lid back on the ~a."
    "Do not trust a ~a that has never failed."))

(defparameter *code*
  '("(defun inspect-pieces (pieces limit)"
    "  (loop for piece in pieces"
    "        for wear = (measure-wear piece)"
    "        when (> wear limit)"
    "          collect (list piece wear) into worn"
    "        finally (return (sort worn #'> :key #'second))))"
    ""
    "(inspect-pieces (all-pieces) 3/4)"))

;;; Return COUNT different elements of VECTOR in some random order.
(defun pick-several (vector count random-state)
  (loop with remaining = (coerce vector 'list)
	repeat count
	for element = (elt remaining (random (length remaining) random-state))
	do (setf remaining (remove element remaining :test #'eq))
	collect element))

(defun fill-in (template thing)
  (substitute #\Space #\Newline (format nil template thing)))

(defun random-paragraph (thing random-state)
  (format nil "~{~a~^ ~}"
	  (loop for template in (pick-several *sentences*
					      (+ 3 (random 3 random-state))
					      random-state)
		collect (fill-in template thing))))

(defun make-response (random-state)
  (let ((thing (elt *things* (random (length *things*) random-state))))
    (flet ((paragraph () (random-paragraph thing random-state)))
      (format nil "~{~a~%~}"
	      `(,(fill-in "Here is how I would look after a ~a." thing)
		"" ,(paragraph)
		"" ,(paragraph)
		"" "In short:"
		"" ,@(loop for template in (pick-several *advice* 5 random-state)
			   collect (concatenate
				    'string "- " (fill-in template thing)))
		"" "The routine check can be left to a program:"
		"" "```lisp" ,@*code* "```"
		"" ,(paragraph)
		"" ,(paragraph)
		"" ,(fill-in "That is all there is to a ~a." thing))))))
