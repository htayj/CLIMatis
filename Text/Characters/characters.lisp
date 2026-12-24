(cl:in-package #:clim3-characters)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Combining characters.
;;;
;;; A combining character is shown together with the character before it.
;;; To the user, a character and the combining ones after it are a single
;;; character.  The places between these are the boundaries of a string.

(declaim (inline combining-p))
(defun combining-p (char)
  (and (>= (char-code char) #x300)
       (not (null (member (sb-unicode:general-category char) '(:mn :me))))))

(defun boundary-p (string index)
  (or (<= index 0)
      (>= index (length string))
      (not (combining-p (char string index)))))

;;; Return the first boundary after INDEX.
(defun next-boundary (string index)
  (loop for i from (1+ index)
	when (boundary-p string i)
	  return (min i (length string))))

;;; Return the last boundary before INDEX.
(defun previous-boundary (string index)
  (loop for i from (1- index) downto 0
	when (boundary-p string i)
	  return i
	finally (return 0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Breaking lines where there is no space.
;;;
;;; Chinese and Japanese are written without spaces.  The classes are those
;;; of the Unicode Line Breaking Algorithm, UAX 14, but only the rules for
;;; ideographs and kana are here.  Everything else, Hangul included, is
;;; only broken at spaces.

(defun ideographic-p (char)
  (and (>= (char-code char) #x2e80)
       (member (sb-unicode:line-break-class char) '(:id :cj))
       (member (sb-unicode:east-asian-width char) '(:w :f :h))
       t))

;;; Characters that no line begins with, and that no line ends with.
(defparameter *no-line-start* '(:cl :cp :ex :is :sy :ns :cj :gl :wj :zwj :in :cm :ba :qu :po))

(defparameter *no-line-end* '(:op :gl :wj :zwj :qu :pr))

;;; Return true if a line can end between BEFORE and AFTER, neither of which
;;; is a space.
(declaim (inline break-allowed-p))
(defun break-allowed-p (before after)
  (and (or (>= (char-code before) #x2e80)
	   (>= (char-code after) #x2e80))
       (break-between-p before after)))

(defun break-between-p (before after)
  (flet ((wide-p (char)
	   (or (ideographic-p char)
	       ;; The punctuation that goes with them.
	       (<= #x3000 (char-code char) #x303f)
	       (<= #xff00 (char-code char) #xff65))))
    (and (or (wide-p before) (wide-p after))
	 (not (combining-p after))
	 (not (member (sb-unicode:line-break-class after) *no-line-start*))
	 (not (member (sb-unicode:line-break-class before) *no-line-end*)))))
