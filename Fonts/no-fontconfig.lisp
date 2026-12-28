(cl:in-package #:clim3-fonts)

;;; Until we can bound the wait and reap the process group on CCL, use
;;; only the registered families and the directories in CLIM3_FONT_PATH.
(defvar *late-answer-functions* '())

(defun ask-fontconfig (command patient-p)
  (declare (ignore command patient-p))
  (values nil nil))

(defun forget-questions () nil)

(defun late-answer-p () nil)

(defun take-late-answers () nil)

(defun wait-for-late-answers () nil)
