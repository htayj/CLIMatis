(cl:in-package #:clim3-port)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; How much work a port has done.
;;;
;;; Unlike times, these numbers are the same on every machine, so a test can
;;; say how much work a change may cause.

(defstruct (counters (:copier copy-counters))
  ;; Calls of IMPOSE-CHILD-LAYOUTS during the layout of a window.
  (layouts 0 :type fixnum)
  ;; Nodes of skeletons that were made, and pairs that were compared.
  (nodes-built 0 :type fixnum)
  (nodes-compared 0 :type fixnum)
  ;; Zones for which it was found out whether their marks can be believed.
  (zones-examined 0 :type fixnum)
  (zones-painted 0 :type fixnum)
  ;; Calls of PAINT-TEXT, whether or not the text was visible.
  (texts-painted 0 :type fixnum)
  (masks-painted 0 :type fixnum)
  ;; Pixels of rectangles, without those of masks, images and paths.
  (pixels-filled 0 :type fixnum)
  ;; Areas that were painted only because some zone had changed while they
  ;; were painted before.
  (areas-painted-again 0 :type fixnum)
  ;; Pixels that were copied inside of a window, and how often it was looked
  ;; into and painting turned out to be cheaper.
  (pixels-moved 0 :type fixnum)
  (moves-rejected 0 :type fixnum))

(defparameter *counter-names*
  '(:layouts :nodes-built :nodes-compared :zones-examined :zones-painted :texts-painted
    :masks-painted :pixels-filled :areas-painted-again :pixels-moved :moves-rejected))

(defun counter-values (counters)
  (list (counters-layouts counters)
	(counters-nodes-built counters)
	(counters-nodes-compared counters)
	(counters-zones-examined counters)
	(counters-zones-painted counters)
	(counters-texts-painted counters)
	(counters-masks-painted counters)
	(counters-pixels-filled counters)
	(counters-areas-painted-again counters)
	(counters-pixels-moved counters)
	(counters-moves-rejected counters)))

(defgeneric work-counters (port))

(defgeneric (setf work-counters) (new-counters port))

;;; Return a property list of what PORT has done while THUNK was called.
(defun call-counting-work (thunk port)
  (let ((before (counter-values (work-counters port))))
    (funcall thunk)
    (loop for name in *counter-names*
	  for old in before
	  for new in (counter-values (work-counters port))
	  collect name
	  collect (- new old))))

;;; Add AMOUNT to the counter with the accessor ACCESSOR of the current port.
(defmacro count-work (accessor &optional (amount 1))
  `(incf (,accessor (the counters (work-counters clim3:*port*))) ,amount))
