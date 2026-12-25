(cl:in-package #:clim3-properties)

;;; How much work a change may cause. The limits do not depend on how much else
;;; there is in the window, and no clock is needed.

(defun call-counting-calls (name function)
  "Return the number of times that the function NAME is called by FUNCTION."
  (let ((count 0))
    (sb-ext:without-package-locks
      (sb-int:encapsulate name 'count-calls
                          (lambda (original &rest arguments)
                            (incf count)
                            (apply original arguments)))
      (unwind-protect (funcall function)
        (sb-int:unencapsulate name 'count-calls)))
    count))

(defun work-of-an-update (entry)
  (clim3-port:call-counting-work
   (lambda () (clim3-framebuffer:update-entry entry))
   (clim3-framebuffer:port entry)))

(defproperty limits.a-caret-paints-its-line
    ((line-count (gen-integer-in 10 90)) (line (gen-natural))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.limits)
  (let* ((text (format nil "~{~A~^~%~}"
                       (loop for i below line-count
                             collect (format nil "Line ~D of the page" i))))
         (caret (clim3:brick 2 6))
         (paragraph (clim3:paragraph text))
         (root (clim3:wrap (clim3:pile* (clim3:bboard* caret) paragraph))))
    (setf (clim3:depth (clim3-ext:parent caret)) -1)
    (call-with-damage-window
     root (* scale 200) (* scale 20 line-count) scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let* ((extents '()))
         (clim3-text::map-over-lines (lambda (top bottom) (push (list top bottom) extents))
                                     paragraph)
         (destructuring-bind (top bottom) (nth (mod line line-count) extents)
           (setf (clim3:hpos caret) 20
                 (clim3:vpos caret) (floor (+ top bottom -6) 2))))
       (dotimes (i 3)
         (setf (clim3:children caret) (if (evenp i) (clim3:opaque clim3:+black+) nil))
         (let* ((work '())
                (calls (call-counting-calls
                        'clim3-fonts:text-width
                        (lambda () (setf work (work-of-an-update entry))))))
           (holds (zerop calls))
           ;; The caret hides all of the damage.
           (if (evenp i)
               (holds (zerop (getf work :texts-painted)) "~S" work)
               (holds (<= 1 (getf work :texts-painted) 2) "~S" work))))))))
