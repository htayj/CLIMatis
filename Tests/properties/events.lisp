(cl:in-package #:clim3-properties)

;;; The parts of the CLX backend that do not need a display.

(defun clx-press-p (press)
  (and (consp press) (= (length press) 5) (every #'integerp press)))

(define-generator gen-clx-press () #'clx-press-p
  (tuple (gen-integer-in 0 1)
         (gen-integer-in 1 3)
         (frequency (4 (gen-integer-in 0 600)) (1 (gen-integer-in 0 100000)))
         (gen-integer-in 0 12) (gen-integer-in 0 12)))

(defun reference-click-count (presses)
  "The click count of the first of PRESSES, which are newest first, each one a
list of a window, a button, a time, and a position."
  (destructuring-bind ((window button time hpos vpos) &rest earlier) presses
    (if (and earlier
             (destructuring-bind (window-2 button-2 time-2 hpos-2 vpos-2)
                 (first earlier)
               (and (= window window-2) (= button button-2)
                    (<= (- time time-2) 500)
                    (<= (abs (- hpos hpos-2)) 5)
                    (<= (abs (- vpos vpos-2)) 5))))
        (1+ (reference-click-count earlier))
        1)))

(defproperty events.clx-clicks-are-counted
    ((start (gen-integer-in 0 #xffffffff))
     (presses (list (gen-clx-press))))
    (:suite :clim3.properties.events)
  (let ((counter (clim3-clx-framebuffer::make-click-counter))
        (time start)
        (earlier '()))
    (loop for (window button delay hpos vpos) in presses
          do (incf time delay)
             (push (list window button time hpos vpos) earlier)
             (let ((count (clim3-clx-framebuffer::count-click
                           counter window button (ldb (byte 32 0) time) hpos vpos)))
               (classify count)
               (holds (= count (reference-click-count earlier)))))))

(defproperty events.clx-buttons-are-decoded
    ((button (gen-integer-in 0 255))
     (state (gen-integer-in 0 #xffff)))
    (:suite :clim3.properties.events)
  (let ((decoded (clim3-ext:standard-button-decoder
                  (make-instance 'clim3-clx-framebuffer::clx-framebuffer-port)
                  button state)))
    (holds (eq (first decoded)
               (if (<= 1 button 9)
                   (alexandria:make-keyword (format nil "BUTTON-~D" button))
                   :button-other)))
    (holds (every #'keywordp (rest decoded)))))
