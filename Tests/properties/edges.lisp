(cl:in-package #:clim3-properties)

;;; How much a key costs

(defproperty limits.a-key-in-a-typein-paints-the-typein
    ((line-count (gen-integer-in 5 40)) (typed (gen-member "a" "q")))
    (:suite :clim3.properties.limits)
  (call-typing-into-a-pane
   (lambda (entry pane field)
     (declare (ignore field))
     (let ((port (clim3-framebuffer:port entry))
           (top (floor (nth-value 2 (clim3-ext:root-zone pane)))))
       (dotimes (i 2)
         (setf (port-damage port) '())
         (clim3-framebuffer:handle-text-input entry typed)
         (let ((work (work-of-an-update entry)))
           (holds (consp (port-damage port)))
           (loop for (nil vstart) in (port-damage port)
                 do (holds (>= vstart top)))
           ;; Neither the contents of the window nor the window itself.
           (holds (<= (getf work :layouts) 40) "~S" work)
           (holds (<= (getf work :nodes-built) 60) "~S" work)))))
   '("abbot" "abel")
   :above (clim3:vbox (mapcar #'clim3-gadgets:text (lines-of-text line-count)))))

;;; The window is laid out for each change at its bottom, but its contents only when they
;;; get another height.

(defvar *contents-layouts* 0)

(defclass counting-contents (clim3:wrap) ())

(defmethod clim3-ext:impose-child-layouts :before ((zone counting-contents))
  (incf *contents-layouts*))

(clim3-ext:declare-changes-noted '(counting-contents) :any-function-p t)

(defproperty limits.contents-are-laid-out-for-another-height
    ((heights (list (gen-integer-in 1 5) :min-length 2 :max-length 6)))
    (:suite :clim3.properties.limits)
  (let ((window (clim3:window (make-instance 'counting-contents :child (edge-tile 10))))
        (holder (clim3:wrap (edge-tile (first heights)))))
    (call-with-damage-window
     window 60 80 1
     (lambda (entry)
       (clim3-gadgets:show-edge-zone window holder :bottom 'clim3-gadgets:transient-zone)
       (clim3-framebuffer:update-entry entry)
       (loop for (old new) on heights
             until (null new)
             do (let ((*contents-layouts* 0))
                  (setf (clim3:child holder) (edge-tile new 3))
                  ;; The check lays out everything once more.
                  (let ((clim3-ext:*check-noted-changes-p* nil))
                    (clim3-framebuffer:update-entry entry))
                  (holds (= *contents-layouts* (if (classify (= old new)) 0 1)))
                  (clim3-framebuffer:update-entry entry)))))))

;;; Moving pixels below them

(defproperty moves.with-something-at-the-edges
    ((typein-p (gen-boolean)) (typeout-p (gen-boolean))
     (updates (list (tuple (gen-integer-in -12 12) (gen-member nil nil :typein :typeout :typeout-scrolled))
                    :min-length 1 :max-length 6))
     (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.moves)
  (with-every-move ()
    (let* ((view (make-view-of-rows
                  (clim3:vbox (loop for i below 30
                                    collect (clim3:left (simple-row :text (mod i 6)))))))
           (window (clim3:window (scrolled-scroller view)))
           (typein nil))
      (call-with-damage-window
       window (ceiling (* scale 120)) (ceiling (* scale 100)) scale
       (lambda (entry)
         (let ((port (clim3-framebuffer:port entry))
               (shown (check-damage entry (copy-pixels entry))))
           (flet ((typeouts () (clim3-application::shown-typeouts port))
                  (toggle-typein ()
                    (if typein
                        (clim3-gadgets:hide-edge-zone (shiftf typein nil))
                        (setf typein (show-typein
                                      window (clim3:border 2 (edge-tile 12)))))))
             (flet ((toggle-typeout ()
                      (if (typeouts)
                          (mapc #'clim3-application::hide-typeout (typeouts))
                          (clim3:with-typeout (stream :window window)
                            (dotimes (i 9) (format stream "line ~D~%" i))))))
               (when typein-p (toggle-typein))
               (when typeout-p (toggle-typeout))
               (loop for (distance change) in (cons '(0 nil) updates)
                     do (clim3:scroll-by (scrolled-scroller view) 0 distance)
                        (ecase change
                          ((nil))
                          (:typein (toggle-typein))
                          (:typeout (toggle-typeout))
                          (:typeout-scrolled
                           (dolist (typeout (typeouts))
                             (clim3:scroll-by (clim3-application::output-viewport typeout)
                                              0 distance))))
                        (let ((work (clim3-port:call-counting-work
                                     (lambda () (setf shown (check-damage entry shown)))
                                     port)))
                          (classify (if (plusp (getf work :pixels-moved))
                                        :moved :painted))))))))))))
