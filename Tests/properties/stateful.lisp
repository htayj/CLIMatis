(cl:in-package #:clim3-properties)

;;; A window under a random sequence of everything that can happen to it. Every
;;; subset of a sequence is valid: indices are taken modulo what exists, and an
;;; operation on a window that is not connected does nothing.

(defun window-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:move :leave :resize :set-slot :clear-slot :place :press :release
                 :wheel :key :close :connect :force))
       t))

(define-generator gen-window-operation () #'window-operation-p
  (frequency
   (6 (tuple :move (gen-integer-in -5 85) (gen-integer-in -5 85)))
   (1 (tuple :leave))
   (2 (tuple :resize (gen-window-size) (gen-window-size)))
   (4 (tuple :set-slot (gen-natural) (chain () (gen-zone 2))))
   (1 (tuple :clear-slot (gen-natural)))
   (3 (tuple :place (gen-natural) (gen-integer-in -30 70) (gen-integer-in -30 70)))
   (1 (tuple :press (gen-integer-in 1 9) (gen-modifier-mask)))
   (1 (tuple :release (gen-integer-in 1 9) (gen-modifier-mask)))
   (1 (tuple :wheel (gen-integer-in -30 30) (gen-integer-in -30 30)))
   (1 (tuple :key (gen-key-argument) (gen-modifier-mask)))
   (1 (tuple :close))
   (1 (tuple :connect))
   (1 (tuple :force))))

(defstruct (window-state (:conc-name window-))
  zone port (entry nil) (pointer nil))

(defun window-connect (state)
  (clim3:connect (window-zone state) (window-port state))
  (setf (window-entry state)
        (clim3-framebuffer:find-zone-entry (window-port state) (window-zone state))
        (window-pointer state) nil))

(defun apply-window-operation (state operation)
  (let ((entry (window-entry state)))
    (flet ((nth-of (vector index)
             (and (plusp (length vector))
                  (aref vector (mod index (length vector))))))
      (destructuring-bind (kind &rest arguments) operation
        (classify kind)
        (ecase kind
          ((:move :leave)
           (when entry
             (setf (window-pointer state) (apply-pointer-operation entry operation))))
          (:resize
           (when entry
             (set-test-entry-size entry (first arguments) (second arguments))))
          (:set-slot
           (let ((slot (nth-of *zone-slots* (first arguments))))
             (setf (clim3:children slot) (build-zone (second arguments)))))
          (:clear-slot
           (let ((slot (nth-of *zone-slots* (first arguments))))
             (unless (eq slot (window-zone state))
               (setf (clim3:children slot) nil))))
          (:place
           (let ((zone (nth-of *zone-movables* (first arguments))))
             (when zone
               (setf (clim3:hpos zone) (second arguments)
                     (clim3:vpos zone) (third arguments)))))
          (:press
           (when entry
             (clim3-framebuffer:handle-button-press
              entry (first arguments) (second arguments))))
          (:release
           (when entry
             (clim3-framebuffer:handle-button-release
              entry (first arguments) (second arguments))))
          (:wheel
           (when entry
             (clim3-framebuffer:handle-scroll
              entry (first arguments) (second arguments) 0)))
          (:key
           (when entry
             (clim3-framebuffer:handle-key-press
              entry (first arguments) (second arguments))
             (clim3-framebuffer:handle-key-release
              entry (first arguments) (second arguments))))
          (:close
           (when entry
             (let ((asked nil))
               (with-simple-restart (abort "Return from the event loop.")
                 (handler-bind ((clim3:close-requested
                                  (lambda (condition)
                                    (setf asked (clim3:zone condition)))))
                   (clim3-framebuffer:handle-close-request entry)))
               (holds (eq asked (window-zone state)))
               (setf (window-entry state) nil
                     (window-pointer state) nil))))
          (:connect
           (unless entry
             (window-connect state)))
          (:force
           (when entry
             (clim3-framebuffer:update-entry entry :force t))))))))

(defun check-window (state)
  (let ((zone (window-zone state))
        (port (window-port state))
        (entry (window-entry state)))
    (holds (null (test-port-problems port)))
    (cond ((null entry)
           (holds (null (clim3-ext:parent zone)))
           (holds (null (clim3-framebuffer:zone-entries port)))
           (holds (null (entered-zones *zone-log*))))
          (t
           (clim3-framebuffer:update-entry entry)
           (let ((width (clim3-framebuffer:width entry))
                 (height (clim3-framebuffer:height entry)))
             (holds (eq (clim3-ext:parent zone) port))
             (holds (null (first-difference (shown-pixels entry)
                                            (reference-render zone width height))))
             (holds (same-zones-p
                     (entered-zones *zone-log*)
                     (reference-during-capture
                      (expected-zones zone width height (window-pointer state))
                      (clim3:captured-zone port)))))))))

(defproperty stateful.window-stays-consistent
    ((descriptor (gen-zone))
     (operations (list (gen-window-operation))))
    (:suite :clim3.properties.stateful :cost :stateful)
  (with-zone-registry ()
    (let* ((port (make-instance 'test-port))
           (state (make-window-state :zone (build-zone (list :slot descriptor))
                                     :port port))
           (clim3:*port* port)
           (clim3:*key-handler* clim3:*null-key-handler*)
           (clim3:*button-handler* clim3:*null-button-handler*))
      (window-connect state)
      (set-test-entry-size (window-entry state) 60 60)
      (check-window state)
      (dolist (operation operations)
        (apply-window-operation state operation)
        (check-window state))
      (clim3:disconnect (window-zone state) port)
      (setf (window-entry state) nil)
      (check-window state))))

(defproperty stateful.windows-do-not-disturb-each-other
    ((first-descriptor (gen-zone))
     (second-descriptor (gen-zone))
     (operations (list (tuple (gen-boolean) (gen-window-operation)))))
    (:suite :clim3.properties.stateful :cost :stateful)
  (let* ((port (make-instance 'test-port))
         (clim3:*port* port)
         (clim3:*key-handler* clim3:*null-key-handler*)
         (clim3:*button-handler* clim3:*null-button-handler*)
         (windows
           (loop for descriptor in (list first-descriptor second-descriptor)
                 collect (with-zone-registry ()
                           (let ((state (make-window-state
                                         :zone (build-zone (list :slot descriptor))
                                         :port port)))
                             (window-connect state)
                             (set-test-entry-size (window-entry state) 40 40)
                             (list state *zone-log* *zone-slots* *zone-movables*
                                   *zone-painted*))))))
    (flet ((call-with-window (window function)
             (destructuring-bind (state *zone-log* *zone-slots* *zone-movables*
                                  *zone-painted*)
                 window
               (multiple-value-prog1 (funcall function state)
                 (setf (second window) *zone-log*)))))
      (flet ((check ()
               (dolist (window windows)
                 (call-with-window
                  window
                  (lambda (state)
                    (let ((entry (window-entry state)))
                      (holds (null (test-port-problems port)))
                      (when entry
                        (clim3-framebuffer:update-entry entry)
                        (holds (null (first-difference
                                      (shown-pixels entry)
                                      (reference-render
                                       (window-zone state)
                                       (clim3-framebuffer:width entry)
                                       (clim3-framebuffer:height entry))))))))))))
        (loop for (second-p operation) in operations
              do (call-with-window
                  (if second-p (second windows) (first windows))
                  (lambda (state)
                    ;; With two windows, closing one leaves the other, so the
                    ;; number of windows of the port is checked here.
                    (apply-window-operation state operation)))
                 (holds (= (length (clim3-framebuffer:zone-entries port))
                           (count-if #'window-entry windows :key #'first)))
                 (check))
        (dolist (window windows)
          (call-with-window
           window
           (lambda (state)
             (clim3:disconnect (window-zone state) port)
             (holds (null (entered-zones *zone-log*))))))
        (holds (null (clim3-framebuffer:zone-entries port)))))))
