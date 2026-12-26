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

;;; One change in a window with many zones

(defun crowd (count)
  "COUNT small zones, each with a color inside."
  (loop for i below count
        collect (clim3:border 1 (clim3:wrap (clim3:brick 6 4 (color-tile i 6 4))))))

(defparameter *crowd-places*
  (list (list :vbox #'clim3:vbox)
        (list :flow (lambda (zones) (clim3:flow zones :hspacing 1 :vspacing 1)))
        (list :vtree (lambda (zones)
                       (let ((tree (clim3:vtree)))
                         (loop for zone in zones
                               for i from 0
                               do (clim3:insert-zone tree zone i))
                         tree)))))

(defun work-of-one-change (place count index change)
  "What the update after one change does, and what the next one does."
  (let* ((zones (crowd count))
         (holder (clim3:child (elt zones (mod index count))))
         (results '()))
    (call-with-damage-window
     (clim3:wrap (funcall (second (assoc place *crowd-places*)) zones)) 900 (* 10 count) 1
     (lambda (entry)
       (dotimes (i 3)
         (clim3-framebuffer:update-entry entry))
       (ecase change
         (:child (setf (clim3:child holder) (clim3:brick 6 4 (color-tile 5 6 4))))
         (:look (clim3-ext:note-changed holder)))
       (push (work-of-an-update entry) results)
       (push (work-of-an-update entry) results)))
    (nreverse results)))

(defproperty limits.one-change-costs-the-same-among-many
    ((place (apply #'gen-member (mapcar #'first *crowd-places*)))
     (index (gen-natural))
     (change (gen-member :child :look)))
    (:suite :clim3.properties.limits :cost :heavy)
  (destructuring-bind ((few few-after) (many many-after))
      (loop for count in '(20 400)
            collect (work-of-one-change place count index change))
    (loop for name in '(:nodes-built :nodes-compared)
          do (holds (<= (getf many name) (+ 12 (getf few name)))
                    "~S ~S ~S" name few many))
    ;; The next update asks nobody whom it knows.
    (loop for after in (list few-after many-after)
          for work in (list few many)
          do (holds (<= (getf after :zones-examined) (getf work :nodes-built))
                    "~S ~S" work after)
             (holds (zerop (getf after :layouts)) "~S" after))))

;;; One change in a long list, of which twenty rows are in view

(defun long-list (count)
  "Return a scroller in the middle of a list of COUNT rows, the list, and the row at the
top of the view."
  (let ((tree (clim3:vtree))
        (top (floor count 2))
        (first-row nil))
    (dotimes (i count)
      (let ((row (color-tile i 40 10)))
        (when (= i top)
          (setf first-row row))
        (clim3:insert-zone tree row i)))
    (let ((scroller (clim3:vscroll tree)))
      (values scroller tree first-row top))))

(defparameter *list-changes*
  (list (list :row-in-view
              (lambda (scroller tree row top)
                (declare (ignore scroller tree top))
                (setf (clim3:children row) (clim3:opaque clim3:+black+))))
        (list :row-out-of-view
              (lambda (scroller tree row top)
                (declare (ignore scroller row top))
                (setf (clim3:children (clim3:find-zone tree 0))
                      (clim3:opaque clim3:+black+))))
        (list :scroll
              (lambda (scroller tree row top)
                (declare (ignore tree row))
                (clim3:scroll-to scroller 0 (* 10 (1+ top)))))
        (list :append
              (lambda (scroller tree row top)
                (declare (ignore scroller row top))
                (clim3:insert-zone tree (color-tile 1 40 10) (clim3:zone-count tree))))
        (list :insert-in-view
              (lambda (scroller tree row top)
                (declare (ignore scroller row))
                (clim3:insert-zone tree (color-tile 1 40 10) (+ top 3))))
        (list :delete-in-view
              (lambda (scroller tree row top)
                (declare (ignore scroller row))
                (clim3:delete-zone tree (+ top 3))))))

(defun work-in-a-long-list (count change)
  (multiple-value-bind (scroller tree row top) (long-list count)
    (let ((work '()))
      (call-with-damage-window
       (clim3:wrap (clim3:brick 40 200 scroller)) 40 200 1
       (lambda (entry)
         (clim3-framebuffer:update-entry entry)
         (clim3:scroll-to scroller 0 (* 10 top))
         (dotimes (i 2)
           (clim3-framebuffer:update-entry entry))
         (funcall (second (assoc change *list-changes*)) scroller tree row top)
         (setf work (work-of-an-update entry))))
      work)))

;;; The tree has a few more levels when there are more rows, and each has a node.
(defproperty limits.one-change-costs-the-same-in-a-long-list
    ((change (apply #'gen-member (mapcar #'first *list-changes*))))
    (:suite :clim3.properties.limits :cost :heavy)
  (let ((few (work-in-a-long-list 100 change))
        (many (work-in-a-long-list 10000 change)))
    (loop for name in '(:nodes-built :nodes-compared :zones-examined :zones-painted)
          do (holds (<= (getf many name) (+ 30 (getf few name)))
                    "~S ~S ~S" name few many))))
