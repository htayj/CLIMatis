(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the zones of the systems CLIM3-LAYOUT, CLIM3-GRAPHICS,
;;; CLIM3-INPUT, and CLIM3-TEXT look like only depends on what they are
;;; told, so nobody has to ask them.  See DECLARE-CHANGES-NOTED.
;;;
;;; The following ones are missing, because they depend on zones elsewhere
;;; in the window: scrollbars, layers, and floating zones.

(clim3-ext:declare-changes-noted
 '(clim3:vbox clim3:hbox clim3:pile clim3:grid clim3:table clim3:flow
   clim3:scroll clim3:hscroll clim3:vscroll clim3-ext:fitting-scroll
   clim3:bboard clim3:sponge clim3:hsponge clim3:vsponge
   clim3:brick clim3:hbrick clim3:vbrick
   clim3:hframe clim3:vframe clim3:frame
   clim3:wrap clim3:hsnug clim3:vsnug clim3:border
   clim3:center clim3:top clim3:bottom clim3:left clim3:right
   clim3:top-left clim3:top-right clim3:bottom-left clim3:bottom-right
   clim3:scaled clim3:window
   clim3:vtree clim3-layout::vleaf clim3-layout::v2-node clim3-layout::v3-node
   clim3:htree clim3-layout::hleaf clim3-layout::h2-node clim3-layout::h3-node
   clim3:input clim3:motion
   clim3:image clim3:opaque clim3:masked clim3:translucent clim3:lighten
   clim3:darken clim3:figure
   text line clim3:paragraph clim3:transcript clim3:at)
 :variables '(clim3-rendering:*line-alignment* clim3:*default-text-style*))

(defmethod (setf clim3:ink) :after (new-ink (zone clim3:monochrome))
  (declare (ignore new-ink))
  (clim3-ext:note-changed zone))

;;; The zones in a row stand on its baseline, and a method on BASELINE can
;;; look at anything.
(defmethod clim3-ext:changes-noted-p ((zone row))
  (and (call-next-method)
       (notany #'clim3:zone-p (items zone))))

(defun on-baseline-p (zone)
  (and (typep zone 'clim3:at)
       (eq (valign zone) :baseline)))

(defmethod clim3-ext:changes-noted-p ((zone clim3:bboard))
  (and (call-next-method)
       (notany #'on-baseline-p (clim3:children zone))))
