(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the zones of the systems CLIM3-LAYOUT, CLIM3-GRAPHICS,
;;; CLIM3-INPUT, and CLIM3-TEXT look like only depends on what they are
;;; told, so nobody has to ask them.  See DECLARE-CHANGES-NOTED.
;;;
;;; The following ones are missing.  Scrollbars, layers, and floating zones
;;; depend on zones elsewhere in the window.  The opacities of a masked zone
;;; belong to the client, who can modify them.

(setf clim3-zone::*object-first-functions*
      (list #'clim3-ext:scrollable-p #'clim3:find-zone
	    #'clim3-color:tile-part))

;;; What the methods of these zones call for the zones and for the objects
;;; that they contain.
(setf clim3-zone::*display-functions*
      (append clim3-zone::*display-functions*
	     (list #'clim3-ext:covers-p
		   #'clim3-ext:looks-the-same-anywhere-p
		   #'clim3-paint:even-part #'clim3-ext:layers
		   #'clim3:scale-factor #'clim3:zone-count
		   #'clim3:ink #'clim3:color #'clim3:opacity #'clim3:pixels
		   #'clim3:red #'clim3:green #'clim3:blue
		   #'clim3-color:ink-appearance
		   #'clim3-color:solid-ink-p
		   #'clim3-color:tile-hpos #'clim3-color:tile-vpos
		   #'clim3:family #'clim3:face #'clim3:size
		   #'clim3:thickness #'clim3:cap #'clim3:joint
		   #'clim3:dashes #'clim3:dash-phase
		   #'chars #'style)
	     clim3-zone::*object-first-functions*))

;;; A window asks its layers whether they take space.
(setf clim3-zone::*child-functions*
      (append clim3-zone::*child-functions*
	      (list #'clim3-ext:takes-space-p)))

(clim3-zone::remember-plain-methods)

(setf clim3-zone::*measure-functions*
      (list (lambda () clim3:*default-text-style*)
	    (lambda () clim3-fonts::*font-generation*)
            'clim3::rendition-measures
            'clim3-zone::size-definition-count))

(clim3-zone::watch-sizes #'clim3-ext:baseline)

(clim3-ext:declare-changes-noted
 '(clim3:vbox clim3:hbox clim3:pile clim3:grid clim3:table clim3:flow
   clim3:scroll clim3:hscroll clim3:vscroll clim3:following-vscroll
   clim3-ext:fitting-scroll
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
   clim3:image clim3:opaque clim3:translucent clim3:lighten
   clim3:darken clim3:figure clim3:graph
   text line clim3:paragraph indented clim3:transcript clim3:at rendition-wrap)
 :variables (list 'clim3-rendering:*line-alignment* 'clim3:*default-text-style*
                  #'clim3::rendition-environment)
 :any-function-p t)

;;; Nothing modifies these objects, but a zone that contains one of another
;;; class has to be asked.
(clim3-ext:declare-changes-noted
 '(clim3:color clim3:pixel clim3:tile clim3:hatch
   clim3:text-style clim3:line-style))

(defmethod clim3-ext:object-noted-p ((ink clim3:pixel))
  (and (call-next-method)
       (clim3-ext:object-noted-p (clim3:color ink))))

(defmethod clim3-ext:object-noted-p ((ink clim3:hatch))
  (and (call-next-method)
       (clim3-ext:object-noted-p (clim3-color::stripe-ink ink))
       (clim3-ext:object-noted-p (clim3-color::background ink))))

(defmethod (setf clim3:ink) :after (new-ink (zone clim3:monochrome))
  (declare (ignore new-ink))
  (clim3-zone::mark-changed zone))

(defmethod clim3-ext:changes-noted-p ((zone clim3:monochrome))
  (and (call-next-method)
       (clim3-ext:object-noted-p (clim3:ink zone))))

(defmethod clim3-ext:changes-noted-p ((zone clim3:figure))
  (and (call-next-method)
       (clim3-ext:object-noted-p (clim3-graphics::line-style zone))))

(defmethod clim3-ext:changes-noted-p ((zone clim3:graph))
  (and (call-next-method)
       (clim3-ext:object-noted-p (clim3:ink zone))
       (clim3-ext:object-noted-p (clim3-graphics::line-style zone))))

(defmethod clim3-ext:changes-noted-p ((zone text))
  (and (call-next-method)
       (clim3-ext:object-noted-p (style zone))
       (every #'clim3-ext:object-noted-p (rendition-inks (text-value zone)))))

;;; The baseline of these zones only depends on their own sprawls and contents.
(clim3-ext:declare-changes-noted
 '(line clim3:paragraph clim3:brick)
 :functions (list #'clim3-ext:baseline))

;;; Return true if the row that ITEM is in is marked whenever its baseline can
;;; change.  A method on BASELINE can look at anything, for example at the
;;; zones below, which only mark the zones above when their sprawls change.
(defun baseline-noted-p (item)
  (and (typep item '(or row clim3:brick))
       (clim3-ext:methods-noted-p item #'clim3-ext:baseline)
       (clim3-ext:changes-noted-p item)))

;;; The zones in a row stand on its baseline.
(defmethod clim3-ext:changes-noted-p ((zone row))
  (and (call-next-method)
       (clim3-ext:object-noted-p (style zone))
       (every (lambda (item)
		(or (integerp item)
		    (and (typep item 'run)
			 (clim3-ext:object-noted-p (style item))
                         (every #'clim3-ext:object-noted-p (rendition-inks (run-value item))))
		    (baseline-noted-p item)))
	      (items zone))))

;;; The same is true of a zone that moves itself to a baseline.
(defmethod clim3-ext:child-noted-p ((child clim3:at))
  (and (call-next-method)
       (not (and (eq (valign child) :baseline)
		 (movable-p child)))))

(defmethod (setf clim3-ext:layers) :after (new-layers (window clim3:window))
  (declare (ignore new-layers))
  (clim3-zone::mark-changed window))
