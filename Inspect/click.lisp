(cl:in-package #:clim3-inspect)

(defun action-refusal (zone)
  (when (typep zone 'clim3:action)
    (let ((action (clim3:action zone)))
      (when (clim3-command::action-p action)
	(or (inactive-reason (clim3-command::action-command-name action))
	    (unless (clim3-gadgets::available-p action)
	      :no-matching-request))))))

(defun refusal (zone event pointed taker)
  (or (action-refusal zone)
      (cond ((and (typep zone 'clim3-gadgets:gadget)
		  (not (clim3-gadgets:active-p zone)))
	     :inactive-gadget)
	    ((clim3-input::reserved-press-p zone event) :reserved-press)
	    ((and taker (not (eq zone taker))) :another-zone-accepts)
	    ((not (typep zone 'clim3:presentation)) :press-declined)
	    ((null clim3-ext:*input-context*) :no-request)
	    ((null (clim3:applicable-translators zone clim3-ext:*input-context*))
	     :no-translation)
	    ((not (eq zone pointed)) :not-pointed)
	    ((null (clim3:applicable-translators
		    zone clim3-ext:*input-context* event))
	     :no-matching-gesture)
	    (t :press-declined))))

(defun acceptance (zone event translations)
  (cond ((and (typep zone 'clim3-gadgets::release-mixin)
	      (clim3-gadgets::click-gesture zone event))
	 :on-release)
	((find :drag translations :key (lambda (data) (getf data :kind)))
	 :drag-or-click)
	((not (null translations)) :translation)
	((eq (clim3-ext:press-effect zone event) :focus) :focus)
	(t :accepts-press)))

;;; As for keyboard hints, ask the path who would take the press.  Do not
;;; preview it: even a preview can dismiss what is in the window.
(defun press-data (entry zone event hpos vpos)
  (let* ((path (clim3-framebuffer::path-at-pixel entry hpos vpos))
	 (pointed (clim3-ext:find-sensitive-zone path))
	 (taker (clim3-framebuffer::press-taker path event))
	 (clim3-ext:*pointed-zone* pointed)
	 (accepted-p (eq zone taker))
	 (translations (when (and accepted-p (eq zone pointed)
				  (typep zone 'clim3:presentation))
			 (translations zone event))))
    (list :clickable-p accepted-p
	  :reason (cond (accepted-p (acceptance zone event translations))
			((not (member zone path)) :not-on-path)
			(t (refusal zone event pointed taker)))
	  :pointed pointed :taker taker :translations translations)))

(defun prediction (entry zone event hpos vpos)
  (let ((captured (clim3-framebuffer::captured-zone entry)))
    (cond ((not (and (< -1 hpos (clim3-framebuffer:width entry))
		     (< -1 vpos (clim3-framebuffer:height entry))))
	   (list :clickable-p nil :reason :outside-window))
	  (captured
	   (list :clickable-p nil :reason :captured :taker captured))
	  ((not (clim3-framebuffer::reachable-p entry zone))
	   (list :clickable-p nil :reason :blocked-by-layer))
	  (t (press-data entry zone event hpos vpos)))))

(defun why-click (zone &key hpos vpos (button :button-1) modifiers (click-count 1))
  "Would ZONE take this press now? Return a property list with :CLICKABLE-P
and :REASON. HPOS and VPOS are window pixels, defaulting to the center of
ZONE. Ask between events as for SNAPSHOT. This predicts the press only;
it does not run motion, preview, event handlers or a subsequent release."
  (let* ((application (current-application))
	 (window (clim3-ext:root-zone zone))
	 (entry (when (member window (clim3-application::windows application))
		  (clim3-framebuffer:find-zone-entry clim3:*port* window)))
	 (area (when entry (bounds entry zone))))
    (cond ((null entry) (list :clickable-p nil :reason :not-in-application))
	  ((or (null area) (clim3-framebuffer::empty-area-p area))
	   (list :clickable-p nil :reason :no-area))
	  (t
	   (destructuring-bind (left top right bottom) area
	     (let ((hpos (or hpos (floor (+ left right) 2)))
		   (vpos (or vpos (floor (+ top bottom) 2)))
		   (event (make-instance 'clim3:button-press-event
			    :button button :modifiers modifiers
			    :click-count click-count)))
	       (list* :hpos hpos :vpos vpos
		      (prediction entry zone event hpos vpos))))))))
