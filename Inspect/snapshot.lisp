(cl:in-package #:clim3-inspect)

(defun current-application ()
  (let ((application (clim3-presentation:current-application)))
    (unless (and (typep application 'clim3:standard-application)
		 (typep clim3:*port* 'clim3-framebuffer:framebuffer-port)
		 (eq (clim3:port application) clim3:*port*))
      (error "There is no current application on a framebuffer port."))
    application))

;;; A request, a parameter or a field can have no value yet.  In that
;;; case even an empty sequence or an unchosen alternative matters.
(defun secret-declaration-p (type)
  (or (clim3-presentation:secret-type type nil)
      (typecase type
	(clim3:sequence-type
	 (secret-declaration-p (clim3:element-type type)))
	((or clim3:and-type clim3:or-type)
	 (some #'secret-declaration-p (clim3:types type)))
	(clim3:satisfying-type
	 (secret-declaration-p (clim3-presentation::leading-type type))))))

(defun secret-request-p (request)
  (let ((type (clim3:input-context-type request))
	(default (clim3-presentation::default request)))
    (or (secret-declaration-p type)
	(and default (clim3-presentation:secret-type type (first default))))))

(defun request-data (request)
  (list* :request request
	 :type (clim3:input-context-type request)
	 :prompt (clim3:input-context-prompt request)
	 :part-p (clim3-ext:part-request-p request)
	 :active-p (not (null (member request clim3-ext:*input-context*)))
	 (when (secret-request-p request) (list :secret-p t))))

;;; Name the check that failed.  An application need not say why its
;;; COMMAND-ENABLED-P method returned false.
(defun inactive-reason (name)
  (cond ((not (typep clim3-ext:*command-table* 'clim3:command-table))
	 :no-command-table)
	((not (clim3:command-name-in-table-p name clim3-ext:*command-table*))
	 :not-in-table)
	((clim3:active-command-p name) nil)
	((not (clim3:command-enabled name clim3:*application*)) :disabled)
	(t :command-enabled-p)))

(defun command-data (view)
  (let ((table (clim3:command-table view))
	(result '()))
    (when (typep table 'clim3:command-table)
      (clim3:map-over-command-names
       (lambda (name)
	 (let ((reason (inactive-reason name)))
	   (push (list* :name name :active-p (null reason) :reason reason
			(when (loop for parameter in (clim3-ext:command-parameters name)
				    thereis (secret-declaration-p
					     (clim3-ext:parameter-type parameter)))
			  (list :secret-p t)))
		 result)))
       table))
    (nreverse result)))

;;; TRANSLATE is the applicability query, not CALL-TRANSLATOR.  Only
;;; ordinary translations have an answer now.  In particular, a drag
;;; needs a destination, and an action must never be tried here.
(defun translation-data (zone translator request secret-p)
  (let* ((kind (cond ((typep translator 'clim3:drag-translator) :drag)
		     ((typep translator 'clim3:menu-translator) :menu)
		     ((clim3-presentation::action-p translator) :action)
		     (t :supply)))
	 (result (when (eq kind :supply)
		   (clim3-presentation::translate
		    translator (clim3:gem zone)
		    (clim3:presentation-label zone) request))))
    (list* :translator (clim3:translator-name translator)
	   :request request :kind kind
	   :gesture (clim3:translator-gesture translator)
	   :menu-p (clim3:translator-menu-p translator)
	   :priority (clim3:translator-priority translator)
	   (cond ((or secret-p (secret-request-p request)
		      (and result (clim3-application::secret-answer-type
				   (clim3:input-context-type request)
				   (first result) (second result))))
		  (list :secret-p t))
		 (t (list :command (when (typep (second result) 'clim3:command-type)
				     (first result))))))))

(defun secret-presentation-p (zone)
  (and (typep zone 'clim3:presentation)
       (clim3-presentation:secret-type
	(clim3:presentation-label zone) (clim3:gem zone))))

;;; Copying an enclosing presentation would copy the secret too.  Conversely,
;;; a secret can be displayed using presentations with ordinary labels.
(defun secret-content-p (zone)
  (labels ((visit (child)
	     (when (secret-presentation-p child)
	       (return-from secret-content-p t))
	     (clim3-ext:map-over-children #'visit child)))
    (visit zone))
  (loop for parent = (clim3-ext:parent zone) then (clim3-ext:parent parent)
	while (clim3:zone-p parent)
	thereis (secret-presentation-p parent)))

(defun translations (zone &optional (gesture t) (secret-p (secret-content-p zone)))
  (loop for (translator . request)
	  in (clim3:applicable-translators zone clim3-ext:*input-context*
					    gesture)
	collect (translation-data zone translator request secret-p)))

;;; Half-open pixel bounds, before clipping.  A child of a zone with
;;; no space need not have a layout at all.
(defun bounds (entry zone)
  (when (and (clim3:width zone) (clim3:height zone))
    (multiple-value-bind (root left top scale) (clim3-ext:root-zone zone)
      (declare (ignore root))
      (flet ((pixel (position)
	       (clim3-port:edge (* (clim3-framebuffer:window-scale entry)
				   position))))
	(list (pixel left) (pixel top)
	      (pixel (+ left (* scale (clim3:width zone))))
	      (pixel (+ top (* scale (clim3:height zone)))))))))

(defun presentation-data (entry zone)
  (let* ((secret-p (secret-content-p zone))
	 (translations (translations zone t secret-p)))
    (list* :zone zone :type (clim3:presentation-label zone)
	   :bounds (bounds entry zone)
	   :sensitive-p (not (null (clim3:sensitive-p zone)))
	   :translations translations
	   :commands (loop for data in translations
			   for command = (getf data :command)
			   when command collect command)
	   (if secret-p
	       (list :secret-p t)
	       (list :object (clim3:gem zone)
		     :text (copy-seq (clim3-ext:zone-copy-text zone)))))))

(defun field-data (entry)
  (let ((type (clim3-application::entry-type entry)))
    (list* :id (clim3-application::id entry)
	   :prompt (clim3-application::entry-prompt entry)
	   :type type
	   :required-p (clim3-application::required-p entry)
	   :enabled-p (clim3-application::entry-enabled-p entry)
	   :control (clim3-application::control entry)
	   (when (or (secret-declaration-p type)
		     (some (lambda (object) (clim3-presentation:secret-type type object))
			   (clim3-application::entry-objects entry)))
	     (list :secret-p t)))))

(defun dialog-data (dialog)
  (list :dialog dialog
	:current-p (clim3-application::current-dialog-p dialog)
	:fields (mapcar #'field-data (clim3-application::shown-entries dialog))))

(defun window-data (entry)
  (let ((window (clim3-framebuffer:zone entry))
	(presentations '())
	(dialogs '()))
    (labels ((visit (zone)
	       (typecase zone
		 (clim3:presentation
		  (push (presentation-data entry zone) presentations))
		 (clim3-application::dialog-frame
		  (pushnew (clim3-application::dialog zone) dialogs))
		 (clim3-application::dialog-field
		  (pushnew (clim3-application::host zone) dialogs)))
	       (clim3-ext:map-over-children #'visit zone)))
      (visit window))
    ;; A modal dialog with only gadgets has no frame or text field.
    (let ((dialog clim3-application::*dialog*))
      (when (and dialog (clim3-application::open-p dialog)
		 (eq window (clim3-ext:root-zone
			     (clim3-application::body-wrap dialog))))
	(pushnew dialog dialogs)))
    (list :window window :title (clim3:title window)
	  :width (clim3-framebuffer:width entry)
	  :height (clim3-framebuffer:height entry)
	  :scale (clim3-framebuffer:window-scale entry)
	  :focus (clim3:focused-zone window)
	  :dialogs (mapcar #'dialog-data dialogs)
	  :presentations (nreverse presentations))))

(defun snapshot ()
  "Describe the current application between events, on its own thread.
The result and its rows are property lists. Windows are newest first,
requests innermost first. Objects, types, zones and requests are borrowed
identities, not copies. A translation is an offer, not a hit test."
  (let* ((application (current-application))
	 (view (clim3:current-view application)))
    (list :application application :view view
	  :requests (mapcar #'request-data
			     (clim3-presentation:requests-of application))
	  :commands (command-data view)
	  :windows (loop for window in (clim3-application::windows application)
			 for entry = (clim3-framebuffer:find-zone-entry
				      clim3:*port* window)
			 when entry collect (window-data entry)))))
