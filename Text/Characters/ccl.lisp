(cl:in-package #:clim3-characters)

;;; The entry points of ICU have the major version of the library as a suffix.
(defvar *library-name* (or (uiop:getenvp "CLIM3_ICU_LIBRARY")
			   (error "Set CLIM3_ICU_LIBRARY to the versioned libicuuc.so file.")))
(defvar *library* (cffi:load-foreign-library *library-name*))

(defun entry-point (name)
  (let ((symbol (format nil "~A_~A" name (pathname-type *library-name*))))
    (or (cffi:foreign-symbol-pointer symbol :library *library*)
	(error "No entry point ~A in ~A." symbol *library-name*))))

(defmacro call-icu (name &rest arguments)
  `(cffi:foreign-funcall-pointer (load-time-value (entry-point ,name)) () ,@arguments))

(defun property (char number)
  (call-icu "u_getIntPropertyValue" :int32 (char-code char) :int number :int))

;;; Use the short names of the Unicode properties, as in PropertyValueAliases.txt.
(defun property-names (number)
  (let* ((limit (1+ (call-icu "u_getIntPropertyMaxValue" :int number :int)))
	 (names (make-array limit)))
    (dotimes (i limit names)
      (let ((name (call-icu "u_getPropertyValueName" :int number :int i :int 0 :string)))
	(setf (aref names i) (when name (intern (string-upcase name) :keyword)))))))

(defun bidi-class (char)
  (aref (load-time-value (property-names #x1000))
	(call-icu "u_charDirection" :int32 (char-code char) :int)))

(defun mirrored-p (char)
  (not (zerop (call-icu "u_isMirrored" :int32 (char-code char) :int8))))

;;; ICU returns CHAR itself when there is no mirroring glyph.
(defun bidi-mirroring-glyph (char)
  (let ((mirror (call-icu "u_charMirror" :int32 (char-code char) :int32)))
    (unless (= mirror (char-code char)) (code-char mirror))))

(defun general-category (char)
  (aref (load-time-value (property-names #x1005)) (property char #x1005)))

(defun line-break-class (char)
  (aref (load-time-value (property-names #x1008)) (property char #x1008)))

(defun east-asian-width (char)
  (aref (load-time-value (property-names #x1004)) (property char #x1004)))

(defun default-ignorable-p (char)
  (not (zerop (property char 5))))

(defun combining-class (char)
  (property char #x1002))

(defun normalized-pair (char mark)
  (cffi:with-foreign-objects ((status :int) (result :uint16 32))
    (setf (cffi:mem-ref status :int) 0)
    (let ((normalizer (call-icu "unorm2_getNFCInstance" :pointer status :pointer)))
      (when (plusp (cffi:mem-ref status :int))
	(error "Could not obtain the NFC normalizer."))
      (cffi:with-foreign-string ((source bytes) (coerce (list char mark) 'string)
				 :encoding :utf-16le :null-terminated-p nil)
	(let ((size (call-icu "unorm2_normalize" :pointer normalizer :pointer source
			      :int (/ bytes 2) :pointer result :int 32 :pointer status :int)))
	  (when (plusp (cffi:mem-ref status :int))
	    (error "Could not normalize ~S and ~S." char mark))
	  (cffi:foreign-string-to-lisp result :count (* 2 size) :encoding :utf-16le))))))
