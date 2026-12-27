(cl:in-package #:clim3-properties)

;;; What the threads of a Lisp share: fonts and their files, types without parameters,
;;; and named colors. Several threads ask for them at the same time, beginning with
;;; empty tables.

(defparameter *shared-variables*
  '(clim3-fonts::*font-families* clim3-fonts::*fonts* clim3-fonts::*scaled-fonts*
    clim3-fonts::*font-loaders* clim3-fonts::*questions* clim3-fonts::*candidates*
    clim3-fonts::*candidate-source* clim3-fonts::*found-glyphs*
    clim3-fonts::*letter-extents* clim3-presentation::*parameterless-types*
    clim3-color::*colors*))

(defun results-of-threads (functions)
  "Call FUNCTIONS at the same time, with the tables of this thread. An error is a result,
and so is a full heap."
  (let* ((start (sb-thread:make-semaphore))
         (values (mapcar #'symbol-value *shared-variables*))
         (threads (loop for function in functions
                        collect (let ((function function))
                                  (bt:make-thread
                                   (lambda ()
                                     (progv *shared-variables* values
                                       (sb-thread:wait-on-semaphore start)
                                       (handler-case (funcall function)
                                         (serious-condition (condition) condition))))
                                   :name "sharing")))))
    (sb-thread:signal-semaphore start (length threads))
    (mapcar #'bt:join-thread threads)))

(defun call-with-empty-tables (function)
  (flet ((table (test)
           (make-hash-table :test test :synchronized t)))
    (multiple-value-bind (fonts scaled-fonts) (clim3-fonts::make-font-tables)
      (let ((clim3-fonts::*fonts* fonts)
            (clim3-fonts::*scaled-fonts* scaled-fonts)
            (clim3-fonts::*font-loaders* (table #'equal))
            (clim3-fonts::*found-glyphs* (table #'equal))
            (clim3-fonts::*letter-extents* (table #'eq))
            (clim3-presentation::*parameterless-types* (table #'eq))
            (clim3-color::*colors* (table #'equal)))
        (funcall function)))))

(defmacro with-empty-tables (() &body body)
  `(call-with-empty-tables (lambda () ,@body)))

(defun rotated (list count)
  (let ((count (mod count (length list))))
    (append (nthcdr count list) (subseq list 0 count))))

(defun loader-of (font)
  (if (typep font 'clim3-truetype:font-instance)
      (clim3-truetype:font-loader font)
      nil))

(defun file-of (loader)
  (pathname (zpb-ttf::input-stream loader)))

(define-generator gen-font-requests () #'listp
  (list (tuple (gen-text-style) (gen-member 1 2 3/2) (gen-mixed-text))
        :min-length 1 :max-length 3))

(defproperty threads.fonts-are-the-same-for-all
    ((requests (gen-font-requests)) (count (gen-integer-in 2 4)))
    (:suite :clim3.properties.threads :cost :stateful)
  "Each thread begins with another request, and gets what a single thread gets."
  (flet ((answer (request)
           (destructuring-bind (style scale text) request
             (let ((font (clim3-fonts:text-style-to-font (aref *text-styles* style) scale)))
               (list request font (remembered-run font text))))))
    (with-test-fonts ()
      (let ((expected (with-empty-tables () (mapcar #'answer requests))))
        (with-empty-tables ()
          (let ((results (results-of-threads
                          (loop for i from 0 below count
                                collect (let ((requests (rotated requests i)))
                                          (lambda () (mapcar #'answer requests))))))
                (loaders '()))
            (dolist (result results)
              (holds (listp result) "~A" result)
              (loop for (request font run) in result
                    do (destructuring-bind (style scale text) request
                         (declare (ignore text))
                         (holds (eq font (clim3-fonts:text-style-to-font
                                          (aref *text-styles* style) scale))
                                "~S" request))
                       (holds (equalp run (third (assoc request expected :test #'equal)))
                              "~S" request)
                       (unless (null (loader-of font))
                         (pushnew (loader-of font) loaders))))
            ;; There is one loader for each file, and it can still read.
            (dolist (loader loaders)
              (holds (open-stream-p (zpb-ttf::input-stream loader)))
              (holds (= 1 (count (file-of loader) loaders
                                 :key #'file-of :test #'equal))))))))))

(defparameter *shared-types*
  '(integer string symbol number t character clim3:command package pathname))

(defproperty threads.types-are-the-same-for-all
    ((indices (list (gen-integer-in 0 (1- (length *shared-types*)))
                    :min-length 1 :max-length 9))
     (count (gen-integer-in 2 4)))
    (:suite :clim3.properties.threads :cost :stateful)
  (let ((names (loop for index in indices collect (nth index *shared-types*))))
    (with-empty-tables ()
      (dolist (result (results-of-threads
                       (loop repeat count
                             collect (lambda () (mapcar #'clim3:ptype names)))))
        (holds (listp result) "~A" result)
        (holds (every #'eq result (mapcar #'clim3:ptype names)))))))

(defproperty threads.names-of-colors-are-kept
    ((colors (gen-integer-in 1 300)) (count (gen-integer-in 2 4)))
    (:suite :clim3.properties.threads :cost :stateful)
  "Each thread gives names of its own."
  (flet ((name (thread i) (format nil "color ~D of ~D" i thread)))
    (with-empty-tables ()
      (let ((results (results-of-threads
                      (loop for thread from 0 below count
                            collect (let ((thread thread))
                                      (lambda ()
                                        (dotimes (i colors t)
                                          (clim3:name-color
                                           (clim3:make-color (/ i 300) (/ thread 4) 0)
                                           (name thread i)))))))))
        (holds (every (lambda (result) (eq result t)) results) "~A" results)
        (dotimes (thread count)
          (dotimes (i colors)
            (let ((color (clim3:find-color (name thread i))))
              (holds (not (null color)) "~D of ~D" i thread)
              (holds (and (= (clim3:red color) (/ i 300))
                          (= (clim3:green color) (/ thread 4)))))))))))

(defproperty threads.new-font-tables-can-be-shared
    ((forget (gen-member 'clim3-fonts::forget-fonts 'clim3-fonts::forget-instances)))
    (:suite :clim3.properties.threads)
  (with-test-fonts ()
    (let ((old-table clim3-fonts::*fonts*))
      (funcall forget)
      (holds (not (eq old-table clim3-fonts::*fonts*))))
    (holds (sb-ext:hash-table-synchronized-p clim3-fonts::*fonts*))
    (holds (sb-ext:hash-table-synchronized-p clim3-fonts::*scaled-fonts*))))

(5am:test (threads.tables-can-be-shared :suite :clim3.properties.threads)
  (dolist (variable '(clim3-fonts::*fonts* clim3-fonts::*scaled-fonts*
                      clim3-fonts::*font-loaders* clim3-fonts::*found-glyphs*
                      clim3-fonts::*letter-extents* clim3-color::*colors*
                      clim3-presentation::*class-names*
                      clim3-presentation::*parameterless-types*))
    (5am:is (sb-ext:hash-table-synchronized-p (symbol-value variable)) "~S" variable)))
