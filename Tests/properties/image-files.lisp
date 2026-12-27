(cl:in-package #:clim3-properties)

;;; The files are vectors of octets, made here or by the encoders of the
;;; libraries.

(defun image-octets (&rest pieces)
  "Concatenate strings, octets and sequences of octets."
  (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
         (loop for piece in pieces
               collect (etypecase piece
                         (string (map 'vector #'char-code piece))
                         (integer (list piece))
                         (sequence piece)))))

(defun big-endian-octets (value count)
  (loop for i from (1- count) downto 0 collect (ldb (byte 8 (* 8 i)) value)))

(defun read-image-octets (octets)
  (flexi-streams:with-input-from-sequence (stream octets)
    (clim3:read-image stream)))

(defun reading-problem (octets)
  "NIL if OCTETS can be read, else the condition."
  (nth-value 1 (ignore-errors (read-image-octets octets))))

;;; Encoders

(defun png-chunk (type &rest data)
  (let ((data (apply #'image-octets type data))
        (checksum (make-instance 'salza2:crc32-checksum)))
    (salza2:update checksum data 0 (length data))
    (image-octets (big-endian-octets (- (length data) 4) 4) data
                  (big-endian-octets (salza2:result checksum) 4))))

(defun png-octets (width height depth color-type rows &rest chunks)
  "ROWS is a list of lists of samples."
  (png-file width height depth color-type 0
            (filtered-rows (loop for row in rows collect (packed-row row depth))
                           (ceiling (* depth (/ (length (first rows)) width)) 8))
            chunks))

(defun packed-row (samples depth)
  "The octets of a row of samples, the first of which has the highest bits."
  (let ((count (ceiling (* depth (length samples)) 8))
        (bits 0))
    (dolist (sample samples)
      (setf bits (logior (ash bits depth) sample)))
    (big-endian-octets (ash bits (- (* 8 count) (* depth (length samples)))) count)))

(defun filtered-rows (rows pixel-size)
  "Apply a random filter to each row, and put its number in front."
  (loop for row in rows
        for above = (make-list (length row) :initial-element 0) then previous
        for previous = row
        for filter = (random 5)
        collect filter
        collect (loop for x in row
                      for i from 0
                      for up in above
                      for left = (if (< i pixel-size) 0 (nth (- i pixel-size) row))
                      for corner = (if (< i pixel-size) 0 (nth (- i pixel-size) above))
                      collect (mod (- x (ecase filter
                                          (0 0) (1 left) (2 up) (3 (floor (+ left up) 2))
                                          (4 (paeth left up corner))))
                                   256))))

(defun paeth (left up corner)
  (let ((estimate (- (+ left up) corner)))
    (first (stable-sort (list left up corner) #'<
                        :key (lambda (value) (abs (- estimate value)))))))

(defun png-file (width height depth color-type interlace pieces chunks)
  (let ((data (apply #'image-octets pieces)))
    (image-octets #(137 80 78 71 13 10 26 10)
                  (png-chunk "IHDR" (big-endian-octets width 4)
                             (big-endian-octets height 4) depth color-type 0 0 interlace)
                  (apply #'image-octets chunks)
                  (png-chunk "tEXt" "Title" 0 "a test")
                  (png-chunk "IDAT" (salza2:compress-data data 'salza2:zlib-compressor))
                  (png-chunk "IEND"))))

(defparameter *png-kinds*
  '((0 1) (0 2) (0 4) (0 8) (0 16) (2 8) (2 16) (3 1) (3 2) (3 4) (3 8)
    (4 8) (4 16) (6 8) (6 16)))

(defun random-samples (width height channels depth)
  (loop repeat height
        collect (loop repeat (* width channels) collect (random (expt 2 depth)))))

(defun eight-bits (sample depth)
  (round (* 255 sample) (1- (expt 2 depth))))

(5am:def-test image-files.replacing-a-reader (:suite :clim3.properties.image-files)
  (let ((clim3-image-files::*readers* nil))
    (clim3-ext:register-image-reader (copy-seq "Demo") (constantly t) #'identity)
    (clim3-ext:register-image-reader (copy-seq "Demo") (constantly nil) #'identity)
    (5am:is (= 1 (length clim3-image-files::*readers*)))
    (5am:signals error (clim3-image-files::decode-octets (make-array 0)))))

(defproperty image-files.reads-every-kind-of-png
    ((kind (apply #'gen-member *png-kinds*))
     (width (gen-integer-in 1 20)) (height (gen-integer-in 1 6))
     (transparent (gen-boolean)))
    (:suite :clim3.properties.image-files)
  (destructuring-bind (color-type depth) kind
    (let* ((channels (ecase color-type ((0 3) 1) (2 3) (4 2) (6 4)))
           (rows (random-samples width height channels depth))
           (key (when (and transparent (member color-type '(0 2)))
                  (subseq (first rows) 0 channels)))
           (palette (loop repeat (expt 2 depth)
                          collect (list (random 256) (random 256) (random 256))))
           (opacities (loop repeat (if transparent (random (length palette)) 0)
                            collect (random 256)))
           (pixels (read-image-octets
                    (apply #'png-octets width height depth color-type rows
                           (append
                            (when (= color-type 3)
                              (list (apply #'png-chunk "PLTE" palette)
                                    (png-chunk "tRNS" opacities)))
                            (when key
                              (list (apply #'png-chunk "tRNS"
                                           (loop for sample in key
                                                 collect (big-endian-octets sample 2))))))))))
      (holds (equal (array-dimensions pixels) (list height width)))
      (loop for row in rows
            for v from 0
            do (dotimes (h width)
                 (let ((samples (subseq row (* h channels) (* (1+ h) channels))))
                   (flet ((pixel (red green blue alpha)
                            (logior (ash alpha 24) (ash red 16) (ash green 8) blue))
                          (sample (i) (eight-bits (nth i samples) depth)))
                     (holds (= (aref pixels v h)
                               (let ((alpha (if (and key (equal key samples)) 0 255)))
                                 (ecase color-type
                                   (0 (pixel (sample 0) (sample 0) (sample 0) alpha))
                                   (2 (pixel (sample 0) (sample 1) (sample 2) alpha))
                                   (3 (multiple-value-call #'pixel
                                        (values-list (nth (first samples) palette))
                                        (or (nth (first samples) opacities) 255)))
                                   (4 (pixel (sample 0) (sample 0) (sample 0)
                                             (sample 1)))
                                   (6 (pixel (sample 0) (sample 1) (sample 2)
                                             (sample 3))))))))))))))

;;; The numbers of the passes, as in the figure of the specification of PNG.
(defparameter *interlacing*
  #2A((1 6 4 6 2 6 4 6)
      (7 7 7 7 7 7 7 7)
      (5 6 5 6 5 6 5 6)
      (7 7 7 7 7 7 7 7)
      (3 6 4 6 3 6 4 6)
      (7 7 7 7 7 7 7 7)
      (5 6 5 6 5 6 5 6)
      (7 7 7 7 7 7 7 7)))

(defproperty image-files.reads-interlaced-png
    ((width (gen-integer-in 1 20)) (height (gen-integer-in 1 20))
     (depth (gen-member 1 2 4 8 16)))
    (:suite :clim3.properties.image-files)
  (let* ((rows (random-samples width height 1 depth))
         (pieces
           (loop for pass from 1 to 7
                 append (filtered-rows
                         (loop for row in rows
                               for v from 0
                               for samples = (loop for sample in row
                                                   for h from 0
                                                   when (= pass (aref *interlacing*
                                                                      (mod v 8) (mod h 8)))
                                                     collect sample)
                               when samples collect (packed-row samples depth))
                         (ceiling depth 8))))
         (pixels (read-image-octets
                  (png-file width height depth 0 1 pieces '()))))
    (loop for row in rows
          for v from 0
          do (loop for sample in row
                   for h from 0
                   do (holds (= (aref pixels v h)
                                (logior #xff000000
                                        (* #x010101 (eight-bits sample depth)))))))))

(5am:def-test image-files.a-zlib-trailer-is-required (:suite :clim3.properties.image-files)
  (let ((stream (coerce #(120 156 99 0 0 0 1 0 1) 'clim3-image-files::octets)))
    (5am:is (equalp #(0) (clim3-image-files::inflate stream 1)))
    (5am:signals error (clim3-image-files::inflate (subseq stream 0 5) 1))
    (incf (aref stream 8))
    (5am:signals error (clim3-image-files::inflate stream 1)))
  (let ((data (make-array 65537 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref data 65536) 1)
    (5am:is (equalp data (clim3-image-files::inflate (clim3-pdf::compress data)
                                                    (length data))))))

(defproperty image-files.inflates-what-was-compressed
    ((size (gen-integer-in 0 3000)) (variety (gen-integer-in 1 256))
     (kind (gen-member :stored :fixed :dynamic)))
    (:suite :clim3.properties.image-files)
  "The compressor of the library only makes blocks with fixed codes."
  (let* ((data (random-indices size variety))
         (stored (image-octets #x78 1
                               (apply #'image-octets
                                      (loop for start from 0 to size by 700
                                            for end = (min size (+ start 700))
                                            for count = (- end start)
                                            collect (if (> (+ start 700) size) 1 0)
                                            collect (reverse (big-endian-octets count 2))
                                            collect (reverse (big-endian-octets
                                                              (logxor #xffff count) 2))
                                            collect (subseq data start end))))))
    (let ((checksum (make-instance 'salza2:adler32-checksum)))
      (salza2:update checksum data 0 size)
      (let* ((trailer (big-endian-octets (salza2:result checksum) 4))
             (stream (ecase kind
                       (:stored (image-octets stored trailer))
                       (:fixed (image-octets (clim3-pdf::compress data)))
                       (:dynamic (image-octets (dynamic-block data) trailer)))))
        (holds (equalp data (clim3-image-files::inflate stream size)))))))

(defun dynamic-block (data)
  "Compress DATA with codes of 9 bits for all literals but the first ones, which
have 8 bits, and with 7 bits for the end."
  ;; The lengths of the codes are 8 for 0-126, 9 for 127-255 and 7 for 256.
  ;; 127/256 + 129/512 + 1/128 is less than 1.
  (let ((bits '()))
    (labels ((put (value count)
               (dotimes (i count) (push (ldb (byte 1 i) value) bits)))
             (put-code (code count)
               (loop for i from (1- count) downto 0
                     do (push (ldb (byte 1 i) code) bits))))
      (put 1 1) (put 2 2)
      (put 0 5) (put 0 5)
      ;; The lengths 0, 7, 8 and 9 have codes of 2 bits, in this order.
      (put 9 4)
      (dolist (symbol (subseq clim3-image-files::*code-length-order* 0 13))
        (put (if (member symbol '(0 7 8 9)) 2 0) 3))
      (loop repeat 127 do (put-code 2 2))
      (loop repeat 129 do (put-code 3 2))
      (put-code 1 2)
      (put-code 0 2)
      ;; The first code of 7 bits is 0, that of 8 bits 2, that of 9 bits 258.
      (loop for octet across data
            do (if (< octet 127)
                   (put-code (+ 2 octet) 8)
                   (put-code (+ 258 (- octet 127)) 9)))
      (put-code 0 7)
      (loop until (zerop (mod (length bits) 8)) do (push 0 bits)))
    (let ((bits (nreverse bits)))
      (image-octets #x78 1
                    (loop while bits
                          collect (loop for i from 0 below 8
                                        sum (ash (pop bits) i)))))))

(defun written-image (pixels)
  (flexi-streams:with-output-to-sequence (stream)
    (clim3:write-image pixels stream)))

(defproperty image-files.written-images-can-be-read
    ((width (gen-integer-in 0 20)) (height (gen-integer-in 0 20)))
    (:suite :clim3.properties.image-files)
  (let ((pixels (random-image width height)))
    (if (zerop (* width height))
        (holds (typep (nth-value 1 (ignore-errors (written-image pixels))) 'error))
        (progn
          (holds (equalp pixels (read-image-octets (written-image pixels))))
          (uiop:with-temporary-file (:pathname pathname :type "png")
            (clim3:write-image (argb-inks pixels) pathname)
            (holds (equalp pixels (clim3:read-image pathname))))))))

(defun jpeg-octets (width height channels samples &optional (sampling 1))
  "SAMPLES is a vector with the blue sample first."
  (flexi-streams:with-output-to-sequence (stream)
    (jpeg::encode-image-stream stream samples channels height width
                               :sampling (if (= channels 3) `((,sampling ,sampling) (1 1) (1 1)) '((1 1)))
                               :q-tabs (if (= channels 3)
                                           (vector jpeg::+q-luminance-hi+
                                                   jpeg::+q-chrominance-hi+)
                                           (vector jpeg::+q-luminance-hi+)))))

(defun smooth-samples (width height channels)
  (let ((samples (make-array (* width height channels)
                             :element-type '(unsigned-byte 8))))
    (dotimes (row height samples)
      (dotimes (column width)
        (dotimes (channel channels)
          (setf (aref samples (+ channel (* channels (+ column (* row width)))))
                (min 255 (+ 20 (* 60 channel) (* 2 row) column))))))))

(defproperty image-files.reads-jpeg
    ((width (gen-integer-in 1 40)) (height (gen-integer-in 1 40))
     (channels (gen-member 1 3)) (sampling (gen-member 1 2)))
    (:suite :clim3.properties.image-files)
  (let* ((samples (smooth-samples width height channels))
         (pixels (read-image-octets
                  (jpeg-octets width height channels samples sampling))))
    (holds (equal (array-dimensions pixels) (list height width)))
    (dotimes (i (* width height))
      (let ((pixel (row-major-aref pixels i)))
        (holds (= 255 (ldb (byte 8 24) pixel)))
        (holds (close-pixels-p
                pixel
                (if (= channels 1)
                    (* #x010101 (aref samples i))
                    (logior (aref samples (* 3 i))
                            (ash (aref samples (+ 1 (* 3 i))) 8)
                            (ash (aref samples (+ 2 (* 3 i))) 16)))
                12))))))

(defun unchecked-izigzag8 (inbuf zzbuf)
  "What the function of the library is when it is compiled without checks."
  (declare (optimize (safety 0) (speed 3) (debug 0))
           (sb-ext:muffle-conditions sb-ext:compiler-note)
           (type (simple-array (unsigned-byte 8) (*)) inbuf)
           (type (simple-array (simple-array (unsigned-byte 8) (*)) (*)) zzbuf))
  (dotimes (i 64 zzbuf)
    (setf (aref (aref zzbuf (ash i -3)) (logand i 7)) (aref inbuf i))))

(defproperty image-files.an-unchecked-jpeg-decoder-is-not-used
    ((width (gen-integer-in 1 20)) (height (gen-integer-in 1 20))
     (channels (gen-member 1 3))
     (kind (gen-member :unchecked :other-error :missing)))
    (:suite :clim3.properties.image-files)
  (let ((octets (jpeg-octets width height channels
                             (smooth-samples width height channels)))
        (original #'jpeg::izigzag8)
        (decoder #'jpeg:decode-stream)
        (called-p nil))
    (holds (arrayp (read-image-octets octets)))
    (unwind-protect
         (progn
           (setf (fdefinition 'jpeg:decode-stream)
                 (lambda (&rest arguments)
                   (setf called-p t)
                   (apply decoder arguments)))
           (ecase kind
             (:unchecked
              (setf (fdefinition 'jpeg::izigzag8) #'unchecked-izigzag8))
             (:other-error
              (setf (fdefinition 'jpeg::izigzag8)
                    (lambda (inbuf zzbuf)
                      (declare (ignore inbuf zzbuf))
                      (error "This function is not the expected one."))))
             (:missing (fmakunbound 'jpeg::izigzag8)))
           (let ((condition (nth-value 1 (ignore-errors (read-image-octets octets)))))
             (holds (typep condition 'clim3:image-file-error))
             (holds (search "compiled without checks" (princ-to-string condition)))
             (holds (not called-p))))
      (setf (fdefinition 'jpeg::izigzag8) original
            (fdefinition 'jpeg:decode-stream) decoder))))

(defun gif-octets (width height left top image-width image-height colors indices
                   transparent-index &optional (copies 1))
  (let ((gif (skippy:make-data-stream
              :width width :height height
              :color-table (skippy:make-color-table :initial-contents colors))))
    (loop repeat copies
          do (skippy:add-image
              (skippy:make-image :width image-width :height image-height
                                 :left-position left :top-position top
                                 :image-data indices :delay-time 1
                                 :transparency-index transparent-index)
              gif))
    (flexi-streams:with-output-to-sequence (stream)
      (skippy:write-data-stream gif stream))))

(defun random-indices (count limit)
  (let ((indices (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (i count indices)
      (setf (aref indices i) (random limit)))))

(defproperty image-files.reads-the-first-image-of-a-gif
    ((width (gen-integer-in 1 12)) (height (gen-integer-in 1 12))
     (left (gen-integer-in 0 5)) (top (gen-integer-in 0 5))
     (transparent (gen-boolean)) (copies (gen-integer-in 1 3)))
    (:suite :clim3.properties.image-files)
  (let* ((colors (loop repeat 8 collect (random (expt 2 24))))
         (indices (random-indices (* width height) 8))
         (pixels (read-image-octets
                  (gif-octets (+ left width 2) (+ top height 1) left top width height
                              colors indices (and transparent 3) copies))))
    (holds (equal (array-dimensions pixels) (list (+ top height 1) (+ left width 2))))
    (dotimes (row (array-dimension pixels 0))
      (dotimes (column (array-dimension pixels 1))
        (let* ((v (- row top)) (h (- column left))
               (index (and (< -1 v height) (< -1 h width)
                           (aref indices (+ h (* v width))))))
          (holds (= (aref pixels row column)
                    (if (or (null index) (and transparent (= index 3)))
                        0
                        (logior #xff000000 (nth index colors))))))))))

(defun pnm-octets (kind width height largest rows)
  "ROWS is a list of lists of samples."
  (apply #'image-octets
         (format nil "P~D~%# a comment~%~D ~D~%~@[~D~%~]" kind width height
                 (unless (member kind '(1 4)) largest))
         (loop for row in rows
               collect (ecase kind
                         ((1 2 3) (format nil "~{~D ~}~%" row))
                         (4 (let ((count (ceiling width 8)))
                              (big-endian-octets
                               (ash (reduce (lambda (bits bit) (+ (* 2 bits) bit)) row)
                                    (- (* 8 count) width))
                               count)))
                         ((5 6) (loop for sample in row
                                      append (big-endian-octets
                                              sample (if (> largest 255) 2 1))))))))

(5am:def-test image-files.wide-bitmap (:suite :clim3.properties.image-files)
  (let* ((bytes (concatenate '(simple-array (unsigned-byte 8) (*))
                             (map 'list #'char-code (format nil "P4~%65536 1~%"))
                             (make-array 8192 :initial-element 0)))
         (pixels (clim3-image-files::read-pnm bytes)))
    (5am:is (equal '(1 65536) (array-dimensions pixels)))
    (5am:is (= #xffffffff (aref pixels 0 65535)))))

(defproperty image-files.reads-pnm
    ((kind (gen-integer-in 1 6)) (width (gen-integer-in 1 20))
     (height (gen-integer-in 1 6)) (largest (gen-member 1 7 255 256 65535)))
    (:suite :clim3.properties.image-files)
  (let* ((largest (if (member kind '(1 4)) 1 largest))
         (channels (if (member kind '(3 6)) 3 1))
         (rows (loop repeat height
                     collect (loop repeat (* width channels)
                                   collect (random (1+ largest)))))
         (pixels (read-image-octets (pnm-octets kind width height largest rows))))
    (loop for row in rows
          for v from 0
          do (dotimes (h width)
               (flet ((sample (channel)
                        (let ((value (nth (+ (* channels h) (min channel (1- channels)))
                                          row)))
                          (if (member kind '(1 4))
                              (- 255 (* 255 value))
                              (round (* 255 value) largest)))))
                 (holds (= (aref pixels v h)
                           (logior #xff000000 (ash (sample 0) 16) (ash (sample 1) 8)
                                   (sample 2)))))))))

;;; Damaged files

(defun sample-file (format)
  (ecase format
    (:png (written-image (random-image 12 9)))
    (:palette (png-octets 12 9 4 3 (random-samples 12 9 1 4)
                          (apply #'png-chunk "PLTE"
                                 (loop repeat 16 collect (list (random 256) 1 2)))))
    (:jpeg (jpeg-octets 20 17 3 (smooth-samples 20 17 3)))
    (:gray-jpeg (jpeg-octets 20 17 1 (smooth-samples 20 17 1)))
    (:gif (gif-octets 12 10 1 1 9 8 '(1 2 3 4) (random-indices 72 4) nil))
    (:pnm (let ((kind (1+ (random 6))))
            (pnm-octets kind 9 5 1
                        (random-samples 9 5 (if (member kind '(3 6)) 3 1) 1))))))

(defun gen-file-format ()
  (gen-member :png :palette :jpeg :gray-jpeg :gif :pnm))

(defparameter *bytes-for-damaged-files* (* 100 1024 1024))

(defun check-damaged-file (octets)
  "Reading OCTETS gives a small image or an IMAGE-FILE-ERROR."
  (let ((clim3-ext:*maximum-image-size* 20000)
        (start (sb-ext:get-bytes-consed)))
    (handler-case (let ((pixels (read-image-octets octets)))
                    (classify :accepted)
                    (holds (<= 1 (array-total-size pixels) 20000)))
      (clim3:image-file-error (condition)
        (classify :refused)
        (holds (plusp (length (princ-to-string condition))))
        (holds (not (typep (clim3-ext:cause condition) 'storage-condition)))))
    (holds (< (- (sb-ext:get-bytes-consed) start) *bytes-for-damaged-files*))))

(defproperty image-files.damaged-files-do-no-harm
    ((format (gen-file-format))
     (changes (list (tuple (gen-natural) (gen-integer-in 0 255)) :min-length 1
                                                                 :max-length 6)))
    (:suite :clim3.properties.image-files)
  (let ((octets (image-octets (sample-file format))))
    (loop for (nil value) in changes
          ;; Most of the structure is at the start of a file.
          do (setf (aref octets (random (if (zerop (random 2))
                                            (min 60 (length octets))
                                            (length octets))))
                   value))
    (check-damaged-file octets)))

(defun repair-png (octets)
  "Correct the checksums, so that damage reaches the decoder."
  (let ((position 8))
    (loop while (<= (+ position 12) (length octets))
          do (let* ((length (reduce (lambda (a b) (+ (* 256 a) b))
                                    (subseq octets position (+ position 4))))
                    (end (+ position 8 length)))
               (when (<= (+ end 4) (length octets))
                 (let ((checksum (make-instance 'salza2:crc32-checksum)))
                   (salza2:update checksum octets (+ position 4) (+ 4 length))
                   (replace octets (big-endian-octets (salza2:result checksum) 4)
                            :start1 end)))
               (setf position (+ end 4))))
    octets))

(defproperty image-files.damaged-png-with-good-checksums
    ((format (gen-member :png :palette))
     (changes (list (tuple (gen-natural) (gen-integer-in 0 255)) :min-length 1
                                                                 :max-length 4)))
    (:suite :clim3.properties.image-files)
  (let ((octets (image-octets (sample-file format))))
    (loop for (nil value) in changes
          do (setf (aref octets (+ 16 (random (- (length octets) 16)))) value))
    (check-damaged-file (repair-png octets))))

(defproperty image-files.truncated-files-signal
    ((format (gen-file-format)) (missing (gen-integer-in 1 100)))
    (:suite :clim3.properties.image-files)
  (let* ((octets (sample-file format))
         (end (max 0 (- (length octets)
                        ;; The last octet of a PNM file can be a space, and
                        ;; that of a GIF file is not needed.
                        (+ missing (if (member format '(:pnm :gif)) 3 0))))))
    (holds (typep (reading-problem (subseq octets 0 end)) 'clim3:image-file-error)
           "~D of ~D octets" end (length octets))))

(defproperty image-files.any-octets-can-be-given
    ((prefix (gen-member "" "P4 " "P3 9 9 9 " "GIF89a" #(255 216 255)
                         #(137 80 78 71 13 10 26 10)))
     (count (gen-integer-in 0 200)))
    (:suite :clim3.properties.image-files)
  (check-damaged-file
   (image-octets prefix (loop repeat count collect (random 256)))))

(defun file-of-size (format width height)
  "A file that says that the image has this size, and has hardly any pixels."
  (ecase format
    (:png (png-octets width height 8 0 '((1 2 3))))
    (:pnm (image-octets (format nil "P5 ~D ~D 255 " width height) 1 2 3))
    (:jpeg (let* ((octets (jpeg-octets 1 1 1 (smooth-samples 1 1 1)))
                  (frame (search #(255 192) octets)))
             (replace octets (big-endian-octets height 2) :start1 (+ frame 5))
             (replace octets (big-endian-octets width 2) :start1 (+ frame 7))))
    (:gif (let ((octets (gif-octets 1 1 0 0 1 1 '(1 2) (random-indices 1 2) nil)))
            (flet ((change (position)
                     (replace octets (reverse (big-endian-octets width 2))
                              :start1 position)
                     (replace octets (reverse (big-endian-octets height 2))
                              :start1 (+ position 2))))
              (if (zerop (random 2))
                  (change 6)
                  (change (+ 5 (search #(44 0 0 0 0 1 0) octets)))))))))

(defproperty image-files.large-images-are-refused
    ((format (gen-member :png :pnm :jpeg :gif))
     (width (gen-integer-in 142 65535)) (height (gen-integer-in 142 65535)))
    (:suite :clim3.properties.image-files)
  (let* ((clim3-ext:*maximum-image-size* 20000)
         (octets (file-of-size format width height))
         (start (sb-ext:get-bytes-consed))
         (problem (reading-problem octets)))
    (holds (typep problem 'clim3:image-file-error))
    (holds (search "limit" (princ-to-string problem)))
;; The first call of the generic functions allocates a few megabytes.
    (holds (< (- (sb-ext:get-bytes-consed) start) 20000000))))

(defproperty image-files.errors-tell-what-is-wrong ((type (gen-member "jpg" "gif" nil)))
    (:suite :clim3.properties.image-files)
  (let ((pathname (make-pathname :name "no-such-image" :type type
                                 :defaults (uiop:temporary-directory))))
    (holds (typep (nth-value 1 (ignore-errors (clim3:read-image pathname)))
                  'file-error))
    (holds (typep (nth-value 1 (ignore-errors
                                (clim3:write-image (random-image 1 1) pathname)))
                  'error))
    (holds (not (probe-file pathname)))))
