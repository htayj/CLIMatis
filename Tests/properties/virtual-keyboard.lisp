(cl:in-package #:clim3-properties)

;;; A keyboard with any keymap, for the headless compositor. It is a Wayland
;;; client that speaks the protocol virtual-keyboard-unstable-v1 itself, because
;;; SDL looks at the keys of wtype in another way than at those of a real keyboard.

(defstruct virtual-keyboard
  socket stream (last-identity 1) keyboard)

(defun wayland-words (argument)
  "The 32-bit words of an integer or of a string of ASCII characters."
  (if (integerp argument)
      (list argument)
      (let ((codes (append (map 'list #'char-code argument) '(0))))
        (cons (length codes)
              (loop for (a b c d) on codes by #'cddddr
                    collect (logior a (ash (or b 0) 8) (ash (or c 0) 16)
                                    (ash (or d 0) 24)))))))

(defun send-with-descriptor (socket words descriptor)
  "Send WORDS, and the file DESCRIPTOR as ancillary data unless it is NIL."
  (cffi:with-foreign-objects ((data :uint32 (length words)) (vector :uint64 2)
                              (control :uint64 3) (header :uint64 7))
    (loop for word in words
          for index from 0
          do (setf (cffi:mem-aref data :uint32 index) word))
    (setf (cffi:mem-aref vector :pointer 0) data
          (cffi:mem-aref vector :uint64 1) (* 4 (length words)))
    (dotimes (index 7)
      (setf (cffi:mem-aref header :uint64 index) 0))
    (setf (cffi:mem-aref header :pointer 2) vector
          (cffi:mem-aref header :uint64 3) 1)
    (when descriptor
      ;; The length without the padding, SOL_SOCKET, and SCM_RIGHTS.
      (setf (cffi:mem-aref control :uint64 0) 20
            (cffi:mem-ref control :int 8) 1
            (cffi:mem-ref control :int 12) 1
            (cffi:mem-ref control :int 16) descriptor
            (cffi:mem-aref header :pointer 4) control
            (cffi:mem-aref header :uint64 5) 24))
    (let ((sent (cffi:foreign-funcall
                 "sendmsg" :int (sb-bsd-sockets:socket-file-descriptor socket)
                           :pointer header :int 0 :int64)))
      (assert (= sent (* 4 (length words)))))))

(defun send-to-compositor (keyboard object opcode arguments &optional descriptor)
  (let ((words (mapcan #'wayland-words arguments)))
    (send-with-descriptor (virtual-keyboard-socket keyboard)
                          (list* object
                                 (logior (ash (* 4 (+ 2 (length words))) 16) opcode)
                                 words)
                          descriptor)))

(defun read-wayland-event (keyboard)
  "The object, the opcode, and the words of the arguments of the next event."
  (flet ((read-words (count)
           (let ((octets (make-array (* 4 count) :element-type '(unsigned-byte 8))))
             (assert (= (length octets)
                        (read-sequence octets (virtual-keyboard-stream keyboard))))
             (loop for index below (length octets) by 4
                   collect (loop for offset below 4
                                 sum (ash (aref octets (+ index offset))
                                          (* 8 offset)))))))
    (destructuring-bind (object size-and-opcode) (read-words 2)
      (values object (ldb (byte 16 0) size-and-opcode)
              (read-words (- (ash size-and-opcode -18) 2))))))

(defun words-string (words)
  "The string whose length and characters WORDS begins with."
  (let ((string (make-string (1- (first words)))))
    (dotimes (index (length string) string)
      (setf (char string index)
            (code-char (ldb (byte 8 (* 8 (mod index 4)))
                            (nth (1+ (floor index 4)) words)))))))

(defun compositor-globals (keyboard registry)
  "An association list of the interfaces of the compositor and their numbers."
  (let ((done (incf (virtual-keyboard-last-identity keyboard)))
        (globals '()))
    (send-to-compositor keyboard 1 1 (list registry))
    (send-to-compositor keyboard 1 0 (list done))
    (loop (multiple-value-bind (object opcode words) (read-wayland-event keyboard)
            (cond ((= object done)
                   (return globals))
                  ((and (= object registry) (zerop opcode))
                   (push (cons (words-string (rest words)) (first words)) globals)))))))

(defun open-virtual-keyboard (symbols)
  "Add a keyboard whose keymap is the one for US English with SYMBOLS added."
  (let* ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (keyboard (make-virtual-keyboard :socket socket)))
    (sb-bsd-sockets:socket-connect
     socket (format nil "~A/~A" (uiop:getenv "XDG_RUNTIME_DIR")
                    (uiop:getenv "WAYLAND_DISPLAY")))
    (setf (virtual-keyboard-stream keyboard)
          (sb-bsd-sockets:socket-make-stream socket :input t :buffering :full
                                                    :element-type '(unsigned-byte 8)))
    (flet ((identity-number () (incf (virtual-keyboard-last-identity keyboard))))
      (let* ((registry (identity-number))
             (globals (compositor-globals keyboard registry)))
        (flet ((bind (interface)
                 (let ((object (identity-number)))
                   (send-to-compositor
                    keyboard registry 0
                    (list (cdr (assoc interface globals :test #'string=))
                          interface 1 object))
                   object)))
          (let ((seat (bind "wl_seat"))
                (manager (bind "zwp_virtual_keyboard_manager_v1")))
            (setf (virtual-keyboard-keyboard keyboard) (identity-number))
            (send-to-compositor keyboard manager 0
                                (list seat (virtual-keyboard-keyboard keyboard)))))))
    (uiop:with-temporary-file (:stream stream :pathname pathname)
      (format stream "xkb_keymap {
  xkb_keycodes { include \"evdev+aliases(qwerty)\" };
  xkb_types { include \"complete\" };
  xkb_compat { include \"complete\" };
  xkb_symbols { include \"pc+us+inet(evdev)\" ~A };
};~%~C" symbols (code-char 0))
      (finish-output stream)
      (let ((descriptor (sb-posix:open (namestring pathname) sb-posix:o-rdonly)))
        (unwind-protect
             (send-to-compositor keyboard (virtual-keyboard-keyboard keyboard) 0
                                 (list 1 (file-length stream)) descriptor)
          (sb-posix:close descriptor))))
    keyboard))

(defun close-virtual-keyboard (keyboard)
  (close (virtual-keyboard-stream keyboard))
  (sb-bsd-sockets:socket-close (virtual-keyboard-socket keyboard)))

(defun milliseconds ()
  "The time. SDL compares the ones of a press and a release, and repeats the key."
  (floor (get-internal-real-time) (/ internal-time-units-per-second 1000)))

(defun send-virtual-modifiers (keyboard down &optional (locked 0))
  (send-to-compositor keyboard (virtual-keyboard-keyboard keyboard) 2
                      (list down 0 locked 0)))

(defun send-virtual-key (keyboard code down-p &optional modifiers)
  "Press or release the key CODE of evdev. MODIFIERS is the mask that is down then."
  (send-to-compositor keyboard (virtual-keyboard-keyboard keyboard) 1
                      (list (ldb (byte 32 0) (milliseconds)) code (if down-p 1 0)))
  (when modifiers
    (send-virtual-modifiers keyboard modifiers)))

(defmacro with-virtual-keyboard ((keyboard symbols) &body body)
  `(let ((,keyboard (open-virtual-keyboard ,symbols)))
     (unwind-protect (progn ,@body)
       (close-virtual-keyboard ,keyboard))))
