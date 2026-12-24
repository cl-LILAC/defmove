;;;; Game controllers, read straight from Linux. Generix only knows a Game Boy's
;;;; worth of buttons, and this needs no C.
(defpackage :defmove.pad
  (:use :cl)
  (:local-nicknames (:d :defmove.duel))
  (:export :pads :make-pads* :close-pads :poll-pads :pads-mask :pads-pressed :decode :make-pad :pad-mask))
(in-package :defmove.pad)

(defconstant +event+ 24)                ; bytes in one input event
(defstruct pad
  (fd -1 :type fixnum) (swapped nil)    ; Xbox drivers name the left and top buttons the other way round
  (keys 0 :type fixnum) (hat 0 :type fixnum) (stick 0 :type fixnum)
  (low-x -12000 :type fixnum) (high-x 12000 :type fixnum) (low-y -12000 :type fixnum) (high-y 12000 :type fixnum)
  (rest 0 :type fixnum))                 ; how far a hat moves before it counts. A touchpad may pose as one
(defstruct (pads (:constructor %make-pads))
  (list () :type list)
  (watch nil) (due 0 :type (or null fixnum)) ; the kernel's news of /dev/input, and when to look again
  (mask 0 :type fixnum) (pressed 0 :type fixnum) ; PRESSED: 1 for start, 2 for select
  (bytes (make-array (* 32 +event+) :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*))))
(defun pad-mask (p) (logior (pad-keys p) (pad-hat p) (pad-stick p)))

(defun key-bit (p code)
  (case code
    (#x130 d:+special+) (#x131 d:+guard+)
    (#x133 (if (pad-swapped p) d:+light+ d:+heavy+)) (#x134 (if (pad-swapped p) d:+heavy+ d:+light+))
    ((#x136 #x137 #x138 #x139) d:+guard+)
    (#x220 d:+up+) (#x221 d:+down+) (#x222 d:+left+) (#x223 d:+right+) (t 0)))
(defun decode (p type code value)
  "Take in one event. Return 1 or 2 when start or select goes down, otherwise 0."
  (declare (type fixnum type code value))
  (flet ((way (value low high less more) (cond ((< value low) less) ((> value high) more) (t 0))))
    (case type
      (1 (let ((bit (key-bit p code)))
           (setf (pad-keys p) (if (zerop value) (logandc2 (pad-keys p) bit) (logior (pad-keys p) bit))))
       (cond ((/= value 1) 0) ((= code #x13b) 1) ((= code #x13a) 2) (t 0)))
      (3 (case code
           (#x10 (setf (pad-hat p) (logior (logand (pad-hat p) (logior d:+up+ d:+down+)) (way value (- (pad-rest p)) (pad-rest p) d:+left+ d:+right+))))
           (#x11 (setf (pad-hat p) (logior (logand (pad-hat p) (logior d:+left+ d:+right+)) (way value (- (pad-rest p)) (pad-rest p) d:+up+ d:+down+))))
           (0 (setf (pad-stick p) (logior (logand (pad-stick p) (logior d:+up+ d:+down+))
                                          (way value (pad-low-x p) (pad-high-x p) d:+left+ d:+right+))))
           (1 (setf (pad-stick p) (logior (logand (pad-stick p) (logior d:+left+ d:+right+))
                                          (way value (pad-low-y p) (pad-high-y p) d:+up+ d:+down+)))))
       0)
      (t 0))))

;;; Devices
(defun ask (fd number size bytes)
  (sb-sys:with-pinned-objects (bytes)
    (<= 0 (sb-alien:alien-funcall
           (sb-alien:extern-alien "ioctl" (function sb-alien:int sb-alien:int sb-alien:unsigned-long sb-sys:system-area-pointer))
           fd (logior (ash 2 30) (ash size 16) (ash #x45 8) number) (sb-sys:vector-sap bytes)))))
(defun s32 (bytes at) (let ((v (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8) (ash (aref bytes (+ at 2)) 16) (ash (aref bytes (+ at 3)) 24))))
                        (if (logbitp 31 v) (- v #x100000000) v)))
(defun open-pad (path)
  "A pad if PATH is a controller."
  (let ((fd (ignore-errors (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock)))) (kept nil))
    (when fd
      (unwind-protect
           (let ((bits (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
                 (name (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
             (when (and (ask fd #x21 96 bits)
                        (logbitp (mod #x130 8) (aref bits (floor #x130 8)))) ; has a bottom face button
               (ask fd #x06 256 name)
               (let* ((name (string-downcase (map 'string #'code-char (subseq name 0 (position 0 name)))))
                      (p (make-pad :fd fd :swapped (notany (lambda (s) (search s name))
                                                           '("sony" "playstation" "dualsense" "dualshock" "wireless controller" "nintendo" "joy-con")))))
                 (flet ((range (axis)
                          (let ((v (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)))
                            (ask fd (+ #x40 axis) 24 v)
                            (let* ((low (s32 v 4)) (high (s32 v 8)) (middle (floor (+ low high) 2)) (away (max 1 (floor (* 2 (- high low)) 9))))
                              (values (- middle away) (+ middle away) (if (<= (- high low) 2) 0 away))))))
                   (setf (values (pad-low-x p) (pad-high-x p)) (range 0) (values (pad-low-y p) (pad-high-y p)) (range 1)
                         (pad-rest p) (nth-value 2 (range #x10))))
                 (setf kept p))))
        (unless kept (sb-posix:close fd))))
    kept))
(defun drop-pads (pads)
  (dolist (p (pads-list pads)) (ignore-errors (sb-posix:close (pad-fd p))))
  (setf (pads-list pads) () (pads-mask pads) 0))
(defun close-pads (pads)
  (drop-pads pads)
  (when (pads-watch pads) (ignore-errors (sb-posix:close (pads-watch pads))))
  (setf (pads-watch pads) nil (pads-due pads) 0))
(defun watch-devices (pads)
  "Ask to be told when a device comes, goes or changes who may read it."
  (let ((fd (sb-alien:alien-funcall (sb-alien:extern-alien "inotify_init1" (function sb-alien:int sb-alien:int)) #o2004000)))
    (when (>= fd 0)
      (sb-alien:alien-funcall
       (sb-alien:extern-alien "inotify_add_watch" (function sb-alien:int sb-alien:int sb-alien:c-string sb-alien:unsigned-int))
       fd "/dev/input" #x304)           ; attributes, created, deleted
      (setf (pads-watch pads) fd))))
(defun look-for-pads (pads)
  (drop-pads pads)
  (setf (pads-list pads) (loop for path in (directory "/dev/input/event*" :resolve-symlinks nil)
                               for p = (open-pad (namestring path)) when p collect p)))
(declaim (inline take))
(defun take (fd bytes)
  "Read what is waiting, or return NIL."
  (declare (type fixnum fd) (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let ((n (sb-sys:with-pinned-objects (bytes) 
             ;; Called directly, because SB-UNIX:UNIX-READ makes garbage each time.
             (sb-alien:alien-funcall
              (sb-alien:extern-alien "read" (function sb-alien:long sb-alien:int sb-sys:system-area-pointer sb-alien:unsigned-long))
              fd (sb-sys:vector-sap bytes) (length bytes)))))
    (and (plusp n) n)))
(defun make-pads* () (%make-pads))
(defun poll-pads (pads)
  "Bring PADS up to date. It keeps its buffer, so it is cheap to call often."
  (let ((now (get-internal-real-time)) (bytes (pads-bytes pads)))
    (declare (type fixnum now))
    (unless (pads-watch pads) (watch-devices pads))
    ;; Let a new device settle before opening it.
    (when (and (pads-watch pads) (take (pads-watch pads) bytes))
      (setf (pads-due pads) (+ now (floor internal-time-units-per-second 4))))
    (when (and (pads-due pads) (>= now (pads-due pads))) (setf (pads-due pads) nil) (look-for-pads pads))
    (setf (pads-mask pads) 0 (pads-pressed pads) 0)
    (dolist (p (pads-list pads))
      (loop
        (let ((n (take (pad-fd p) bytes)))
          (unless n (return))
          (loop for at from 0 below n by +event+
                do (setf (pads-pressed pads)
                         (logior (pads-pressed pads)
                                 (decode p (logior (aref bytes (+ at 16)) (ash (aref bytes (+ at 17)) 8))
                                         (logior (aref bytes (+ at 18)) (ash (aref bytes (+ at 19)) 8)) (s32 bytes (+ at 20))))))
          (when (< n (length bytes)) (return))))
      (setf (pads-mask pads) (logior (pads-mask pads) (pad-mask p))))
    pads))
