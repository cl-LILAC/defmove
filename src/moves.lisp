;;;; Moves are data and gear is a function from move to move. Times are ticks,
;;;; 120 to the second. Lengths are millimetres. Everything is an integer.
(defpackage :defmove.moves
  (:use :cl)
  (:export :+ticks-per-second+ :ticks
           :move :move-name :move-startup :move-active :move-recovery :move-damage :move-reach
           :move-hitstun :move-blockstun :move-cancels :move-level :move-low :move-high :move-step :move-push
           :move-stop :move-falls :move-safe :move-crouch
           :defmove :find-move :move-length :move-phase :on-hit :on-block
           :gear :make-gear :gear-name :gear-note :gear-title :gear-slot :gear-rarity :gear-traits :gear-moves :gear-from
           :defgear :find-gear :add-gear :alter :equip :*command* :all-gear))
(in-package :defmove.moves)

(defconstant +ticks-per-second+ 120)
(defun ticks (milliseconds)
  "The nearest whole number of ticks."
  (values (round (* milliseconds +ticks-per-second+) 1000)))

(defstruct (move (:constructor %make-move))
  (name nil :type symbol :read-only t)
  (startup 1 :type fixnum :read-only t)
  (active 1 :type fixnum :read-only t)
  (recovery 0 :type fixnum :read-only t)
  (damage 0 :type fixnum :read-only t)
  (reach 0 :type fixnum :read-only t)
  (hitstun 0 :type fixnum :read-only t)
  (blockstun 0 :type fixnum :read-only t)
  (cancels () :type list :read-only t)  ; what may interrupt this one: moves, commands or :SPECIALS
  (level :mid :type (member :mid :low :overhead :throw) :read-only t)
  (low 700 :type fixnum :read-only t)   ; the height of the blow, from and to
  (high 1500 :type fixnum :read-only t)
  (step 0 :type fixnum :read-only t)    ; ground covered by the end of the active ticks
  (push 250 :type fixnum :read-only t)
  (stop 10 :type fixnum :read-only t)   ; how long both fighters freeze on contact
  (falls nil :type boolean :read-only t)
  (safe 0 :type fixnum :read-only t)    ; ticks at the start when nothing can hit you
  (crouch nil :type boolean :read-only t))

(defun make-move (&rest fields)
  (let ((move (apply #'%make-move fields)))
    (flet ((need (least &rest readers)
             (dolist (reader readers)
               (unless (>= (funcall reader move) least)
                 (error "~a of ~a must be at least ~d." reader (move-name move) least)))))
      (need 1 'move-startup 'move-active)
      (need 0 'move-recovery 'move-damage 'move-reach 'move-hitstun 'move-blockstun 'move-push 'move-stop 'move-safe))
    (unless (< (move-low move) (move-high move)) (error "~a has no height." (move-name move)))
    move))

(defvar *moves* (make-hash-table))
(defun find-move (name) (or (gethash name *moves*) (error "There is no move called ~a." name)))
(defmacro defmove (name &rest fields &key cancels &allow-other-keys)
  "Define a move, or replace it. CANCELS is a list of names and is not evaluated."
  (let ((rest (copy-list fields)))
    (remf rest :cancels)
    `(progn (setf (gethash ',name *moves*) (make-move :name ',name :cancels ',cancels ,@rest)) ',name)))

(defun move-length (move) (+ (move-startup move) (move-active move) (move-recovery move)))
(defun move-phase (move tick)
  "What MOVE is doing on TICK, counting from 0. NIL once it is over."
  (let* ((active (move-startup move)) (recovery (+ active (move-active move))))
    (cond ((< tick 0) nil) ((< tick active) :startup) ((< tick recovery) :active)
          ((< tick (move-length move)) :recovery))))

;; Who can act first, and by how many ticks, when the first active tick connects.
(defun advantage (move stun) (- stun (+ (1- (move-active move)) (move-recovery move))))
(defun on-hit (move) (advantage move (move-hitstun move)))
(defun on-block (move) (advantage move (move-blockstun move)))

;;; Gear
(defun %alter (move changes)
  (let ((fields (list :name (move-name move) :startup (move-startup move) :active (move-active move)
                      :recovery (move-recovery move) :damage (move-damage move) :reach (move-reach move)
                      :hitstun (move-hitstun move) :blockstun (move-blockstun move) :cancels (move-cancels move)
                      :level (move-level move) :low (move-low move) :high (move-high move) :step (move-step move)
                      :push (move-push move) :stop (move-stop move) :falls (move-falls move) :safe (move-safe move)
                      :crouch (move-crouch move))))
    (loop for (field change) on changes by #'cddr
          do (setf (getf fields field) (funcall change (getf fields field))))
    ;; Stacked gear can make a move quick, but never instant.
    (loop for (field least) in '((:startup 1) (:active 1) (:recovery 0) (:damage 0) (:reach 0) (:hitstun 0) (:blockstun 0)
                               (:push 0) (:stop 0) (:safe 0))
          do (setf (getf fields field) (max least (getf fields field))))
    (apply #'make-move fields)))
(defmacro alter (move &rest changes)
  "A copy of MOVE. In (alter move :recovery (- 4)) the old recovery becomes the first argument of -."
  (let ((old (gensym "OLD")))
    `(%alter ,move (list ,@(loop for (field (operator . arguments)) on changes by #'cddr
                                 append `(,field (lambda (,old) (,operator ,old ,@arguments))))))))

;; MOVES replaces commands, TRAITS changes the wearer and CHANGE changes each move.
(defstruct gear
  (name nil :type symbol) (note "" :type string) (change #'identity :type function)
  (title "" :type string) (slot :charm :type symbol) (rarity :common :type symbol)
  (traits () :type list) (moves () :type list)
  (from () :type list))                 ; who tends to leave it behind
(defvar *command* nil "The command whose move is being changed.")
(defvar *gear* (make-hash-table))
(defun add-gear (gear) (setf (gethash (gear-name gear) *gear*) gear) (gear-name gear))
(defun all-gear ()
  "Everything there is to wear, always in the same order."
  (sort (loop for g being the hash-values of *gear* collect g) #'string< :key #'gear-name))
(defun find-gear (name) (or (gethash name *gear*) (error "There is no gear called ~a." name)))
(defmacro defgear (name (move) note &body body)
  "Define gear. BODY sees one MOVE and returns the move to use in its place."
  `(progn (setf (gethash ',name *gear*) (make-gear :name ',name :note ,note :change (lambda (,move) ,@body))) ',name))
(defun equip (move &rest gear)
  "MOVE as changed by each named piece of GEAR in turn."
  (dolist (name gear move) (setf move (funcall (gear-change (find-gear name)) move))))
