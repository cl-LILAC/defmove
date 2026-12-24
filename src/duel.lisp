;;;; The rules of a fight. One call to STEP is one tick. Both fighters are driven
;;;; by the same eight buttons, so the machine can do nothing that you cannot.
;;;; Positions are millimetres on one line. Right is positive, and is onwards.
(defpackage :defmove.duel
  (:use :cl :defmove.moves)
  (:export :+left+ :+right+ :+up+ :+down+ :+light+ :+heavy+ :+special+ :+guard+
           :style :make-style :style-name :style-title :style-moves :style-brain :defstyle :find-style
           :fighter :fighter-style :fighter-x :fighter-y :fighter-facing :fighter-state :fighter-clock :fighter-move
           :fighter-move-clock :fighter-landed :fighter-health :fighter-serial :fighter-combo :fighter-bonus :fighter-mask
           :fighter-stun :fighter-full :fighter-guard
           :duel :make-duel* :duel-player :duel-rival :duel-wall :duel-gate :duel-stop :duel-tick :duel-wins :duel-over
           :duel-foes :duel-spoils :duel-waiting :duel-limit :duel-room :duel-place :duel-met :duel-offers :duel-pick :duel-won :duel-turn :duel-crowd
           :fighter-mind :fighter-rank :fighter-worn :fighter-bleed :fighter-angry :style-tall :style-poise :style-rank :style-health
           :send-in :outfit :wear :trait :heal :living-p :+limits+ :duel-exchange :duel-edge :duel-by :duel-since :step-duel :roll :digest :gap :opening-p
           :crouching-p :guarding-p :height-of :attacking-p :free-p :untouchable-p
           :+notes+ :note-kind :note-tick :note-x :note-y :+view+ :+buffer+ :+parry+ :+half+))
(in-package :defmove.duel)

(macrolet ((buttons (&rest names) `(progn ,@(loop for name in names for bit from 0 collect `(defconstant ,name ,(ash 1 bit))))))
  (buttons +left+ +right+ +up+ +down+ +light+ +heavy+ +special+ +guard+))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +buffer+ 12)             ; 100 ms: an early press still counts
  (defconstant +parry+ 16)              ; 133 ms: guard this soon before a blow to parry it
  (defconstant +parry-rest+ 36)         ; and leave this long between tries
  (defconstant +double-tap+ 28)
  (defconstant +never+ 9999)
  (defconstant +half+ 250)              ; half the width of a body
  (defconstant +view+ 8000)             ; how much of the road is on screen
  (defconstant +retreat+ 3000)          ; how far back you may go before the way is shut
  (defconstant +notes+ 32))

;;; Styles
(defstruct style
  (name nil :type symbol) (title "" :type string) (health 1000 :type fixnum)
  (walk 25 :type fixnum) (back 20 :type fixnum) (tall 1800 :type fixnum)
  (poise 0 :type fixnum)                ; blows weaker than this do not interrupt it
  (rank :guardian :type symbol)         ; :FODDER comes in crowds
  (moves () :type list)                 ; what each command does: :LIGHT, :LOW-HEAVY and so on
  (brain nil))
(defvar *styles* (make-hash-table))
(defun find-style (name) (or (gethash name *styles*) (error "There is no style called ~a." name)))
(defmacro defstyle (name &rest fields &key moves &allow-other-keys)
  "Define a way of fighting. MOVES pairs commands with the names of moves."
  (let ((rest (copy-list fields)))
    (remf rest :moves)
    `(progn (setf (gethash ',name *styles*) (make-style :name ',name :moves ',moves ,@rest)) ',name)))

;;; Traits are what gear does to its wearer, as whole numbers that add up.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *traits*
    '(:vigour                           ; more health
      :walk                             ; walk faster, in 100
      :dash                             ; dash further, in mm a tick
      :parry                            ; a longer parry, in ticks
      :shell                            ; take less, in 100
      :steady                           ; your attacks shrug off blows weaker than this
      :thorns                           ; hurts whoever you guard against
      :second                           ; get up again after a last blow, once each
      :thirst                           ; health for each one you fell
      :leech                            ; health for damage done, in 100
      :mercy                            ; health for a parry
      :mend                             ; health after each room
      ;; More damage, in 100
      :wrath                            ; for two seconds after a parry
      :grudge                           ; when nearly dead
      :opener                           ; to anyone unhurt
      :finisher                         ; to anyone nearly dead
      :ambush                           ; to anyone starting an attack
      :rush                             ; out of a dash
      :crowd                            ; for each foe beyond the first
      :chain                            ; later hits of a combo keep more of their strength
      :bleed                            ; damage that follows, slowly
      :burst                            ; hurts those near whoever you fell
      :domino                           ; bodies you fling knock others down
      :luck))                           ; more to choose from
  (defun trait-number (name) (or (position name *traits*) (error "There is no trait called ~a." name))))
(deftype traits () `(simple-array fixnum (,(length *traits*))))
(defun make-traits () (make-array (length *traits*) :element-type 'fixnum :initial-element 0))

(defstruct (fighter (:constructor %make-fighter))
  (style nil :type style)
  (worn () :type list)                  ; names of gear
  (traits (make-traits) :type traits)
  (rank :guardian :type symbol) (mind nil)
  (holder nil)                          ; who has hold of this one
  (struck -1 :type fixnum)              ; the last attack of yours that met this one
  (bleed 0 :type fixnum) (angry 0 :type fixnum) (rushed nil :type boolean) (saved 0 :type fixnum) (flung nil :type boolean)
  (kit () :type list)                   ; commands and the moves they give, after gear
  (x 0 :type fixnum) (y 0 :type fixnum) (vx 0 :type fixnum) (vy 0 :type fixnum)
  (facing 1 :type (integer -1 1))
  (state :free :type symbol) (clock 0 :type fixnum) (stun 0 :type fixnum)
  (move nil :type (or null move)) (move-clock 0 :type fixnum)
  (landed nil :type symbol)             ; how the present move met its target
  (bonus nil :type boolean)             ; earned with a quarter-circle
  (serial 0 :type fixnum)               ; counts attacks begun
  (slide 0 :type fixnum) (combo 0 :type fixnum) (daze 0 :type fixnum)
  (health 1000 :type fixnum) (full 1000 :type fixnum)
  ;; What the hands are doing. Ages are ticks since a press.
  (mask 0 :type (unsigned-byte 8)) (aim 0 :type fixnum) (circle 0 :type fixnum)
  (light +never+ :type fixnum) (heavy +never+ :type fixnum) (special +never+ :type fixnum)
  (guard +never+ :type fixnum) (rested +never+ :type fixnum)
  (left +never+ :type fixnum) (right +never+ :type fixnum) (dash 0 :type fixnum)
  (stick (make-array 16 :element-type 'fixnum :initial-element +never+) :type (simple-array fixnum (16))))
(defmacro trait (f name) `(aref (fighter-traits ,f) ,(trait-number name)))
(defun heal (f much) (setf (fighter-health f) (max 1 (min (fighter-full f) (+ (fighter-health f) much)))))
(defun outfit (f worn &optional (health 100))
  "Dress F in the gear named in WORN. Later pieces win where two replace the same command."
  (let* ((style (fighter-style f)) (gear (mapcar #'find-gear worn)) (traits (make-traits)) (commands (copy-list (style-moves style))) (full (fighter-full f)))
    (dolist (g gear)
      (loop for (name much) on (gear-traits g) by #'cddr do (incf (aref traits (trait-number name)) much))
      (loop for (command move) on (gear-moves g) by #'cddr do (setf (getf commands command) move)))
    (setf (fighter-worn f) worn (fighter-traits f) traits
          (fighter-kit f) (loop for (command name) on commands by #'cddr
                                append (list command (let ((*command* command)) (apply #'equip (find-move name) worn))))
          (fighter-full f) (max 10 (floor (* health (+ (style-health style) (aref traits (trait-number :vigour)))) 100))
          (fighter-health f) (max 1 (+ (fighter-health f) (- (fighter-full f) full))))
    f))
(defun wear (f name)
  "Put on one more piece. Only charms and stolen moves share a place."
  (let* ((new (find-gear name)) (slot (gear-slot new)))
    (outfit f (append (remove-if (lambda (n) (let ((old (find-gear n)))
                                               (case slot (:charm nil)
                                                 (:move (and (eq :move (gear-slot old)) (loop for (c) on (gear-moves new) by #'cddr thereis (getf (gear-moves old) c))))
                                                 (t (eq slot (gear-slot old))))))
                                 (fighter-worn f))
                      ;; A stolen move outlasts a change of weapon.
                      (and (not (eq slot :weapon)) (list name)))
            100)
    (when (eq slot :weapon) (outfit f (cons name (fighter-worn f)) 100))
    f))
(defun make-fighter (style x facing gear &optional (health 100))
  (outfit (%make-fighter :style style :x x :facing facing :rank (style-rank style) :health (style-health style) :full (style-health style)) gear health))

(defstruct (duel (:constructor %make-duel))
  (player nil :type fighter) (rival nil :type fighter)
  (foes () :type list)                  ; everyone here. RIVAL is whoever is nearest
  (waiting () :type list) (limit 1 :type fixnum) ; those still to come, and how many may be here at once
  (turn 0 :type fixnum)                 ; when one of a crowd last attacked. They take turns
  (next nil :type function) (think nil :type function) (spoils nil :type (or null function))
  (place 0 :type fixnum) (room 0 :type fixnum) (met () :type list) (won nil :type boolean)
  (offers () :type list) (pick 0 :type fixnum) (shown 0 :type fixnum) ; what is on the ground to choose from
  (wall 0 :type fixnum) (gate 0 :type fixnum) ; behind and ahead
  (stop 0 :type fixnum) (tick 0 :type fixnum) (wins 0 :type fixnum) (over nil :type boolean)
  (seed 1 :type (unsigned-byte 32))
  ;; The last contact, for the training display.
  (exchange nil :type (or null move)) (edge 0 :type (or null fixnum)) ; EDGE is NIL for a knockdown
  (by nil :type symbol) (since 0 :type fixnum)
  ;; Things that happened, for drawing and sound.
  (kinds (make-array +notes+ :initial-element nil) :type simple-vector)
  (marks (make-array (* 3 +notes+) :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (*)))
  (noted 0 :type fixnum))
(defun note (d kind x y)
  (let* ((i (mod (duel-noted d) +notes+)) (m (duel-marks d)) (k (* 3 i)))
    (setf (svref (duel-kinds d) i) kind
          (aref m k) (duel-tick d) (aref m (+ k 1)) x (aref m (+ k 2)) y)
    (incf (duel-noted d))
    nil))
(defun note-kind (d i) (svref (duel-kinds d) i))
(defun note-tick (d i) (aref (duel-marks d) (* 3 i)))
(defun note-x (d i) (aref (duel-marks d) (+ 1 (* 3 i))))
(defun note-y (d i) (aref (duel-marks d) (+ 2 (* 3 i))))

(defun roll (d n)
  "A repeatable number below N."
  (declare (type (integer 1 65536) n))
  (setf (duel-seed d) (logand #xffffffff (+ 1013904223 (* 1664525 (duel-seed d)))))
  (mod (ash (duel-seed d) -12) n))

;;; Questions
(defun held (f button) (logtest button (fighter-mask f)))
(defun free-p (f) (eq (fighter-state f) :free))
(defun attacking-p (f) (and (fighter-move f) t))
(defun gap (a b) (abs (- (fighter-x a) (fighter-x b))))
(defun ahead (f) (if (minusp (fighter-facing f)) +left+ +right+))
(defun behind (f) (if (minusp (fighter-facing f)) +right+ +left+))
(defun crouching-p (f)
  (case (fighter-state f)
    ((:free :blocking) (held f +down+))
    (:attack (move-crouch (fighter-move f)))))
(defun guarding-p (f) (and (member (fighter-state f) '(:free :blocking)) (held f +guard+)))
(defun height-of (f) (let ((tall (style-tall (fighter-style f)))) (if (crouching-p f) (min 1150 tall) tall)))
(defun living-p (f) (not (eq (fighter-state f) :dead)))
(defun duel-crowd (d) (let ((n 0)) (declare (type fixnum n)) (dolist (f (duel-foes d) n) (when (living-p f) (incf n)))))
(defconstant +limits+ 4)
(defun untouchable-p (f)
  (case (fighter-state f)
    ((:falling :down :rise :dead :grabbed :throwing) t)
    (:hop (< (fighter-clock f) 8))
    (:attack (< (fighter-move-clock f) (move-safe (fighter-move f))))))
(defun opening-p (f)
  "Has F committed to something it cannot take back?"
  (and (fighter-move f) (not (eq :startup (move-phase (fighter-move f) (fighter-move-clock f))))))

;;; Hands
(defun read-hands (f mask frozen)
  (declare (type (unsigned-byte 8) mask))
  (let* ((new (logandc2 mask (fighter-mask f))) (stick (fighter-stick f)) (way (logand mask 15)))
    (unless frozen
      (macrolet ((age (&rest slots) `(progn ,@(loop for s in slots collect `(setf (,s f) (min +never+ (1+ (,s f))))))))
        (age fighter-light fighter-heavy fighter-special fighter-guard fighter-left fighter-right))
      (dotimes (i 16) (setf (aref stick i) (min +never+ (1+ (aref stick i))))))
    (setf (aref stick way) 0 (fighter-mask f) mask)
    (when (logtest new +left+)
      (when (<= (fighter-left f) +double-tap+) (setf (fighter-dash f) +left+))
      (setf (fighter-left f) 0 (fighter-right f) +never+))
    (when (logtest new +right+)
      (when (<= (fighter-right f) +double-tap+) (setf (fighter-dash f) +right+))
      (setf (fighter-right f) 0 (fighter-left f) +never+))
    (when (logtest new +guard+) (setf (fighter-rested f) (fighter-guard f) (fighter-guard f) 0))
    (when (logtest new +light+) (setf (fighter-light f) 0))
    (when (logtest new +heavy+) (setf (fighter-heavy f) 0))
    (when (logtest new +special+) (setf (fighter-special f) 0))
    (when (logtest new (logior +light+ +heavy+ +special+))
      (flet ((rolled (side)             ; down, then diagonal, then SIDE
               (let ((a (aref stick +down+)) (b (aref stick (logior +down+ side))) (c (aref stick side)))
                 (and (<= c +buffer+) (< c b a) (<= a 54)))))
        (setf (fighter-aim f) way
              (fighter-circle f) (cond ((rolled +left+) +left+) ((rolled +right+) +right+) (t 0)))))))

(defun command (f)
  "The attack being asked for, or NIL."
  (let ((aim (fighter-aim f)))
    (flet ((recent (age) (<= (the fixnum age) +buffer+)))
      (declare (inline recent))
      (if (eq (fighter-state f) :air)
          (cond ((recent (fighter-heavy f)) :air-heavy) ((recent (fighter-light f)) :air-light))
          (cond ((and (recent (fighter-light f)) (or (held f +guard+) (recent (fighter-guard f)))) :throw)
                ((recent (fighter-special f))
                 (cond ((logtest aim (ahead f)) :forward-special) ((logtest aim +down+) :down-special)
                       ((logtest aim (behind f)) :back-special) (t :special)))
                ((recent (fighter-heavy f)) (if (logtest aim +down+) :low-heavy :heavy))
                ((recent (fighter-light f)) (if (logtest aim +down+) :low-light :light)))))))
(defun move-for (f command) (and command (getf (fighter-kit f) command)))

;;; States
(defun enter (f state &optional (stun 0))
  (setf (fighter-state f) state (fighter-clock f) 0 (fighter-stun f) stun)
  (unless (member state '(:attack :air)) (setf (fighter-move f) nil))
  (when (eq state :free) (setf (fighter-combo f) 0))
  nil)
(defun begin (f move command)
  (let ((state (fighter-state f)))
    (setf (fighter-bonus f) (and (/= 0 (fighter-circle f))
                                 (or (and (eq command :forward-special) (= (fighter-circle f) (ahead f)))
                                     (and (eq command :back-special) (= (fighter-circle f) (behind f)))))
          (fighter-light f) +never+ (fighter-heavy f) +never+ (fighter-special f) +never+ (fighter-circle f) 0
          (fighter-move f) move (fighter-move-clock f) 0 (fighter-landed f) nil (fighter-dash f) 0 (fighter-rushed f) (eq state :dash))
    (incf (fighter-serial f))
    (unless (eq state :air) (enter f :attack))
    t))
(defun try-attack (f)
  (let* ((command (command f)) (move (move-for f command)))
    (when move (begin f move command))))
(defun face (f foe)
  (let ((dx (- (fighter-x foe) (fighter-x f)))) (unless (zerop dx) (setf (fighter-facing f) (signum dx)))))
(defun take-off (f vx) (setf (fighter-vx f) vx (fighter-vy f) 70) (enter f :air) (setf (fighter-move f) nil))

(defun paced (f pace) (floor (* pace (+ 100 (trait f :walk))) 100))
(defun act-free (f foe)
  (face f foe)
  (let ((style (fighter-style f)) (dash (fighter-dash f)))
    (setf (fighter-dash f) 0)
    (cond ((try-attack f))
          ((held f +up+) (enter f :spring))
          ((held f +guard+))
          ((held f +down+))
          ((/= 0 dash) (enter f (if (= dash (ahead f)) :dash :hop)))
          ((eq (held f +left+) (held f +right+)))
          ((held f (ahead f)) (incf (fighter-x f) (* (fighter-facing f) (paced f (style-walk style)))))
          (t (decf (fighter-x f) (* (fighter-facing f) (paced f (style-back style))))))))
(defun interrupts-p (move next command)
  (let ((cancels (move-cancels move)))
    (or (member (move-name next) cancels) (member command cancels)
        (and (member command '(:special :forward-special :down-special :back-special)) (member :specials cancels)))))
(defun act-attack (f)
  (let* ((move (fighter-move f)) (clock (fighter-move-clock f)) (span (+ (move-startup move) (move-active move))))
    (when (< clock span)
      (incf (fighter-x f) (* (fighter-facing f) (- (floor (* (move-step move) (1+ clock)) span) (floor (* (move-step move) clock) span)))))
    (incf (fighter-move-clock f))
    (cond ((and (fighter-landed f)
                (let* ((command (command f)) (next (move-for f command)))
                  (and next (interrupts-p move next command) (begin f next command)))))
          ((>= (fighter-move-clock f) (move-length move)) (enter f :free)))))
(defun act-air (f d)
  (incf (fighter-x f) (fighter-vx f)) (incf (fighter-y f) (fighter-vy f)) (decf (fighter-vy f) 2)
  (cond ((<= (fighter-y f) 0)
         (setf (fighter-y f) 0)
         (note d :land (fighter-x f) 0)
         (cond ((plusp (fighter-daze f)) (enter f :stagger (fighter-daze f)) (setf (fighter-daze f) 0))
               (t (enter f :land (if (fighter-move f) 10 5)))))
        ((fighter-move f)
         ;; An air attack stays out until you land, but only strikes once.
         (setf (fighter-move-clock f) (min (1- (move-length (fighter-move f))) (1+ (fighter-move-clock f)))))
        ((plusp (fighter-daze f)))
        (t (try-attack f))))
(defun land-throw (f foe d)
  "F, who has been held long enough, hits the ground."
  (setf (fighter-vx f) (* 14 (fighter-facing foe)) (fighter-vy f) 34)
  (hurt f foe (move-damage (getf (fighter-kit foe) :throw)))
  (note d :throw (fighter-x f) 900)
  (setf (fighter-flung f) t)
  (if (plusp (fighter-health f)) (enter f :falling) (last-blow f d)))
(defun part (f foe d)
  (note d :tech (floor (+ (fighter-x f) (fighter-x foe)) 2) 1200)
  (setf (fighter-slide f) (* -500 (fighter-facing f)) (fighter-slide foe) (* -500 (fighter-facing foe))
        (fighter-light f) +never+)
  (enter f :stagger 16) (enter foe :stagger 16))

(defun act (f foe d)
  (incf (fighter-clock f))
  (let ((clock (fighter-clock f)) (facing (fighter-facing f)))
    (ecase (fighter-state f)
      (:free (act-free f foe))
      (:attack (act-attack f))
      (:air (act-air f d))
      (:spring (when (>= clock 6)
                 (take-off f (* facing (cond ((held f (ahead f)) 22) ((held f (behind f)) -18) (t 0))))))
      (:land (when (>= clock (fighter-stun f)) (enter f :free)))
      (:dash (incf (fighter-x f) (* facing (+ (trait f :dash) (if (< clock 12) 85 45))))
       (cond ((and (>= clock 8) (try-attack f))) ((>= clock 18) (enter f :free))))
      (:hop (decf (fighter-x f) (* facing (if (< clock 14) 80 25))) (when (>= clock 26) (enter f :free)))
      ((:hurt :stagger) (when (>= clock (fighter-stun f)) (enter f :free)))
      (:blocking (when (>= clock (fighter-stun f)) (enter f :free)))
      (:grabbed (cond ((<= (fighter-light f) 1) (part f foe d))
                      ((>= clock 26) (land-throw f foe d))))
      (:throwing (when (>= clock 60) (enter f :free)))
      ((:falling :dead)
       (when (or (plusp (fighter-y f)) (plusp (fighter-vy f)))
         (incf (fighter-x f) (fighter-vx f)) (incf (fighter-y f) (fighter-vy f)) (decf (fighter-vy f) 2)
         (when (<= (fighter-y f) 0) (setf (fighter-y f) 0 (fighter-vy f) 0 (fighter-flung f) nil) (note d :land (fighter-x f) 0)
           (when (eq (fighter-state f) :falling) (enter f :down)))))
      (:down (when (>= clock 46) (enter f :rise)))
      (:rise (when (>= clock 24) (enter f :free))))))

;;; Bodies
(defun confine (f d)
  "Keep F between the wall and the gate. Return how far it was moved."
  (declare (type fighter f))
  (let* ((x (fighter-x f)) (to (max (+ (duel-wall d) 300) (min (- (duel-gate d) 300) x))))
    (setf (fighter-x f) to) (- x to)))
(defun slide (f foe d)
  (let ((left (fighter-slide f)))
    (unless (zerop left)
      (let ((by (if (plusp left) (ceiling left 9) (floor left 9))))
        (decf (fighter-slide f) by) (incf (fighter-x f) by)
        ;; With your back to the wall, the other one is pushed away instead.
        (decf (fighter-x foe) (confine f d))))))
(defun separate (a b d &optional (room (* 2 +half+)))
  (flet ((solid (f) (not (member (fighter-state f) '(:down :rise :dead :falling :grabbed :throwing)))))
    (let* ((dx (- (fighter-x a) (fighter-x b))) (over (- room (abs dx))))
      (when (and (plusp over) (solid a) (solid b) (< (abs (- (fighter-y a) (fighter-y b))) 1000))
        (let ((way (cond ((plusp dx) 1) ((minusp dx) -1) (t (- (fighter-facing a))))) (half (ceiling over 2)))
          (incf (fighter-x a) (* way half)) (decf (fighter-x b) (* way half))
          (decf (fighter-x b) (confine a d)) (decf (fighter-x a) (confine b d)))))))

;;; Blows
(defun touches-p (a b)
  "Does the blow A is striking reach B on this tick?"
  (let ((move (fighter-move a)))
    (and move (if (eq (fighter-rank a) :you) (/= (fighter-struck b) (fighter-serial a)) (not (fighter-landed a))) (eq :active (move-phase move (fighter-move-clock a)))
         (not (untouchable-p b))
         (<= -200 (* (fighter-facing a) (- (fighter-x b) (fighter-x a))) (+ (move-reach move) +half+))
         (let ((base (+ (fighter-y b) (if (eq (fighter-state b) :air) 350 0))))
           (and (< (+ (fighter-y a) (move-low move)) (+ (fighter-y b) (height-of b)))
                (> (+ (fighter-y a) (move-high move)) base)))
         (or (not (eq (move-level move) :throw))
             (not (member (fighter-state b) '(:hurt :blocking :air :spring :hop :land)))))))
(defun guards-p (f level)
  (and (guarding-p f)
       (case level (:low (crouching-p f)) (:overhead (not (crouching-p f))) (:mid t))))
(defun parries-p (f)
  (and (member (fighter-state f) '(:free :blocking)) (<= (fighter-guard f) (+ +parry+ (trait f :parry))) (>= (fighter-rested f) +parry-rest+)))
(defun harm (f much d)
  "Take MUCH, from nobody's blow in particular."
  (when (and (living-p f) (plusp much))
    (setf (fighter-health f) (max 0 (- (fighter-health f) much)))
    (when (zerop (fighter-health f)) (setf (fighter-vx f) (* -8 (fighter-facing f)) (fighter-vy f) 24) (last-blow f d))))
(defun last-blow (f d)
  "F has no health left. Someone with a second wind gets up again."
  (cond ((and (eq (fighter-rank f) :you) (< (fighter-saved f) (trait f :second)))
         (incf (fighter-saved f)) (setf (fighter-health f) (floor (fighter-full f) 3))
         (note d :parry (fighter-x f) 1200) (enter f :falling))
        (t (drop-dead f d))))
(defun drop-dead (f d)
  (unless (eq (fighter-state f) :dead)
    (note d :ko (fighter-x f) (floor (* 2 (height-of f)) 3))
    (enter f :dead)
    (if (eq (fighter-rank f) :you)
        (setf (duel-over d) t (duel-stop d) 40)
        (let ((you (duel-player d)))
          (incf (duel-wins d))
          ;; Only the end of a room deserves a long look.
          (setf (duel-stop d) (max (duel-stop d) (if (and (null (duel-waiting d)) (zerop (duel-crowd d))) 40 10)))
          (when (plusp (fighter-health you)) (heal you (trait you :thirst)))
          (when (plusp (trait you :burst))
            (dolist (g (duel-foes d)) (when (and (living-p g) (< (gap f g) 1100)) (note d :hit (fighter-x g) 1000) (harm g (trait you :burst) d))))))))
(defun hurt (f by damage)
  "Take DAMAGE. Later hits of a combo do less."
  (declare (type fixnum damage))
  (let ((damage (floor (* damage (max (+ 40 (trait by :chain)) (- (+ 115 (trait by :chain)) (* 15 (max 1 (fighter-combo f)))) ) (- 100 (min 60 (trait f :shell)))) 10000)))
    (setf (fighter-health f) (max 0 (- (fighter-health f) damage)))
    (when (and (plusp (trait by :leech)) (plusp (fighter-health by))) (heal by (ceiling (* damage (trait by :leech)) 100)))
    (when (zerop (fighter-health f)) (setf (fighter-landed by) :hit))
    damage))
(defun strength (a b counter d)
  "How hard A hits B, in 100, with everything A wears."
  (let ((n 100))
    (declare (type fixnum n))
    (flet ((when-so (so much) (when so (incf n (the fixnum much)))))
      (when-so (plusp (fighter-angry a)) (trait a :wrath))
      (when-so (< (* 3 (fighter-health a)) (fighter-full a)) (trait a :grudge))
      (when-so (= (fighter-health b) (fighter-full b)) (trait a :opener))
      (when-so (< (* 3 (fighter-health b)) (fighter-full b)) (trait a :finisher))
      (when-so counter (trait a :ambush))
      (when-so (fighter-rushed a) (trait a :rush))
      (when-so (eq (fighter-rank a) :you) (* (trait a :crowd) (max 0 (1- (duel-crowd d))))))
    n))
(defun strike (a b d)
  (let* ((move (fighter-move a)) (facing (fighter-facing a)) (level (move-level move))
         (x (- (fighter-x b) (* facing 200)))
         (y (max 200 (+ (fighter-y a) (floor (+ (move-low move) (move-high move)) 2)))))
    (setf (fighter-struck b) (fighter-serial a))
    (flet ((finish (landed stun)
             (setf (fighter-landed a) landed (duel-stop d) (max (duel-stop d) (move-stop move))
                   (duel-exchange d) move (duel-by d) (if (eq a (duel-player d)) :player :rival) (duel-since d) (duel-tick d)
                   (duel-edge d) (- stun (- (move-length move) (1+ (fighter-move-clock a)))))))
      (cond
        ((eq level :throw)
         (note d :grab x y)
         (enter b :grabbed) (enter a :throwing)
         (setf (fighter-landed a) :hit (fighter-holder b) a (fighter-light b) +never+ (fighter-slide b) 0
               (fighter-x b) (+ (fighter-x a) (* facing 480)) (fighter-facing b) (- facing))
         (decf (fighter-x a) (confine b d)))
        ((parries-p b)
         (note d :parry x y)
         (finish :parry 0)
         (setf (duel-stop d) 22 (duel-edge d) -64 (fighter-guard b) +never+)
         (enter b :free)
         (when (plusp (trait b :mercy)) (heal b (trait b :mercy)))
         (setf (fighter-angry b) 240)
         (if (eq (fighter-state a) :air)
             (setf (fighter-move a) nil (fighter-vx a) (* -8 facing) (fighter-daze a) 50)
             (progn (enter a :stagger 64) (setf (fighter-slide a) (* -200 facing)))))
        ((guards-p b level)
         (note d :block x y)
         (finish :block (move-blockstun move))
         (setf (fighter-slide b) (* facing (move-push move)))
         (enter b :blocking (move-blockstun move))
         (when (plusp (trait b :thorns)) (note d :hit (fighter-x a) 1100) (harm a (trait b :thorns) d)))
        (t
         (let* ((counter (and (fighter-move b) (eq :startup (move-phase (fighter-move b) (fighter-move-clock b)))))
                (stun (+ (move-hitstun move) (if counter 10 0)))
                (damage (floor (* (move-damage move) (if counter 120 100) (if (fighter-bonus a) 110 100) (strength a b counter d)) 1000000))
                (falls (or (move-falls move) (plusp (fighter-y b))))
                (firm (and (not falls) (< damage (if (eq (fighter-rank b) :you) (if (fighter-move b) (trait b :steady) 0) (style-poise (fighter-style b)))))))
           (note d (if counter :counter :hit) x y)
           (finish :hit (if firm 0 stun))
           (setf (fighter-combo b) (if (eq (fighter-state b) :hurt) (1+ (fighter-combo b)) 1))
           (hurt b a damage)
           (when (plusp (trait a :bleed)) (incf (fighter-bleed b) (trait a :bleed)))
           (cond ((or falls (zerop (fighter-health b)))
                  (setf (duel-edge d) nil (fighter-vx b) (* facing 16) (fighter-vy b) 32 (fighter-slide b) 0 (fighter-daze b) 0
                        (fighter-flung b) (plusp (trait a :domino)))
                  (if (zerop (fighter-health b)) (last-blow b d) (enter b :falling)))
                 (firm)
                 (t (setf (fighter-slide b) (* facing (move-push move)))
                    (enter b :hurt stun)))))))))
(defun exchange-blows (a b d)
  ;; Judge both before either lands, so blows can trade. A blow beats a throw.
  (let ((ab (touches-p a b)) (ba (touches-p b a)) (theirs (fighter-move b)))
    (flet ((throwing (f) (eq :throw (move-level (fighter-move f)))))
      (cond ((and ab ba (throwing a) (throwing b)) (part a b d))
            ((and ab ba (throwing a)) (strike b a d))
            ((and ab ba (throwing b)) (strike a b d))
            (t (when ab (strike a b d))
               (when ba
                 (setf (fighter-move b) theirs)
                 (strike b a d)
                 (when (and ab (not (eq (fighter-state b) :attack))) (setf (fighter-move b) nil))))))))

;;; Crowds
(defun nearest (d)
  "Whoever you should be facing."
  (let ((you (duel-player d)) (best nil) (least 0))
    (declare (type fixnum least))
    (dolist (f (duel-foes d) (or best (first (duel-foes d)) (duel-rival d)))
      (when (and (living-p f) (or (null best) (< (gap you f) least))) (setf best f least (gap you f))))))
(defun tumble (f d)
  "A flung body knocks down whoever it hits."
  (when (and (fighter-flung f) (plusp (fighter-y f)))
    (dolist (g (duel-foes d))
      (when (and (not (eq f g)) (living-p g) (not (untouchable-p g)) (< (gap f g) 520) (< (abs (- (fighter-y f) (fighter-y g))) 1200))
        (note d :hit (fighter-x g) 900)
        (setf (fighter-vx g) (floor (fighter-vx f) 2) (fighter-vy g) 28 (fighter-slide g) 0)
        (harm g 40 d)
        (when (living-p g) (enter g :falling))))))

;;; The road
(defun send-in (d style mind &key (x (- (duel-gate d) 1500)) gear (health 100) (rank (style-rank style)))
  "Bring somebody in from the right."
  (let ((f (make-fighter style x -1 gear health)))
    (setf (fighter-health f) (fighter-full f) (fighter-rank f) rank (fighter-mind f) mind
          (duel-foes d) (append (duel-foes d) (list f)))
    (pushnew (style-name style) (duel-met d))
    f))
(defun meet (d)
  "Walk on to the next room."
  (setf (duel-gate d) (+ (fighter-x (duel-player d)) 7700) (duel-foes d) () (duel-waiting d) () (duel-limit d) 1 (duel-met d) () (duel-turn d) 0)
  (incf (duel-room d))
  (funcall (duel-next d) d)
  (call-in d)
  (if (duel-foes d) (setf (duel-rival d) (nearest d)) (setf (duel-over d) t (duel-won d) t)))
(defun call-in (d)
  "Those who are waiting are functions that send somebody in."
  (loop while (and (duel-waiting d) (< (duel-crowd d) (duel-limit d)))
        do (let ((x (max (+ (fighter-x (duel-player d)) 6200) (+ (duel-wall d) 8000)))) ; out of sight
             ;; Not on top of one another
             (dolist (f (duel-foes d)) (when (living-p f) (setf x (max x (+ (fighter-x f) 700)))))
             (setf (duel-gate d) (max (duel-gate d) (+ x 1500)))
             (funcall (the function (pop (duel-waiting d))) d x))))
(defun make-duel* (&key style gear next think spoils (seed 1))
  "NEXT is called with the duel for each room and sends in whoever is there. THINK is
called each tick with the duel and each foe, and returns that foe's buttons. SPOILS
returns the names of what a cleared room leaves behind."
  (let* ((you (make-fighter style 0 1 gear))
         (d (%make-duel :player you :rival you :next next :think think :spoils spoils :seed (logand seed #xffffffff)
                        :wall -1200)))
    (setf (fighter-rank you) :you (fighter-health you) (fighter-full you))
    (meet d) d))

(defun finish-room (d)
  (let ((you (duel-player d)))
    (heal you (+ (trait you :mend) (floor (fighter-full you) (if (find :fodder (duel-foes d) :key #'fighter-rank) 25 8))))
    (note d :open (duel-gate d) 1200)
    (setf (duel-offers d) (and (duel-spoils d) (funcall (duel-spoils d) d)) (duel-pick d) 0 (duel-shown d) (duel-tick d))
    (unless (duel-offers d) (meet d))))
(defun rummage (d mask)
  "Choose from what was left behind, with the same buttons: left, right, light to take, guard to rest instead."
  (let* ((you (duel-player d)) (n (length (duel-offers d))) (ready (> (- (duel-tick d) (duel-shown d)) 45)))
    (read-hands you mask nil)
    (flet ((new (age) (and ready (zerop (the fixnum age))))
           (leave ()
             (setf (duel-offers d) () (fighter-light you) +never+ (fighter-heavy you) +never+ (fighter-special you) +never+ (fighter-guard you) +never+ (fighter-dash you) 0)
             (enter you :free) (meet d)))
      (cond ((new (fighter-left you)) (setf (duel-pick d) (mod (1- (duel-pick d)) n)))
            ((new (fighter-right you)) (setf (duel-pick d) (mod (1+ (duel-pick d)) n)))
            ((new (fighter-light you)) (wear you (nth (duel-pick d) (duel-offers d))) (leave))
            ((new (fighter-guard you)) (heal you (floor (fighter-full you) 5)) (leave))))))
(defun fight (d mask)
  (let ((you (duel-player d)) (frozen (plusp (duel-stop d))))
    (setf (duel-rival d) (nearest d))
    (dolist (f (duel-foes d)) (read-hands f (funcall (duel-think d) d f) frozen))
    (read-hands you mask frozen)
    (if frozen
        (decf (duel-stop d))
        (let ((rival (duel-rival d)))
          (when (plusp (fighter-angry you)) (decf (fighter-angry you)))
          (act you (if (eq (fighter-state you) :grabbed) (fighter-holder you) rival) d)
          (dolist (f (duel-foes d)) (act f you d))
          (slide you rival d)
          (dolist (f (duel-foes d)) (slide f you d))
          (confine you d)
          (dolist (f (duel-foes d)) (confine f d))
          (dolist (f (duel-foes d)) (separate you f d))
          (loop for (f . others) on (duel-foes d) do (dolist (g others) (separate f g d 420)))
          (dolist (f (duel-foes d)) (exchange-blows you f d))
          (dolist (f (duel-foes d))
            (tumble f d)
            (when (and (plusp (fighter-bleed f)) (zerop (mod (duel-tick d) 12)))
              (decf (fighter-bleed f) 2) (harm f 2 d)))
          (setf (duel-wall d) (max (duel-wall d) (- (fighter-x you) +retreat+)))
          (unless (duel-over d)
            (let ((left (duel-crowd d)))
              (cond ((and (zerop left) (null (duel-waiting d)))
                     (when (every (lambda (f) (>= (fighter-clock f) 100)) (duel-foes d)) (finish-room d)))
                    (t (when (and (duel-waiting d) (< left (duel-limit d))) (call-in d))
                       (when (find-if (lambda (f) (and (not (living-p f)) (>= (fighter-clock f) 100))) (duel-foes d))
                         (setf (duel-foes d) (remove-if (lambda (f) (and (not (living-p f)) (>= (fighter-clock f) 100))) (duel-foes d))))))))))))
(defun step-duel (d mask)
  "Advance one tick with the player's buttons in MASK."
  (if (duel-offers d) (rummage d mask) (fight d mask))
  (incf (duel-tick d))
  d)

(defun digest (d)
  "A number that differs when two fights differ."
  (let ((h 17))
    (declare (type (unsigned-byte 32) h))
    (flet ((mix (n) (setf h (logand #xffffffff (+ (* h 16777619) (logand n #xffffffff))))))
      (dolist (f (cons (duel-player d) (duel-foes d)))
        (mix (fighter-x f)) (mix (fighter-y f)) (mix (fighter-health f)) (mix (fighter-clock f)) (mix (fighter-serial f))
        (mix (sxhash (symbol-name (fighter-state f)))))
      (mix (length (fighter-worn (duel-player d)))) (mix (duel-wall d)) (mix (duel-seed d)) (mix (duel-wins d)) (mix (duel-stop d)) (mix (duel-tick d)))
    h))
