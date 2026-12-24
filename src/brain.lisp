;;;; Rivals. A rival sees the fight late, as a person does, and answers by pressing
;;;; buttons. What it likes to do is a list of habits, which are plain data.
(defpackage :defmove.brain
  (:use :cl :defmove.moves :defmove.duel)
  (:export :habits :seen :blocked :turn :think :make-mind :mind-name))
(in-package :defmove.brain)

(defconstant +memory+ 64)
(defstruct temper
  (delay 28 :type (integer 1 63))       ; ticks before it notices anything
  (guards 50 :type fixnum)              ; how often, in 100, it guards a blow it saw coming
  (reads 60 :type fixnum)               ; how often it then guards at the right height
  (escapes 20 :type fixnum)             ; how often it breaks a throw
  (habits #() :type simple-vector))
(defstruct habit (weight 0 :type fixnum) (test nil :type function) (plan #() :type simple-vector))
(defstruct (mind (:constructor %make-mind))
  (temper nil :type temper)
  (plan #() :type simple-vector) (at 0 :type fixnum) (left 0 :type fixnum) (buttons 0 :type fixnum) (wait nil)
  (guarding nil) (answered 0 :type fixnum) (was :free) (blocked 999 :type fixnum) (escaping nil)
  ;; Doing the same thing over and over gets noticed.
  (heard 0 :type fixnum) (last nil :type symbol) (repeats 0 :type fixnum)
  (states (make-array +memory+ :initial-element :free) :type simple-vector)
  (blows (make-array +memory+ :initial-element nil) :type simple-vector)
  (serials (make-array +memory+ :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (*))))
(defun make-mind (temper) (%make-mind :temper temper))

;; Directions in a plan are relative, and are settled when the button is pressed.
(defconstant +forward+ 256)
(defconstant +backward+ 512)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun button (word)
    (ecase word (:forward +forward+) (:back +backward+) (:up +up+) (:down +down+)
      (:light +light+) (:heavy +heavy+) (:special +special+) (:guard +guard+) (:wait 0)))
  (defun compile-step (step)
    "(:DOWN :GUARD 20 40) holds two buttons for 20 to 40 ticks. (:HEAVY) presses until free again."
    (let* ((words (remove-if-not #'keywordp step)) (times (remove-if #'keywordp step)))
      (vector (reduce #'logior words :key #'button) (or (first times) 0) (or (second times) (first times) 0) (null times)))))
(defmacro habits ((&key (delay 28) (guards 50) (reads 60) (escapes 20)) &body habits)
  "Each habit is (WEIGHT TEST . STEPS). TEST may use GAP, SEEN, BLOCKED and TURN.
SEEN is what the other fighter was doing a moment ago: :FREE, :GUARD, :CROUCH-GUARD,
:STARTING, :OPEN, :AIR, :HURT or :DOWN. BLOCKED is true just after guarding.
TURN is true when nobody else in the crowd is attacking."
  `(make-temper :delay ,delay :guards ,guards :reads ,reads :escapes ,escapes
                :habits (vector ,@(loop for (weight test . steps) in habits
                                        collect `(make-habit :weight ,weight
                                                             :test (lambda (gap seen blocked turn)
                                                                     (declare (ignorable gap seen blocked turn) (type fixnum gap) (type symbol seen))
                                                                     ,test)
                                                             :plan ,(map 'vector #'compile-step steps))))))

(defun appearance (f)
  (cond ((fighter-move f) (if (opening-p f) :open (if (eq (fighter-state f) :air) :air :starting)))
        ((guarding-p f) (if (crouching-p f) :crouch-guard :guard))
        (t (case (fighter-state f)
             ((:free :dash :blocking) :free) ((:air :spring) :air) (:land :open) ((:hurt :stagger :grabbed) :hurt)
             ((:falling :down :rise :dead) :down) (t :free)))))
(defun choose (mind d gap seen blocked turn)
  (declare (type fixnum gap))
  (let* ((habits (temper-habits (mind-temper mind))) (total 0))
    (declare (type fixnum total))
    (loop for h across habits when (funcall (habit-test h) gap seen blocked turn) do (incf total (habit-weight h)))
    (when (plusp total)
      (let ((pick (roll d total)))
        (loop for h across habits
              when (funcall (habit-test h) gap seen blocked turn)
                do (decf pick (habit-weight h))
                   (when (minusp pick) (setf (mind-plan mind) (habit-plan h) (mind-at mind) 0) (return)))))))
(defun next-step (mind d)
  (let ((step (svref (mind-plan mind) (mind-at mind))))
    (incf (mind-at mind))
    (let ((least (svref step 1)) (most (svref step 2)))
      (declare (type fixnum least most))
      (setf (mind-buttons mind) (svref step 0) (mind-wait mind) (svref step 3)
            (mind-left mind) (if (mind-wait mind) 200 (+ least (if (> most least) (roll d (- most least)) 0)))))))
(defun settle (f buttons)
  "Turn forward and back into left and right."
  (declare (type fixnum buttons))
  (let ((left (minusp (fighter-facing f))))
    (logior (logand buttons 255)
            (if (logtest buttons +forward+) (if left +left+ +right+) 0)
            (if (logtest buttons +backward+) (if left +right+ +left+) 0))))

(defun turn-p (d me)
  (and (or (null (rest (duel-foes d))) (> (- (duel-tick d) (duel-turn d)) 44))
       (dolist (f (duel-foes d) t) (when (and (not (eq f me)) (fighter-move f)) (return nil)))))
(defun think (d me)
  "The buttons of ME, one of the foes, for this tick."
  (let* ((mind (fighter-mind me)) (temper (mind-temper mind)) (you (duel-player d))
         (now (mod (duel-tick d) +memory+)) (then (mod (- (duel-tick d) (temper-delay temper)) +memory+)) (gap (gap me you)))
    (setf (svref (mind-states mind) now) (appearance you) (svref (mind-blows mind) now) (fighter-move you)
          (aref (mind-serials mind) now) (fighter-serial you))
    (when (/= (fighter-serial you) (mind-heard mind))
      (let ((name (and (fighter-move you) (move-name (fighter-move you)))))
        (setf (mind-repeats mind) (if (eq name (mind-last mind)) (min 6 (1+ (mind-repeats mind))) 1)
              (mind-last mind) name (mind-heard mind) (fighter-serial you))))
    ;; It sees the third in a row coming.
    (when (>= (mind-repeats mind) 3)
      (setf then (mod (- (duel-tick d) (min 8 (temper-delay temper))) +memory+)))
    (when (and (fighter-move me) (= 1 (fighter-move-clock me))) (setf (duel-turn d) (duel-tick d)))
    (when (plusp (duel-stop d)) (return-from think (fighter-mask me)))
    (let ((state (fighter-state me)) (seen (svref (mind-states mind) then)) (blow (svref (mind-blows mind) then))
          (serial (aref (mind-serials mind) then)))
      (setf (mind-blocked mind) (if (eq state :blocking) 0 (min 999 (1+ (mind-blocked mind)))))
      (flet ((idle () (setf (mind-left mind) 0 (mind-buttons mind) 0 (mind-plan mind) #() (mind-at mind) 0 (mind-wait mind) nil)))
        ;; The moment after a guard is the moment to answer.
        (when (and (eq state :free) (= 1 (mind-blocked mind))) (idle))
        (when (member state '(:hurt :falling :down :stagger :grabbed :throwing :dead)) (idle) (setf (mind-guarding mind) nil))
        (when (and (eq state :grabbed) (= 1 (fighter-clock me))) (setf (mind-escaping mind) (< (roll d 100) (+ (temper-escapes temper) (* 20 (1- (max 1 (mind-repeats mind))))))))
        (cond
          ((eq state :grabbed) (if (and (mind-escaping mind) (= 14 (fighter-clock me))) +light+ 0))
          ((duel-over d) 0)
          ((member state '(:hurt :falling :down :stagger :throwing :dead)) 0)
          (t
           ;; Guard against a blow it has noticed. It decides once for each blow.
           (when (and blow (/= serial (mind-answered mind))
                      ;; Could it reach, with a little to spare?
                      (< gap (+ 600 (move-reach blow) (max 0 (move-step blow)) (if (eq seen :air) 900 0))) (member state '(:free :blocking)) (> (mind-blocked mind) 2)
                      (not (eq :throw (move-level blow))))
             (setf (mind-answered mind) serial)
             (when (< (roll d 100) (+ (temper-guards temper) (* 12 (1- (max 1 (mind-repeats mind))))))
               (let* ((low (eq :low (move-level blow))) (right (< (roll d 100) (temper-reads temper))))
                 (idle)
                 (setf (mind-guarding mind) t (mind-left mind) 44
                       (mind-buttons mind) (logior +guard+ (if (eq low right) +down+ 0))))))
           (cond ((mind-wait mind)
                  ;; Press for a moment, then let go until the move is over.
                  (decf (mind-left mind))
                  (when (< (mind-left mind) 198) (setf (mind-buttons mind) 0))
                  (when (or (and (< (mind-left mind) 190) (eq state :free)) (<= (mind-left mind) 0))
                    (setf (mind-left mind) 0 (mind-wait mind) nil)))
                 ((plusp (mind-left mind)) (decf (mind-left mind))))
           (when (<= (mind-left mind) 0)
             (setf (mind-guarding mind) nil (mind-buttons mind) 0)
             (when (and (>= (mind-at mind) (length (mind-plan mind))) (eq state :free))
               (choose mind d gap seen (< (mind-blocked mind) 8) (turn-p d me)))
             (when (< (mind-at mind) (length (mind-plan mind))) (next-step mind d)))
           (settle me (mind-buttons mind))))))))
