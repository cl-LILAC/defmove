(require :asdf)
(require :sb-posix)
(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames "build/fasl/" root) :implementation)) :ignore-inherited-configuration))
  (asdf:load-asd (merge-pathnames "defmove.asd" root)))
(handler-bind ((warning (lambda (w)
                          (unless (typep w sb-ext:*muffled-warnings*)
                            (format *error-output* "~a~%" w) (finish-output *error-output*)
                            (sb-ext:exit :code 1 :abort t)))))
  (asdf:load-system "defmove"))
(defpackage :defmove.tests (:use :cl :defmove.moves :defmove.duel :defmove.run))
(in-package :defmove.tests)

(defmove slash :startup 14 :active 6 :recovery 26 :damage 60 :reach 900 :hitstun 40 :blockstun 26 :cancels (rising-cut))
(defgear heavy-pommel (move) "Longer stagger, slower finish." (alter move :hitstun (+ 8) :recovery (+ 6)))
(defgear feather (move) "Everything starts sooner." (alter move :startup (- 10)))
(defgear open-hand (move) "Slash flows into a throw."
  (if (eq (move-name move) 'slash) (alter move :cancels (append '(throw))) move))

(let ((slash (find-move 'slash)))
  ;; A 60 Hz frame is two ticks.
  (assert (= 2 (ticks 1000/60)))
  ;; Phases meet without a gap and end on time.
  (assert (= 46 (move-length slash)))
  (assert (equal '(nil :startup :startup :active :active :recovery :recovery nil)
                 (mapcar (lambda (tick) (move-phase slash tick)) '(-1 0 13 14 19 20 45 46))))
  (assert (= 9 (on-hit slash)))
  (assert (= -5 (on-block slash)))
  ;; Gear changes a copy.
  (let ((heavy (equip slash 'heavy-pommel)))
    (assert (= 11 (on-hit heavy)))
    (assert (= -11 (on-block heavy)))
    (assert (= 26 (move-recovery slash))))
  ;; Stacking can never make a move instant.
  (assert (= 1 (move-startup (equip slash 'feather 'feather))))
  (assert (equal '(rising-cut throw) (move-cancels (equip slash 'open-hand))))
  (assert (equal '(rising-cut) (move-cancels slash))))
;; Mistakes are reported.
(flet ((fails (fn) (handler-case (progn (funcall fn) nil) (error () t))))
  (assert (fails (lambda () (defmove broken :startup 0))))
  (assert (fails (lambda () (find-move 'missing))))
  (assert (fails (lambda () (equip (find-move 'slash) 'missing)))))
;;; Fights. A dummy stands in for the rival, at a set distance, and presses what it is told.
(load (merge-pathnames "bout.lisp" *load-truename*))
(defun ring (gap &key (theirs (constantly 0)) gear)
  (let ((d (make-duel* :style (find-style 'defmove.roster::swordsman) :gear gear
                       :next (lambda (d) (send-in d (find-style 'defmove.roster::sentry) nil))
                       :think (lambda (d f) (declare (ignore f)) (funcall theirs (duel-tick d))))))
    (setf (fighter-x (duel-rival d)) (+ (fighter-x (duel-player d)) gap)) d))
(defun go-on (d ticks &optional (mine (constantly 0)))
  (let ((from (duel-tick d))) (dotimes (i ticks d) (step-duel d (funcall mine (- (duel-tick d) from))))))
(defun tap (&rest pairs) (lambda (tick) (loop for (at mask) on pairs by #'cddr when (<= at tick (+ at 2)) return mask finally (return 0))))
(defun hold (mask) (constantly mask))
(defun loss (d) (let ((f (duel-rival d))) (- (fighter-full f) (fighter-health f))))
(defun my-loss (d) (let ((f (duel-player d))) (- (fighter-full f) (fighter-health f))))
(macrolet ((is (form) `(assert ,form)))
  ;; A jab reaches as far as it says, and no further.
  (is (= 40 (loss (go-on (ring 1140) 60 (tap 0 +light+)))))
  (is (= 0 (loss (go-on (ring 1160) 60 (tap 0 +light+)))))
  ;; Guards stop what they should. Low beats standing and overhead beats crouching.
  (flet ((against (move guard) (loss (go-on (ring 1000 :theirs (hold guard)) 140 (lambda (tick) (if (< 60 tick 63) move 0))))))
   (let ((low (logior +guard+ +down+)))
    (is (= 0 (against +heavy+ +guard+))) (is (= 0 (against +heavy+ low)))
    (is (< 0 (against (logior +down+ +heavy+) +guard+))) (is (= 0 (against (logior +down+ +heavy+) low)))
    (is (= 0 (against +special+ +guard+))) (is (< 0 (against +special+ low)))))
  ;; A throw beats a guard and misses a jump. A light press escapes it.
  (let ((throw (logior +guard+ +light+)))
    (is (= 130 (loss (go-on (ring 700 :theirs (hold +guard+)) 120 (tap 40 throw)))))
    (is (= 0 (loss (go-on (ring 700 :theirs (tap 34 +up+)) 120 (tap 40 throw)))))
    (is (= 0 (loss (go-on (ring 700 :theirs (tap 58 +light+)) 120 (tap 40 throw))))))
  ;; A guard pressed just in time parries. Held or early, it only blocks.
  (flet ((edge (at) (let ((d (ring 1300 :theirs (tap 40 +light+)))) ; the thrust lands at tick 69
                      (go-on d 90 (lambda (tick) (if (>= tick at) +guard+ 0)))
                      (is (= 0 (my-loss d))) (fighter-state (duel-rival d)))))
    (is (eq :stagger (edge 60))) (is (not (eq :stagger (edge 40)))))
  ;; Light, heavy, special is a combo. Later hits do less.
  (let* ((most 0) (d (ring 900)))
    (go-on d 200 (lambda (tick) (setf most (max most (fighter-combo (duel-rival d))))
                   (cond ((< tick 3) +light+) ((< 14 tick 18) +heavy+) ((< 44 tick 48) (logior +right+ +special+)) (t 0))))
    (is (= 3 most)) (is (= (+ 40 76 77) (loss d))))
  ;; Quarter-circles earn a tenth more.
  (flet ((lunge (&rest steps) (loss (go-on (ring 2000) 120 (lambda (tick) (or (nth (floor tick 4) steps) 0))))))
    (is (= 110 (lunge 0 (logior +right+ +special+))))
    (is (= 121 (lunge +down+ (logior +down+ +right+) +right+ (logior +right+ +special+)))))
  ;; Blows that land together both count.
  (let ((d (ring 900 :theirs (tap 22 +light+)))) (go-on d 120 (tap 28 +heavy+)) (is (plusp (loss d))) (is (plusp (my-loss d))))
  ;; Nobody passes through a wall, and the way back shuts.
  (let ((d (ring 6000)))
    (go-on d 200 (hold +right+)) (let ((wall (duel-wall d))) (is (> wall -1200)) (go-on d 600 (hold +left+)) (is (= wall (duel-wall d)))
      (is (= (+ wall 300) (fighter-x (duel-player d))))))
  ;; Early presses are remembered for 100 ms.
  (is (< 40 (loss (go-on (ring 900) 200 (tap 0 +light+ 60 +light+ 82 +light+))))))
(let ((d (run-duel (make-run*)))) (assert (< (duel-wall d) (fighter-x (duel-player d)) (fighter-x (duel-rival d)) (duel-gate d))))

;;; Crowds and loot
(defun crowd (gaps &key gear (body 'defmove.roster:mourner) (theirs (constantly 0)))
  (let ((d (make-duel* :style (find-style 'defmove.roster::swordsman) :gear gear :think (lambda (d f) (declare (ignore f)) (funcall theirs (duel-tick d)))
                       :next (lambda (d) (dolist (g gaps) (send-in d (find-style body) nil :x (+ (fighter-x (duel-player d)) g)))))))
    d))
(defun losses (d) (mapcar (lambda (f) (- (fighter-full f) (fighter-health f))) (duel-foes d)))
(flet ((worn (&rest names) (mapcar (lambda (n) (or (find-symbol (string n) :defmove.loot) (error "No ~a" n))) names)))
  ;; One cut goes through everyone it reaches, once each.
  (assert (equal '(75 75 0) (losses (go-on (crowd '(700 1150 2600)) 60 (tap 0 +heavy+)))))
  ;; Light blows do not stop a bearer. Heavy ones do.
  (flet ((after (button) (fighter-state (first (duel-foes (go-on (crowd '(900) :body 'defmove.roster:bearer) 45 (tap 0 button)))))))
    (assert (eq :free (after +light+))) (assert (eq :hurt (after +heavy+))))
  ;; A bearer hit on the very tick it hits you keeps going, and so does the game.
  (loop for at from 0 to 50 do (go-on (crowd '(900) :body 'defmove.roster:bearer :theirs (tap 10 +light+)) 200 (tap at +light+)))
  ;; A high cut passes over a hound. A low one does not.
  (assert (equal '(0) (losses (go-on (crowd '(700) :body 'defmove.roster:hound) 60 (tap 0 +light+)))))
  (assert (equal '(30) (losses (go-on (crowd '(700) :body 'defmove.roster:hound) 60 (tap 0 (logior +down+ +light+))))))
  ;; Gear does what it says.
  (assert (equal '(60) (losses (go-on (crowd '(900)  :gear (worn 'dusters)) 60 (tap 0 +light+)))))
  (assert (= 1200 (fighter-health (duel-player (crowd '(900) :gear (worn 'oilskin))))))
  (assert (equal '(75 60) (losses (go-on (crowd '(1100 1900) :gear (worn 'grave-gas)) 60 (tap 0 +heavy+)))))
  (assert (= 330 (style-health (find-style 'defmove.roster:fencer))))
  ;; Weapons and stolen moves replace what they should, and a stolen move outlasts a new weapon.
  (let* ((d (crowd '(900))) (you (duel-player d)) (held (lambda (c) (move-name (getf (defmove.duel::fighter-kit you) c)))))
    (wear you (first (worn 'stolen-haul))) (assert (eq 'defmove.roster:haul (funcall held :special)))
    (wear you (first (worn 'spade))) (assert (eq 'defmove.roster:haul (funcall held :special))) (assert (eq 'defmove.loot::spade-swing (funcall held :heavy)))
    (wear you (first (worn 'pike))) (assert (= 2 (length (fighter-worn you)))) (assert (eq 'defmove.loot::skewer (funcall held :heavy)))
    (wear you (first (worn 'stolen-answer))) (assert (eq 'defmove.roster:answer (funcall held :special))) (assert (= 2 (length (fighter-worn you)))))
  ;; A second wind works once.
  (let* ((d (crowd '(900) :gear (worn 'dented-halo))) (you (duel-player d)))
    (defmove.duel::harm you 5000 d) (assert (not (duel-over d))) (assert (= 333 (fighter-health you)))
    (go-on d 300) (defmove.duel::harm you 5000 d) (assert (duel-over d))))
;; Every piece can be worn, says what it does, and changes something.
(dolist (g (remove "" (all-gear) :key #'gear-title :test #'string=))
  (assert (< 10 (length (gear-note g)) 90) () "~a has a poor note." (gear-name g))
  (let* ((plain (duel-player (crowd '(900)))) (dressed (duel-player (crowd '(900) :gear (list (gear-name g))))))
    (assert (or (eq (gear-name g) 'defmove.loot:sabre)
                (not (equalp (defmove.duel::fighter-kit plain) (defmove.duel::fighter-kit dressed)))
                (not (equalp (defmove.duel::fighter-traits plain) (defmove.duel::fighter-traits dressed)))) () "~a does nothing." (gear-name g))))
;; Choosing uses the same buttons, waits a moment first, and never offers what you have.
(let* ((run (make-run* :seed 4)) (player (defmove.bout:person)) (d nil))
  (flet ((go-until (test) (loop repeat 100000 until (funcall test) do (play run (funcall player (run-duel run))) (setf d (run-duel run)))))
    (go-until (lambda () (duel-offers (run-duel run))))
    (assert (= 3 (length (duel-offers d)))) (assert (eq :weapon (gear-slot (find-gear (first (duel-offers d))))))
    (let ((offers (duel-offers d))) (play run 0) (play run +light+) (assert (eq offers (duel-offers d))) (play run 0) (dotimes (i 60) (play run 0))
      (play run +left+) (play run 0) (assert (= 2 (duel-pick d))) (play run +light+)
      (assert (equal (last offers) (fighter-worn (duel-player d)))) (assert (= 2 (duel-room d))))
    (loop until (duel-over d) do (go-until (lambda () (or (duel-over (run-duel run)) (= 1 (- (duel-tick d) (defmove.duel::duel-shown d))))))
          (when (duel-offers d) (assert (null (intersection (duel-offers d) (fighter-worn (duel-player d))))) (assert (= (length (duel-offers d)) (length (remove-duplicates (duel-offers d)))))
            (play run 0)))))
;; A sensible player usually finishes the first tomb and sometimes all three. Nobody else gets out.
(flet ((rooms (kind n) (loop for seed from 1 to n for d = (run-duel (defmove.bout:bout kind seed :ticks 90000)) collect (if (duel-won d) 99 (duel-room d)))))
  (let ((person (rooms :person 40)))
    (assert (> (count-if (lambda (r) (> r 7)) person) 24)) (assert (<= 1 (count 99 person) 20))
    (dolist (kind '(:masher :heavy :thrower :lunger)) (let ((spam (rooms kind 12))) (assert (zerop (count 99 spam))) (assert (< (count-if (lambda (r) (> r 7)) spam) 7) () "~a gets too far: ~a" kind spam)))))

;;; Any tick of a run can be visited again exactly, and a saved run plays the same.
(dolist (kind '(:chaos :person :heavy))
  (let* ((run (defmove.bout:bout kind 5 :ticks 12000)) (n (run-count run)) (end (digest (run-duel run))) (middle nil))
    (seek run (floor n 2)) (setf middle (digest (run-duel run)))
    (seek run n) (assert (= end (digest (run-duel run))))
    (seek run (floor n 2)) (assert (= middle (digest (run-duel run))))
    (seek run n)
    (let ((path (merge-pathnames "../build/test-run.lisp" *load-truename*)))
      (save-run run path)
      (multiple-value-bind (copy same) (load-run path) (assert same) (assert (= end (digest (run-duel copy)))) (assert (= n (run-count copy)))))))
;; The fight itself makes no garbage.
(let ((run (defmove.bout:bout :person 2 :only 'defmove.roster::sentry :ticks 3000)))
  (seek run 0)
  (let ((d (run-duel run)) (buttons (run-buttons run)) (wins 0))
    (dotimes (i 900) (step-duel d (aref buttons i)))
    (setf wins (duel-wins d))
    (let ((before (sb-ext:get-bytes-consed)))
      (loop for i from 900 below 1700 do (step-duel d (aref buttons i)))
      (let ((made (- (sb-ext:get-bytes-consed) before)))
        (when (= wins (duel-wins d)) (assert (< made 40000) () "800 ticks made ~d bytes of garbage." made))))))
;; Someone with a person's reactions does well. Doing one thing over and over does not.
(flet ((wins (kind only) (loop for seed from 1 to 8 sum (duel-wins (run-duel (defmove.bout:bout kind seed :only only :ticks 24000))))))
  (dolist (only '(defmove.roster::sentry defmove.roster::locust defmove.roster::fencer))
    (let ((person (wins :person only)))
      (assert (> person 16) () "A sensible player beat only ~d of ~a." person only)
      (dolist (kind '(:masher :heavy :thrower :lunger))
        (let ((spam (wins kind only))) (assert (< (* 2 spam) person) () "~a beats ~a: ~d against ~d." kind only spam person))))))

;;; Controllers
(load (merge-pathnames "../client/pad.lisp" *load-truename*))
(flet ((feed (p &rest events) (loop for (type code value) in events do (defmove.pad:decode p type code value)) (defmove.pad:pad-mask p)))
  (let ((xbox (defmove.pad:make-pad :swapped t)) (sony (defmove.pad:make-pad)))
    (assert (= +light+ (feed xbox '(1 #x133 1)))) (assert (= +light+ (feed sony '(1 #x134 1))))
    (assert (= (logior +light+ +left+ +down+) (feed xbox '(3 #x10 -1) '(3 #x11 1))))
    (assert (= +left+ (feed xbox '(1 #x133 0) '(3 #x11 0))))
    (assert (= +right+ (feed sony '(1 #x134 0) '(3 0 30000)))) (assert (= 0 (feed sony '(3 0 200))))
    (let ((touch (defmove.pad:make-pad :rest 14000)))
      (assert (= 0 (feed touch '(3 #x10 900)))) (assert (= +left+ (feed touch '(3 #x10 -20000)))))
    ;; Asking for news of controllers makes no garbage.
    (let ((pads (defmove.pad:make-pads*)))
      (defmove.pad:poll-pads pads) (defmove.pad:poll-pads pads)
      (let ((before (sb-ext:get-bytes-consed)))
        (dotimes (i 20000) (defmove.pad:poll-pads pads))
        (assert (< (- (sb-ext:get-bytes-consed) before) 100000)))
      (defmove.pad:close-pads pads))
    (assert (= 1 (defmove.pad:decode sony 1 #x13b 1)))))
(format t "Rules hold.~%")
