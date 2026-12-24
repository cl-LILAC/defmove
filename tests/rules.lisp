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
                       :next (lambda (d) (declare (ignore d)) (values (find-style 'defmove.roster::sentry) nil))
                       :think (lambda (d) (funcall theirs (duel-tick d))))))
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

;;; Any tick of a run can be visited again exactly, and a saved run plays the same.
(dolist (kind '(:chaos :person :heavy))
  (let* ((run (defmove.bout:bout kind 5 :ticks 6000)) (n (run-count run)) (end (digest (run-duel run))) (middle nil))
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
