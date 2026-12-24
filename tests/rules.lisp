(require :asdf)
(let ((root (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
  (asdf:initialize-output-translations
   `(:output-translations (t (,(merge-pathnames "build/fasl/" root) :implementation)) :ignore-inherited-configuration))
  (asdf:load-asd (merge-pathnames "defmove.asd" root)))
(handler-bind ((warning (lambda (w)
                          (unless (typep w sb-ext:*muffled-warnings*)
                            (format *error-output* "~a~%" w) (finish-output *error-output*)
                            (sb-ext:exit :code 1 :abort t)))))
  (asdf:load-system "defmove"))
(defpackage :defmove.tests (:use :cl :defmove.moves))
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
(format t "Rules hold.~%")
