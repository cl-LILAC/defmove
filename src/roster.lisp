;;;; The sword and the first three rivals. The numbers are meant to be changed.
(defpackage :defmove.roster
  (:use :cl :defmove.moves :defmove.duel :defmove.brain)
  (:export :next-rival :+rivals+ :swordsman :sentry :locust :fencer :mourner :hound :squire :bearer
           ;; Moves that can be stolen, and your own
           :jab :cut :poke :sweep :lunge :rising-cut :cleaver :falling-leaf :dive :dive-cut :toss
           :haul :riposte :shove :drop-kick :snip :draw :answer :bite :bear-hug))
(in-package :defmove.roster)

;;; The sword
(defmove jab :startup 10 :active 4 :recovery 18 :damage 40 :reach 900 :low 1000 :high 1500
  :hitstun 34 :blockstun 12 :push 160 :stop 9 :cancels (cut poke sweep :specials))
(defmove cut :startup 22 :active 6 :recovery 38 :damage 90 :reach 1350 :low 700 :high 1450 :step 150
  :hitstun 46 :blockstun 24 :push 280 :stop 15 :cancels (:specials))
(defmove poke :startup 12 :active 4 :recovery 20 :damage 30 :reach 950 :low 0 :high 400 :level :low :crouch t
  :hitstun 32 :blockstun 12 :push 160 :stop 9 :cancels (jab sweep :specials))
(defmove sweep :startup 22 :active 6 :recovery 40 :damage 70 :reach 1300 :low 0 :high 350 :level :low :crouch t
  :blockstun 22 :push 260 :stop 14 :falls t)
(defmove lunge :startup 28 :active 6 :recovery 44 :damage 110 :reach 1200 :low 800 :high 1400 :step 1300
  :hitstun 60 :blockstun 28 :push 600 :stop 18)
(defmove rising-cut :startup 8 :active 14 :recovery 56 :damage 120 :reach 850 :low 500 :high 2800 :step 150
  :blockstun 24 :push 300 :stop 18 :falls t :safe 14)
(defmove cleaver :startup 46 :active 6 :recovery 36 :damage 130 :reach 1300 :low 200 :high 2100 :level :overhead :step 500
  :blockstun 40 :push 350 :stop 22 :falls t)
(defmove falling-leaf :startup 38 :active 6 :recovery 30 :damage 90 :reach 1700 :low 500 :high 1500 :step -600
  :hitstun 44 :blockstun 30 :push 350 :stop 15)
(defmove dive :startup 10 :active 30 :recovery 60 :damage 50 :reach 750 :low -250 :high 900 :level :overhead
  :hitstun 34 :blockstun 24 :push 180 :stop 9)
(defmove dive-cut :startup 18 :active 14 :recovery 60 :damage 90 :reach 1050 :low -400 :high 1300 :level :overhead
  :hitstun 46 :blockstun 30 :push 260 :stop 14)
(defmove toss :startup 8 :active 4 :recovery 44 :damage 130 :reach 600 :level :throw)

(defstyle swordsman :title "You" :health 1000 :walk 25 :back 20
  :moves (:light jab :heavy cut :low-light poke :low-heavy sweep :air-light dive :air-heavy dive-cut :throw toss
          :special cleaver :forward-special lunge :down-special rising-cut :back-special falling-leaf))

;;; The sentry hides behind a guard. Throw it, or make it guess high or low.
(defmove thrust :startup 28 :active 6 :recovery 34 :damage 70 :reach 1650 :low 900 :high 1400
  :hitstun 40 :blockstun 26 :push 300 :stop 13)
(defmove riposte :startup 14 :active 4 :recovery 34 :damage 80 :reach 1650 :low 900 :high 1400
  :hitstun 40 :blockstun 24 :push 400 :stop 14)
(defmove ankle-stab :startup 34 :active 6 :recovery 38 :damage 60 :reach 1550 :low 0 :high 400 :level :low :crouch t
  :hitstun 40 :blockstun 24 :push 260 :stop 12)
(defmove haul :startup 58 :active 6 :recovery 50 :damage 130 :reach 1450 :low 200 :high 2400 :level :overhead :step 200
  :blockstun 34 :push 350 :stop 22 :falls t)
(defmove shove :startup 18 :active 4 :recovery 50 :damage 100 :reach 600 :level :throw)
(defstyle sentry :title "The Sentry" :health 420 :walk 14 :back 11
  :moves (:light thrust :low-light ankle-stab :heavy haul :special riposte :throw shove)
  :brain (habits (:delay 28 :guards 75 :reads 60 :escapes 10)
           (100 (> gap 2300) (:forward 24 50))
           (400 (and blocked (< gap 1850)) (:special))
           (40 (< 1100 gap 2300) (:guard 40 90))
           (15 (< 1700 gap 2300) (:forward 14 30))
           (28 (< 700 gap 1900) (:light) (:wait 10 30))
           (16 (< 700 gap 1800) (:down :light) (:wait 10 30))
           (18 (< 700 gap 1700) (:heavy) (:wait 10 30))
           (45 (<= gap 1100) (:guard 30 70))
           (20 (<= gap 900) (:guard :light 3) (:wait 80))
           (15 (<= gap 1100) (:back 20 40))))

;;; The locust lives in the air. Stand your ground and cut upwards.
(defmove nip :startup 18 :active 4 :recovery 22 :damage 40 :reach 800 :low 900 :high 1450
  :hitstun 34 :blockstun 24 :push 120 :stop 9 :cancels (nip snip))
(defmove snip :startup 24 :active 6 :recovery 40 :damage 70 :reach 950 :low 600 :high 1500 :step 200
  :blockstun 24 :push 350 :stop 14 :falls t)
(defmove drop-kick :startup 14 :active 40 :recovery 60 :damage 75 :reach 700 :low -400 :high 700 :level :overhead
  :hitstun 44 :blockstun 28 :push 200 :stop 12)
(defmove shin-cut :startup 24 :active 6 :recovery 34 :damage 50 :reach 900 :low 0 :high 350 :level :low :crouch t
  :hitstun 36 :blockstun 22 :push 220 :stop 10)
(defstyle locust :title "The Locust" :health 300 :walk 28 :back 26
  :moves (:light nip :heavy snip :air-heavy drop-kick :low-light shin-cut)
  :brain (habits (:delay 30 :guards 25 :reads 50 :escapes 25)
           (100 (> gap 2500) (:forward 14 34))
           (200 (and (< gap 1200) (or blocked (member seen '(:open :hurt)))) (:light 3) (:wait 24) (:heavy 3) (:wait 60 90))
           (60 (< 1300 gap 2600) (:up :forward 8) (:wait 24 40) (:heavy) (:wait 4 18))
           (20 (< 1300 gap 2600) (:wait 16 44))
           (14 (< 1300 gap 2600) (:up 8) (:wait 40) (:wait 30))
           (45 (< gap 1100) (:light 3) (:wait 24) (:light 3) (:wait 24) (:heavy 3) (:wait 60 90))
           (25 (< gap 1200) (:down :light) (:wait 4 20))
           (40 (< gap 1300) (:back 3) (:wait 4) (:back 3) (:wait 30 50))
           (20 (<= 1100 gap 1300) (:forward 8 16))))

;;; The fencer shows you a short blow so that you answer it. Wait, and hit the long one's recovery.
(defmove flick :startup 14 :active 4 :recovery 18 :damage 35 :reach 850 :low 900 :high 1400
  :hitstun 30 :blockstun 22 :push 220 :stop 9)
(defmove draw :startup 42 :active 6 :recovery 56 :damage 120 :reach 1900 :low 700 :high 1500 :step 300
  :blockstun 30 :push 500 :stop 24 :falls t)
(defmove answer :startup 18 :active 6 :recovery 44 :damage 80 :reach 1500 :low 700 :high 1500 :step 400
  :hitstun 46 :blockstun 26 :push 350 :stop 15)
(defstyle fencer :title "The Fencer" :health 330 :walk 23 :back 23
  :moves (:light flick :heavy draw :special answer)
  :brain (habits (:delay 30 :guards 35 :reads 65 :escapes 25)
           (100 (> gap 2700) (:forward 16 40))
           (90 (and (or blocked (member seen '(:open :hurt))) (< gap 2100)) (:special) (:wait 20 40))
           (40 (< 1500 gap 2700) (:forward 12 26) (:back 14 26))
           (22 (< 1300 gap 2100) (:light) (:back 10 20))
           (16 (< 1300 gap 2400) (:heavy) (:wait 24 50))
           (20 (< 1500 gap 2700) (:wait 14 40))
           (12 (< gap 1600) (:guard 20 50))
           (30 (< gap 1100) (:light) (:wait 4 14))
           (60 (< gap 1500) (:back 3) (:wait 4) (:back 3) (:wait 26))))

;;; Crowds. These are here to be cut down, so they take turns, and each asks for one thing.
;; A mourner is slow. Several are not.
(defmove claw :startup 34 :active 5 :recovery 44 :damage 40 :reach 650 :low 900 :high 1500 :step 150
  :hitstun 34 :blockstun 20 :push 200 :stop 8)
(defmove clutch :startup 32 :active 5 :recovery 60 :damage 60 :reach 450 :level :throw)
(defstyle mourner :title "Mourner" :health 75 :walk 14 :back 9 :rank :fodder
  :moves (:light claw :throw clutch)
  :brain (habits (:delay 40 :guards 0 :escapes 0)
           (100 (> gap 1100) (:forward 20 60))
           (12 (< gap 1600) (:wait 20 60))
           (40 (and turn (< gap 1000)) (:light) (:wait 50 110))
           (12 (and turn (< gap 750)) (:guard :light 3) (:wait 100))
           (12 (< gap 1000) (:back 20 40))))
;; A hound runs under a high cut. Aim low, or wait and guard.
(defmove bite :startup 26 :active 10 :recovery 52 :damage 45 :reach 350 :low 100 :high 800 :step 1300
  :hitstun 34 :blockstun 18 :push 200 :stop 8)
(defstyle hound :title "Hound" :health 60 :walk 36 :back 30 :tall 850 :rank :fodder
  :moves (:light bite)
  :brain (habits (:delay 30 :guards 0 :escapes 0)
           (100 (> gap 2100) (:forward 12 30))
           (45 (and turn (< 900 gap 2100)) (:light) (:wait 30 70))
           (30 (< gap 1500) (:back 16 40))
           (25 (< gap 2100) (:wait 20 60))))
;; A squire has a long spear and half an idea of how to guard.
(defmove spear :startup 34 :active 5 :recovery 42 :damage 55 :reach 1700 :low 900 :high 1400
  :hitstun 36 :blockstun 22 :push 280 :stop 10)
(defmove spear-low :startup 38 :active 5 :recovery 42 :damage 45 :reach 1500 :low 0 :high 400 :level :low :crouch t
  :hitstun 36 :blockstun 22 :push 240 :stop 10)
(defstyle squire :title "Squire" :health 140 :walk 18 :back 16 :rank :fodder
  :moves (:light spear :low-light spear-low)
  :brain (habits (:delay 34 :guards 30 :reads 50 :escapes 0)
           (100 (> gap 1900) (:forward 14 40))
           (40 (and turn (< 700 gap 1900)) (:light) (:wait 40 90))
           (20 (and turn (< 700 gap 1700)) (:down :light) (:wait 40 90))
           (35 (< gap 900) (:back 20 40))
           (20 (< gap 1900) (:wait 20 50))
           (12 (< gap 1500) (:guard 30 60))))
;; A bearer carried coffins. Light blows do not trouble it.
(defmove slam :startup 60 :active 6 :recovery 60 :damage 110 :reach 1100 :low 0 :high 2400 :level :overhead :step 150
  :blockstun 34 :push 400 :stop 18 :falls t)
(defmove backhand :startup 40 :active 6 :recovery 50 :damage 80 :reach 1200 :low 900 :high 1700
  :hitstun 44 :blockstun 26 :push 500 :stop 13)
(defmove bear-hug :startup 30 :active 5 :recovery 60 :damage 110 :reach 600 :level :throw)
(defstyle bearer :title "Pallbearer" :health 260 :walk 12 :back 8 :tall 2200 :poise 60 :rank :fodder
  :moves (:light backhand :heavy slam :throw bear-hug)
  :brain (habits (:delay 40 :guards 0 :escapes 0)
           (100 (> gap 1300) (:forward 24 60))
           (30 (and turn (< gap 1300)) (:heavy) (:wait 50 90))
           (30 (and turn (< gap 1400)) (:light) (:wait 40 80))
           (14 (and turn (< gap 850)) (:guard :light 3) (:wait 100))
           (20 (< gap 1500) (:wait 20 60))))

(defparameter +rivals+ '(sentry locust fencer))
(defun next-rival (d &optional only)
  "Meet each rival once, then in any order. ONLY fixes the choice."
  (let* ((n (if (and (boundp '+rivals+) (< (duel-wins d) 3)) (duel-wins d) (roll d 3)))
         (style (find-style (or only (nth n +rivals+)))))
    (send-in d style (make-mind (style-brain style)))))
