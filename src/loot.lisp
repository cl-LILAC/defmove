;;;; Everything there is to find. A piece may replace moves, change every move of a
;;;; kind, or change whoever wears it. It should always change how you play.
(defpackage :defmove.loot
  (:use :cl :defmove.moves :defmove.roster)
  (:export :pct :defloot :sabre :offer-weight :slot-word))
(in-package :defmove.loot)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *kinds*
    '((:lights :light :low-light :air-light) (:heavies :heavy :low-heavy :air-heavy)
      (:specials :special :forward-special :down-special :back-special) (:airs :air-light :air-heavy) (:lows :low-light :low-heavy)
      (:strikes :light :low-light :air-light :heavy :low-heavy :air-heavy :special :forward-special :down-special :back-special)
      (:throws :throw))))
(defun pct (n percent) (floor (* n percent) 100))
(defmacro defloot (name slot rarity title note &key from traits moves changes)
  "CHANGES is a list of (KIND . changes), written as for ALTER. TRAITS and MOVES are pairs."
  (let ((move (gensym "MOVE")))
    `(add-gear (make-gear :name ',name :slot ,slot :rarity ,rarity :title ,title :note ,note :from ',from :traits ',traits :moves ',moves
                          :change (lambda (,move)
                                    ,@(loop for (kind . change) in changes
                                            collect `(when (member *command* ',(or (rest (assoc kind *kinds*)) (list kind)))
                                                       (setf ,move (alter ,move ,@change))))
                                    ,move)))))
(defun slot-word (slot)
  (ecase slot (:weapon "Weapon") (:hood "Hood") (:coat "Coat") (:gloves "Gloves") (:boots "Boots") (:charm "Charm") (:move "Stolen move")))

;;; Weapons
;; Sickles: short, quick and never finished
(defmove nick :startup 7 :active 4 :recovery 14 :damage 28 :reach 700 :low 700 :high 1500
  :hitstun 30 :blockstun 12 :push 90 :stop 6 :cancels (:light :low-light :heavy :low-heavy :specials))
(defmove cross-cut :startup 16 :active 8 :recovery 30 :damage 70 :reach 950 :low 600 :high 1500 :step 250
  :hitstun 44 :blockstun 22 :push 200 :stop 12 :cancels (:light :specials))
(defmove hamstring :startup 9 :active 4 :recovery 16 :damage 24 :reach 750 :low 0 :high 700 :level :low :crouch t
  :hitstun 30 :blockstun 12 :push 90 :stop 6 :cancels (:light :low-light :heavy :low-heavy :specials))
(defmove reap :startup 18 :active 6 :recovery 34 :damage 60 :reach 1050 :low 0 :high 700 :level :low :crouch t
  :blockstun 22 :push 220 :stop 12 :falls t)
(defmove flutter :startup 8 :active 34 :recovery 60 :damage 40 :reach 700 :low -300 :high 900 :level :overhead
  :hitstun 34 :blockstun 24 :push 100 :stop 7)
(defmove hooks-down :startup 14 :active 16 :recovery 60 :damage 75 :reach 850 :low -400 :high 1300 :level :overhead
  :hitstun 44 :blockstun 28 :push 160 :stop 12)
(defmove whirl :startup 14 :active 26 :recovery 34 :damage 95 :reach 900 :low 300 :high 1700 :step 700
  :blockstun 30 :push 250 :stop 15 :falls t)
(defmove pounce :startup 22 :active 8 :recovery 36 :damage 80 :reach 600 :low 200 :high 1900 :level :overhead :step 1900
  :hitstun 50 :blockstun 26 :push 200 :stop 14)
(defmove uproot :startup 7 :active 12 :recovery 50 :damage 95 :reach 750 :low 300 :high 2700 :step 100
  :blockstun 22 :push 200 :stop 15 :falls t :safe 12)
(defmove slip-cut :startup 20 :active 6 :recovery 22 :damage 60 :reach 1500 :low 500 :high 1500 :step -900
  :hitstun 40 :blockstun 26 :push 200 :stop 11 :safe 18)
(defmove hook-throw :startup 8 :active 4 :recovery 40 :damage 110 :reach 600 :level :throw)
(defloot sickles :weapon :common "Two sickles" "Short and very quick. Lights run into each other, and pouncing crosses the room." :from (locust hound)
  :moves (:light nick :heavy cross-cut :low-light hamstring :low-heavy reap :air-light flutter :air-heavy hooks-down :throw hook-throw
          :special whirl :forward-special pounce :down-special uproot :back-special slip-cut))
;; A spade: slow, wide and hard to argue with
(defmove spade-jab :startup 16 :active 5 :recovery 24 :damage 60 :reach 1000 :low 700 :high 1500
  :hitstun 40 :blockstun 16 :push 220 :stop 12 :cancels (:heavy :low-heavy :specials))
(defmove spade-swing :startup 34 :active 8 :recovery 44 :damage 140 :reach 1500 :low 400 :high 1700 :step 250
  :blockstun 34 :push 550 :stop 20 :falls t :cancels (:specials))
(defmove spade-low :startup 16 :active 5 :recovery 26 :damage 50 :reach 1000 :low 0 :high 700 :level :low :crouch t
  :hitstun 38 :blockstun 16 :push 220 :stop 11 :cancels (:heavy :low-heavy :specials))
(defmove undercut :startup 30 :active 7 :recovery 44 :damage 110 :reach 1450 :low 0 :high 700 :level :low :crouch t
  :blockstun 26 :push 350 :stop 18 :falls t)
(defmove belly-flop :startup 16 :active 24 :recovery 60 :damage 80 :reach 800 :low -350 :high 900 :level :overhead
  :hitstun 44 :blockstun 30 :push 250 :stop 14)
(defmove plummet :startup 24 :active 18 :recovery 60 :damage 130 :reach 1100 :low -400 :high 1300 :level :overhead
  :blockstun 34 :push 350 :stop 18 :falls t)
(defmove bury :startup 54 :active 6 :recovery 40 :damage 210 :reach 1350 :low 0 :high 2400 :level :overhead :step 400
  :blockstun 46 :push 400 :stop 28 :falls t)
(defmove barge :startup 26 :active 14 :recovery 44 :damage 120 :reach 700 :low 300 :high 1700 :step 1600
  :blockstun 28 :push 700 :stop 18 :falls t)
(defmove dig :startup 14 :active 12 :recovery 54 :damage 140 :reach 1000 :low 0 :high 2700 :step 150
  :blockstun 26 :push 300 :stop 20 :falls t :safe 12)
(defmove turf :startup 32 :active 8 :recovery 34 :damage 90 :reach 1900 :low 0 :high 900 :level :low :step -300
  :hitstun 46 :blockstun 30 :push 400 :stop 14)
(defmove plant :startup 10 :active 4 :recovery 48 :damage 180 :reach 600 :level :throw)
(defloot spade :weapon :common "The family spade" "Slow, wide and very heavy. Swings knock everyone down." :from (bearer mourner)
  :moves (:light spade-jab :heavy spade-swing :low-light spade-low :low-heavy undercut :air-light belly-flop :air-heavy plummet :throw plant
          :special bury :forward-special barge :down-special dig :back-special turf))
;; A pike: everything happens at the far end
(defmove prod :startup 14 :active 4 :recovery 22 :damage 38 :reach 1550 :low 700 :high 1500
  :hitstun 34 :blockstun 14 :push 220 :stop 8 :cancels (:heavy :low-light :specials))
(defmove skewer :startup 28 :active 6 :recovery 40 :damage 95 :reach 2250 :low 700 :high 1400
  :hitstun 48 :blockstun 26 :push 380 :stop 15 :cancels (:specials))
(defmove prod-low :startup 15 :active 4 :recovery 24 :damage 32 :reach 1550 :low 0 :high 700 :level :low :crouch t
  :hitstun 34 :blockstun 14 :push 220 :stop 8 :cancels (:light :heavy :specials))
(defmove pole-sweep :startup 26 :active 8 :recovery 40 :damage 75 :reach 1900 :low 0 :high 700 :level :low :crouch t
  :blockstun 24 :push 300 :stop 14 :falls t)
(defmove spike-down :startup 12 :active 22 :recovery 60 :damage 55 :reach 1100 :low -600 :high 700 :level :overhead
  :hitstun 36 :blockstun 24 :push 220 :stop 9)
(defmove impale :startup 20 :active 16 :recovery 60 :damage 95 :reach 1300 :low -700 :high 900 :level :overhead
  :hitstun 48 :blockstun 30 :push 280 :stop 14)
(defmove vault :startup 40 :active 8 :recovery 34 :damage 110 :reach 1200 :low 0 :high 2200 :level :overhead :step 1100
  :blockstun 34 :push 350 :stop 18 :falls t :safe 20)
(defmove run-through :startup 28 :active 10 :recovery 46 :damage 125 :reach 1700 :low 700 :high 1400 :step 1100
  :hitstun 60 :blockstun 28 :push 700 :stop 18)
(defmove brace :startup 10 :active 14 :recovery 52 :damage 110 :reach 1200 :low 400 :high 2900
  :blockstun 24 :push 400 :stop 16 :falls t :safe 12)
(defmove keep-off :startup 24 :active 6 :recovery 28 :damage 70 :reach 2300 :low 500 :high 1500 :step -700
  :hitstun 44 :blockstun 30 :push 450 :stop 13)
(defmove pole-throw :startup 9 :active 4 :recovery 44 :damage 120 :reach 700 :level :throw)
(defloot pike :weapon :common "A candle pike" "Reaches twice as far. Keep them at the end of it." :from (squire fencer)
  :moves (:light prod :heavy skewer :low-light prod-low :low-heavy pole-sweep :air-light spike-down :air-heavy impale :throw pole-throw
          :special vault :forward-special run-through :down-special brace :back-special keep-off))
(defloot sabre :weapon :common "Your own sabre" "Quick, honest and good at everything."
  :moves (:light jab :heavy cut :low-light poke :low-heavy sweep :air-light dive :air-heavy dive-cut :throw toss
          :special cleaver :forward-special lunge :down-special rising-cut :back-special falling-leaf))

;;; Stolen moves. Whoever used them on you was here first.
(defloot stolen-haul :move :relic "The Sentry's haul" "Special: a huge overhead that floors anybody." :from (sentry) :moves (:special haul)
  :changes ((:special :damage (pct 180) :startup (- 8))))
(defloot stolen-riposte :move :fine "The Sentry's riposte" "Back and special: a long, very quick thrust. Best straight after a guard." :from (sentry) :moves (:back-special riposte)
  :changes ((:back-special :damage (pct 130) :hitstun (+ 10))))
(defloot stolen-shove :move :fine "The Sentry's shove" "Throw: reaches further and hits like a wall." :from (sentry) :moves (:throw shove)
  :changes ((:throw :damage (pct 200) :startup (- 6) :reach (+ 350))))
(defloot stolen-kick :move :fine "The Locust's drop" "Heavy in the air: a dive that stays out until you land." :from (locust) :moves (:air-heavy drop-kick)
  :changes ((:air-heavy :damage (pct 160) :reach (+ 200))))
(defloot stolen-snip :move :fine "The Locust's snip" "Heavy: a quick step in that floors them." :from (locust) :moves (:heavy snip)
  :changes ((:heavy :damage (pct 140) :startup (- 4) :cancels (append '(:specials)))))
(defloot stolen-draw :move :relic "The Fencer's draw" "Forward and special: wait, then cut half the room." :from (fencer) :moves (:forward-special draw)
  :changes ((:forward-special :damage (pct 170) :reach (+ 400) :step (+ 500))))
(defloot stolen-answer :move :fine "The Fencer's answer" "Special: a fast, long step in." :from (fencer) :moves (:special answer)
  :changes ((:special :damage (pct 140) :hitstun (+ 10))))
(defloot stolen-bite :move :common "The hound's leap" "Forward and special: cross the room low and fast." :from (hound) :moves (:forward-special bite)
  :changes ((:forward-special :damage (pct 230) :startup (- 6) :recovery (- 16) :hitstun (+ 20) :reach (+ 350) :step (+ 700))))
(defloot stolen-hug :move :common "The pallbearer's hug" "Throw: slower, and worth it." :from (bearer) :moves (:throw bear-hug)
  :changes ((:throw :damage (pct 210) :startup (- 16) :reach (+ 100))))

;;; Hoods
(defloot lamplighter :hood :common "Lamplighter's hood" "Parrying is a third easier." :traits (:parry 6))
(defloot widows-veil :hood :common "Widow's veil" "30% more damage to anyone nearly dead." :from (mourner) :traits (:finisher 30))
(defloot miners-cap :hood :fine "Miner's cap" "Weak blows cannot interrupt your attacks." :from (bearer) :traits (:steady 60))
(defloot crow-mask :hood :fine "Crow mask" "One more thing to choose from in every room." :traits (:luck 1))
(defloot dented-halo :hood :relic "Dented halo" "The first blow that should kill you does not." :from (sentry) :traits (:second 1))
;;; Coats
(defloot oilskin :coat :common "Oilskin" "200 more health." :traits (:vigour 200))
(defloot quilted-coat :coat :common "Quilted coat" "Take 15% less damage." :from (squire) :traits (:shell 15))
(defloot lead-lining :coat :fine "Lead-lined coat" "450 more health, but you walk slowly." :from (bearer) :traits (:vigour 450 :walk -20))
(defloot hair-shirt :coat :fine "Hair shirt" "Whoever you guard against takes 30 damage." :from (squire sentry) :traits (:thorns 30))
(defloot funeral-coat :coat :common "Funeral coat" "Recover 70 health after each room." :from (mourner) :traits (:mend 70))
(defloot shroud-wings :coat :relic "The Locust's shroud" "Air attacks do 60% more and dashes carry further." :from (locust) :traits (:dash 25)
  :changes ((:airs :damage (pct 160))))
;;; Gloves
(defloot thin-gloves :gloves :common "Pickpocket's gloves" "Light attacks start and finish sooner." :changes ((:lights :startup (- 2) :recovery (- 4))))
(defloot dusters :gloves :common "Coffin-nail knuckles" "Light attacks do 50% more." :from (mourner) :changes ((:lights :damage (pct 150))))
(defloot digger-gloves :gloves :common "Digger's gloves" "Heavy attacks do 30% more." :from (bearer) :changes ((:heavies :damage (pct 130))))
(defloot wraps :gloves :fine "Wrestler's wraps" "Throws reach further and do 70% more." :from (bearer) :changes ((:throws :reach (+ 300) :damage (pct 170))))
(defloot hooked-gloves :gloves :fine "Hooked gloves" "Light attacks pull instead of push, and stagger longer." :from (locust) :changes ((:lights :push (pct 0) :hitstun (+ 6))))
(defloot glass-hands :gloves :relic "Glass hands" "Everything does 50% more. You have 200 less health." :from (fencer) :traits (:vigour -200)
  :changes ((:strikes :damage (pct 150)) (:throws :damage (pct 150))))
;;; Boots
(defloot tiptoes :boots :common "Tiptoes" "Walk 35% faster." :traits (:walk 35))
(defloot hobnails :boots :common "Hobnailed boots" "Low attacks do 50% more." :from (hound) :changes ((:lows :damage (pct 150))))
(defloot springheels :boots :fine "Springheels" "Air attacks do 40% more and start sooner." :from (locust) :changes ((:airs :damage (pct 140) :startup (- 4))))
(defloot running-boots :boots :common "Running boots" "Dash further, and hit 50% harder out of a dash." :from (hound) :traits (:dash 30 :rush 50))
(defloot mud-boots :boots :fine "Mud-caked boots" "Heavy attacks step in further." :from (squire) :changes ((:heavy :step (+ 500)) (:low-heavy :step (+ 500))))
;;; Charms, which add up
(defloot black-candle :charm :fine "Black candle" "50% more damage while you are nearly dead." :traits (:grudge 50))
(defloot dog-tooth :charm :common "Dog's tooth" "Your blows bleed for 14 more." :from (hound) :traits (:bleed 14))
(defloot leech-jar :charm :fine "Jar of leeches" "Recover 8% of the damage you do." :traits (:leech 8))
(defloot hand-bell :charm :common "Hand bell" "60% more to anyone about to strike." :from (fencer) :traits (:ambush 60))
(defloot eye-coins :charm :common "Coins for the eyes" "40% more to anyone unhurt." :from (mourner) :traits (:opener 40))
(defloot blood-thimble :charm :common "Thimble of blood" "Recover 14 health for each one you fell." :from (mourner) :traits (:thirst 14))
(defloot grave-gas :charm :fine "Grave gas" "Those you fell burst, and hurt whoever is near." :from (bearer) :traits (:burst 60))
(defloot dominoes :charm :common "Bone dominoes" "Bodies you send flying knock others down." :from (mourner bearer) :traits (:domino 1))
(defloot rosary :charm :common "Rosary" "Long combos keep more of their strength." :from (squire) :traits (:chain 15))
(defloot cracked-mirror :charm :fine "Cracked mirror" "A parry makes you hit 60% harder for two seconds." :from (fencer) :traits (:wrath 60))
(defloot warm-milk :charm :common "Warm milk" "Recover 40 health for each parry." :traits (:mercy 40))
(defloot long-nail :charm :common "Long nail" "Everything reaches a little further." :from (squire) :changes ((:strikes :reach (+ 150))))
(defloot whetstone :charm :common "Whetstone" "Specials do 25% more." :changes ((:specials :damage (pct 125))))
(defloot hourglass :charm :fine "Cracked hourglass" "Specials finish sooner." :from (fencer) :changes ((:specials :recovery (- 14))))
(defloot parish-roll :charm :common "Parish roll" "15% more for each enemy beyond the first." :from (mourner hound) :traits (:crowd 15))
(defloot church-lead :charm :common "Church lead" "Hits stagger longer." :from (sentry) :changes ((:strikes :hitstun (+ 7) :blockstun (+ 4))))
(defloot rabbit-foot :charm :relic "Rabbit's foot" "One more to choose from, and 15% more damage to the unhurt." :traits (:luck 1 :opener 15))

(defun offer-weight (gear here depth)
  "How likely GEAR is after a room where those in HERE fell. DEPTH counts tombs from 0."
  (* (ecase (gear-rarity gear) (:common 60) (:fine (+ 26 (* 12 depth))) (:relic (+ 6 (* 9 depth))))
     (cond ((intersection here (gear-from gear)) 3)
           ;; Nobody can leave you a move they never had.
           ((eq :move (gear-slot gear)) 0) (t 1))))
