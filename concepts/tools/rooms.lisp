;;;; Three tombs, each with the same fight in it.
(in-package :study)

;;; Stonework
(defun column (x y wide tall tex c &key (sides 10) (flute 0.07) (base t) cap-colour (from 0))
  (let ((w wide) (cc (or cap-colour c)))
    (when base
      (slab (- x (* 1.5 w)) (+ x (* 1.5 w)) (- y (* 1.5 w)) (+ y (* 1.5 w)) from (+ from (* .6 w)) *stone* cc)
      (tube `((,x ,y ,(+ from (* .6 w)) ,(* 1.4 w)) (,x ,y ,(+ from (* .85 w)) ,(* 1.42 w)) (,x ,y ,(+ from (* 1.1 w)) ,(* 1.08 w))) *stone* cc :sides sides :cap nil))
    (tube (loop with n = (max 2 (ceiling (- tall from) 900)) for i to n collect (list x y (mix from tall (/ i (f n))) w))
          tex c :sides (* 2 sides) :us 192 :vs (* 64 (/ (- tall from) 1500.0)) :cap nil :shape (lambda (a n) (declare (ignore n)) (+ 1 (* flute (cos (* sides a))))))
    (tube `((,x ,y ,(- tall (* .3 w)) ,(* 1.05 w)) (,x ,y ,(+ tall (* .5 w)) ,(* 1.3 w)) (,x ,y ,(+ tall w) ,(* 1.75 w)) (,x ,y ,(+ tall (* 1.3 w)) ,(* 1.75 w))) *carved* cc :sides sides)))
(defun pointed (x0 x1 z rise n)
  "Places along a pointed arch."
  (loop for i to n for u = (/ i (f n)) for side = (abs (- (* 2 u) 1))
        collect (list (mix x0 x1 u) (+ z (* rise (sqrt (max 0 (- 1 (expt side 1.8)))) (- 1 (* .12 side)))))))
(defun arch (x0 x1 y z rise top deep tex c &key (n 12) rib)
  "A wall from an arch up to TOP, with its underside, and a rib if asked."
  (let ((line (pointed x0 x1 z rise n)))
    (flet ((strip (y* a b) (sheet (coerce (loop for j to 4 collect (coerce (loop for (x h) in line collect (v x y* (mix (funcall a h) (funcall b h) (/ j 4.0)))) 'vector)) 'vector)
                                  tex c :flat (v 0 1 0) :us (* 64 (/ (abs (- x1 x0)) 1400.0)) :vs (* 64 (/ (- top z) 1400.0)))))
      (strip y #'identity (constantly top))
      (sheet (vector (coerce (loop for (x h) in line collect (v x y h)) 'vector) (coerce (loop for (x h) in line collect (v x (- y deep) h)) 'vector)) *stone* (shade c .8)
             :centres (make-array 2 :initial-element (v (/ (+ x0 x1) 2) y (+ z (* 4 rise)))) :us 256)
      (when rib
        (sheet (coerce (loop for (out up) in '((0 -90) (110 -60) (110 60) (0 90)) collect (coerce (loop for (x h) in line collect (v (+ x (* (/ up 90) (- 0 (signum (- x (/ (+ x0 x1) 2)))) -40)) (+ y out) (+ h up))) 'vector)) 'vector)
               *stone* rib :us 256)))))
(defun floor-of (tex c &key (from -16000) (to 5200) (wide 13000) (scale 2000) (mode :solid) (alpha 256) (z 0))
  (plane (v (- wide) from z) (v (* 2 wide) 0 0) (v 0 (- to from) 0) tex c :cell 600 :scale scale :mode mode :alpha alpha :out (v 0 0 -90000)))
(defun candle (x y z tall &key (lit t) (seed 0) (c '(236 218 180)) (big 1))
  (tube `((,x ,y ,z ,(* big 36)) (,x ,y ,(+ z tall) ,(* big 30))) *plain* c :sides 5 :glow (if lit .3 0))
  (when lit
    (let ((flick (+ 1 (* .14 (wave 3 (noise seed 1))) (* .1 (wave 5 (noise seed 2))))) (p (v (+ x (* 6 (wave 2 (noise seed 3)))) y (+ z tall (* big 75)))))
      (light-sprite *flame* p (* big 190 flick) '(255 205 120)) (light-sprite *halo* p (* big 620 flick) '(150 84 34)))))
(defun shadows (x-you x-it coat effigy heave)
  "Find where the fighters' shadows fall. Draw the ground first."
  (clear *mask*) (let ((*mode* :shadow)) (swordsman x-you coat) (rival x-it effigy :heave heave)))
(defun heaving () (wave 1 .1))

(defmacro picture ((&key (height 1330) (up 330) (dist 8000) (width .78) (x 0) mist) &body body)
  `(progn (clear *s*) (clear *mask*) (set-fog *mask* 0 0 0 90000 90000)
          (look *s* ,x ,dist (- ,height ,up) ,x 0 ,height :width ,width) (look *mask* ,x ,dist (- ,height ,up) ,x 0 ,height :width ,width)
          (destructuring-bind (rgb start depth) ,mist (set-fog *s* (first rgb) (second rgb) (third rgb) start depth))
          ,@body))
(defparameter *you* -1420) (defparameter *it* 1330)

;;; 1. Reliquary. Candles, bone, tarnished gold, deep red.
(defun reliquary ()
  (let* ((coat (make-coat :cloth '(118 108 168) :lining '(150 34 44) :scarf '(206 34 42) :metal '(190 176 168) :leather '(92 62 50) :skin '(236 200 172) :blade '(244 246 255) :lantern '(255 196 96)))
         (it (make-effigy :stone '(206 190 162) :dark '(96 78 74) :trim '(220 160 62) :cloth '(170 28 36) :face '(250 236 208) :heart '(255 122 40) :edge '(255 250 236)))
         (wall '(98 62 56)) (bone '(196 172 134)) (gold '(214 150 60)) (heave (heaving)) (flick (+ 1 (* .07 (wave 3)) (* .05 (wave 5 .3)))))
    (picture (:mist '((20 7 14) 9500 17000))
      (backdrop '((0 . (12 4 10)) (1 . (26 8 14))))
      (let ((*sky* '(.13 .08 .13)) (*ground* '(.2 .1 .08)) (*sun* (unit (v -.35 -.55 1)))
            (*lights* (list (list (v 0 -9000 3000) (shade '(1.9 1.05 .5) flick) 9500) (list (v -4300 -2300 1500) (shade '(1.5 .8 .36) flick) 5600) (list (v 4300 -2300 1500) (shade '(1.5 .8 .36) (- 2 flick)) 5600)
                            (list (v 0 2600 3600) '(.5 .34 .28) 7000) (list (v (- *you* 100) 500 850) '(1.2 .85 .45) 2100))))
        (floor-of *checks* '(150 92 80) :scale 2100)
        (shadows *you* *it* coat it heave) (cast-shadows '(.36 .3 .36))
        ;; A strip of carpet leads to the altar.
        (plane (v -1150 -9500 28) (v 2300 0 0) (v 0 8300 0) *brocade* '(140 22 30) :cell 900 :scale 2300 :out (v 0 0 -90000))
        ;; Nave
        (loop for y in '(-3400 -6800 -10200) do
          (dolist (s '(-1 1))
            (column (* s 3150) y 330 4300 *stone* bone :cap-colour gold :flute .1)
            (column (* s 7400) y 330 4300 *stone* bone :cap-colour gold :flute .1)
            (if (= s 1) (arch 3150 7400 y 4700 1900 9000 420 *blocks* wall :rib bone) (arch -7400 -3150 y 4700 1900 9000 420 *blocks* wall :rib bone)))
          (arch -3150 3150 y 4700 2700 9500 420 *blocks* wall :rib gold))
        ;; Somebody's bones, neatly shelved
        (plane (v -9500 -7600 0) (v 6200 0 0) (v 0 0 7000) *blocks* (shade wall .8)) (plane (v 3300 -7600 0) (v 6200 0 0) (v 0 0 7000) *blocks* (shade wall .8))
        (dolist (s '(-1 1)) (dotimes (row 5) (dotimes (i 9)
          (ball (* s (+ 3850 (* 330 i))) -7440 (+ 700 (* 620 row) (* 40 (noise i row))) 118 110 140 *stone* (shade bone (+ .7 (* .4 (noise i row 4)))) :sides 6 :rings 4)
          (when (zerop i) (slab (min (* s 3600) (* s 6900)) (max (* s 3600) (* s 6900)) -7600 -7300 (+ 480 (* 620 row)) (+ 550 (* 620 row)) *stone* bone)))))
        ;; The altar and the burst of gold behind it
        (plane (v -9000 -12600 0) (v 18000 0 0) (v 0 0 11000) *blocks* (shade wall .9))
        (slab -1900 1900 -12000 -10600 0 330 *stone* bone) (slab -1500 1500 -11800 -10900 330 1250 *carved* bone) (slab -1650 1650 -11850 -10850 1250 1370 *bands* gold)
        (dotimes (i 28)
          (let* ((a (* +tau+ (/ i 28.0))) (r (if (evenp i) 2100 1500)) (c (cos a)) (s (sin a)) (y -12300) (z 4000))
            (sheet (vector (vector (v (+ (* 620 c) (* 78 s)) y (+ z (* 620 s) (* -78 c))) (v (- (* 620 c) (* 78 s)) y (+ z (* 620 s) (* 78 c)))) (vector (v (* r c) (+ y 90) (+ z (* r s))) (v (* r c) (+ y 90) (+ z (* r s)))))
                   *plain* gold :flat (unit (v (* .6 c) .8 (* .6 s))))))
        (let ((*glow* .3)) (sheet (coerce (loop for r in '(640 560 430) for y in '(-12250 -12130 -12180) collect (coerce (loop for i below 20 for a = (* +tau+ (/ i 20.0)) collect (v (* r (cos a)) y (+ 4000 (* r (sin a))))) 'vector)) 'vector) *stone* gold :wrap t))
        (ball 0 -12150 4000 60 400 400 *stone* '(120 20 26) :sides 10)
        (light-sprite *halo* (v 0 -11900 4000) (* 7200 flick) '(120 62 24) :bias 0)
        ;; Banners
        (dolist (x '(-4600 4600 -6000 6000)) 
          (sheet (coerce (loop for j to 8 for n = (/ j 8.0) collect (coerce (loop for i to 4 collect (v (+ x (* 210 (- i 2))) (- -3000 (* 90 (sin (+ i (* 5 n) (* .5 (wave 1 n)))))) (- 5400 (* 3300 n) (* (if (= i 2) 330 (if (member i '(1 3)) 170 0)) (expt n 8))))) 'vector)) 'vector) *brocade* '(150 24 32) :vs 256))
        ;; Candles in drifts
        (dolist (s '(-1 1))
          (dotimes (i 11)
            (let* ((x (* s (+ 3350 (* 1500 (noise i 1 s))))) (y (- -2100 (* 1100 (noise i 2 s)))) (step (* 150 (floor (* 4 (noise i 5 s))))))
              (when (plusp step) (slab (- x 90) (+ x 90) (- y 90) (+ y 90) 0 step *stone* (shade bone .7)))
              (candle x y step (+ 120 (* 260 (noise i 3 s))) :seed (+ i (* 40 s))))))
        (dotimes (i 9) (candle (* 330 (- i 4)) -11000 1370 (+ 160 (* 200 (noise i 8))) :seed i :big 1.6))
        ;; Chandelier
        (let ((n 10) (z 3500) (sw (* 26 (wave 1 .2))))
          (tube `((,sw -5200 ,z 40) (0 -5200 9000 40)) *bands* gold :sides 4)
          (dotimes (i n) (let ((a (* +tau+ (/ i n))) (b (* +tau+ (/ (1+ i) n))))
            (tube `((,(+ sw (* 900 (cos a))) ,(+ -5200 (* 900 (sin a))) ,z 45) (,(+ sw (* 900 (cos b))) ,(+ -5200 (* 900 (sin b))) ,z 45)) *plain* gold :sides 4 :cap nil)
            (candle (+ sw (* 900 (cos a))) (+ -5200 (* 900 (sin a))) z 190 :seed (+ 70 i)))))
        ;; Fighters
        (let ((*rim* '(1.0 .55 .3)) (*lift* .1)
              (*lights* (list* (list (v .1 .75 .65) '(.80 .66 .58)) *lights*)))
          (swordsman *you* coat :breath (wave 1))
          (rival *it* it :heave heave
                  :dress (lambda (h g way) (declare (ignorable g way))
                           ;; It wears the candles people lit for it.
                           (loop for (x y z tall) in '((-60 540 2130 150) (60 640 2110 100) (-160 480 2120 210) (30 -540 2090 130) (110 -600 2060 180) (150 170 2320 120) (110 60 2350 190) (60 150 2250 90) (120 -40 2310 130)) for i from 0
                                 do (in-place (x y (+ z h)) (tube `((0 0 0 40) (0 0 ,tall 32)) *plain* '(244 226 188) :sides 5 :glow .35)
                                      (let ((p (at (v 0 0 (+ tall 70)))) (k (+ 1 (* .15 (wave 4 (noise i 9)))))) (light-sprite *flame* p (* 170 k) '(255 210 130)) (light-sprite *halo* p (* 480 k) '(130 74 30)))
                                      (tube `((38 10 20 16) (60 14 -60 14) (72 14 -190 7)) *plain* '(244 226 188) :sides 4 :glow .2))))))
        ;; Motes
        (dotimes (i 40) (light-sprite *halo* (v (* 6000 (- (noise i 1 90) .5)) (- 1200 (* 6000 (noise i 2 90))) (mod (+ (* 3600 (noise i 3 90)) (* 900 *time* (if (evenp i) 1 0))) 3600)) 70 '(190 120 60)))
        ;; Near columns frame the fight
        (let ((*lights* ()) (*sky* '(.10 .05 .08)) (*ground* '(.08 .04 .05))) (dolist (x '(-2900 2900)) (column x 3700 260 6000 *stone* bone)))))))

;;; 2. Drowned. Wet stone, teal shadow, daylight from a long way up.
(defun drowned ()
  (let* ((coat (make-coat :cloth '(92 84 74) :lining '(54 62 66) :scarf '(232 140 40) :metal '(176 186 186) :leather '(98 72 54) :skin '(232 204 178) :blade '(236 255 250) :lantern '(255 188 84)))
         (it (make-effigy :stone '(136 172 158) :dark '(56 84 84) :trim '(96 146 122) :cloth '(44 92 84) :face '(214 236 220) :heart '(90 255 214) :edge '(236 255 250)))
         (rock '(98 124 122)) (heave (heaving)))
    (picture (:mist '((24 66 74) 8500 15500))
      (backdrop '((0 . (34 84 90)) (.55 . (22 62 70)) (1 . (10 34 42))))
      (let* ((*sky* '(.26 .42 .44)) (*ground* '(.07 .15 .17)) (*sun* (unit (v .5 -.3 1)))
             (*lights* (list (list (v -900 -8500 6500) '(1.0 1.35 1.2) 8500) (list (v 3600 -4200 4800) '(.6 .9 .8) 5200) (list (v (- *you* 100) 500 850) '(1.3 .78 .3) 2300) (list (v (- *it* 500) 500 1600) '(.1 .5 .42) 1900))))
        (flet ((hall ()
                 ;; A giant nobody has moved since the flood
                 (in-place (-700 -11200 -500 :yaw 1.35 :pitch .06 :scale 5.0)
                   (tube '((0 0 -100 420 560) (30 0 260 400 520) (40 0 560 280 420) (30 0 700 160 220) (40 0 800 130 140)) *carved* '(120 146 138) :sides 12 :us 128 :shape (lambda (a n) (declare (ignore n)) (+ 1 (* .05 (cos (* 9 a))))))
                   (tube '((60 0 790 80 80) (80 0 860 140 125) (75 0 990 160 145) (50 0 1090 130 125) (30 0 1140 40 40)) *stone* '(150 178 166) :sides 10)
                   (dolist (s '(-55 55)) (tube `((210 ,(- s 36) 990 10 14) (226 ,s 980 12 22) (208 ,(+ s 36) 990 10 14)) *plain* '(48 70 70) :front '(0 0 1) :sides 4))
                   (tube '((225 0 1000 14 16) (252 0 930 20 24) (225 0 905 8 16)) *stone* '(150 178 166) :sides 5) (tube '((212 -40 868 8 10) (222 0 862 10 12) (212 40 868 8 10)) *plain* '(48 70 70) :front '(0 0 1) :sides 4)
                   (tube '((40 0 960 200 190) (20 0 1100 190 180) (0 0 1230 210 200)) *bands* '(110 136 116) :sides 12 :cap nil :shape (lambda (a n) (declare (ignore n)) (if (< (abs (- (mod (+ a 3.14159) +tau+) 3.14159)) .8) .3 1)))
                   (dolist (s '(-1 1)) (tube `((40 ,(* s 470) 560 130) (180 ,(* s 520) 300 110) (330 ,(* s 300) 130 100) (400 ,(* s 60) 200 80)) *stone* '(124 150 142) :sides 7)))
                 ;; Walls and square piers
                 (plane (v -11000 -14500 -200) (v 22000 0 0) (v 0 0 12000) *blocks* rock :scale 2600)
                 (loop for (x y w tall) in '((-4300 -3300 620 9000) (4500 -3300 620 9000) (-6200 -7000 700 9000) (5600 -7600 700 9000)) do
                   (slab (- x w) (+ x w) (- y w) (+ y w) -200 tall *blocks* rock :scale 1900) (slab (- x w 170) (+ x w 170) (- y w 170) (+ y w 170) -200 420 *stone* rock :in 60)
                   (slab (- x w 130) (+ x w 130) (- y w 130) (+ y w 130) 3700 4050 *carved* rock))
                 ;; One that did not hold
                 (in-place (2350 -5200 250 :yaw -.35 :pitch .1) (slab -1900 1500 -480 480 -480 480 *blocks* (shade rock 1.05) :scale 1600))
                 (in-place (4100 -4700 200 :yaw .5 :pitch -.3) (slab -500 500 -450 450 -400 450 *blocks* rock :scale 1500))
                 (loop for i below 12 do (in-place ((- (* 11000 (noise i 1 50)) 5500) (- -1900 (* 3600 (noise i 2 50))) 30 :yaw (* 3 (noise i 3 50)) :pitch (* .4 (noise i 4 50)))
                                           (let ((q (+ 110 (* 190 (noise i 5 50))))) (slab (- q) q (- q) q (- q) (* .7 q) *stone* rock))))
                 ;; Weed hangs off everything.
                 (loop for i below 16 for x = (+ (if (evenp i) -4900 3950) (* 1200 (noise i 1 51))) for long = (+ 700 (* 1500 (noise i 2 51)))
                       do (ribbon (loop for j to 5 collect (list (+ x (* 60 (/ j 5.0) (wave 1 (noise i j)))) -2500 (- 3850 (* long (/ j 5.0))))) (lambda (n) (v (mix 130 16 n) 0 0)) *cloth* '(58 104 76)))
                 (loop for (w c) in '((900 (60 110 104)) (520 (120 190 180))) do (sheet (coerce (loop for j to 8 for n = (/ j 8.0) collect (vector (v (- -3000 (* w .5 (+ .55 (* .45 n)))) -8200 (mix 9000 -100 n)) (v (+ -3000 (* w .5 (+ .55 (* .45 n)))) -8200 (mix 9000 -100 n)))) 'vector) *fall* c :mode :add :flat (v 0 1 0) :vs 256 :v0 (* -128 *time*))))
               (fighters ()
                 (let ((*rim* '(.55 1.0 .92)) (*lift* .1) (*lights* (list* (list (v .15 .7 .72) '(.66 .76 .72)) *lights*)))
                   (swordsman *you* coat :breath (wave 1))
                   (rival *it* it :heave heave
                           :dress (lambda (h g way)
                                    ;; Weed on the blade and shoulders, and barnacles where it stood still
                                    (loop for i below 9 for p = (v+ (v+ g (v* way (+ 60 (* 125 i)))) '(20 60 60)) for long = (+ 260 (* 420 (noise i 1 60)))
                                          do (ribbon (loop for j to 4 collect (list (+ (first p) (* 40 (/ j 4) (wave 1 (noise i j)))) (+ (second p) 30) (- (third p) (* long (/ j 4.0))))) (lambda (n) (v (mix 90 14 n) 10 0)) *cloth* '(66 124 84)))
                                    (loop for i below 9 for x = (- (* 62 i) 260) for long = (+ 260 (* 380 (noise i 2 60)))
                                          do (ribbon (list (list x 680 (+ 2040 h)) (list x (+ 850 (* 20 (wave 1 (noise i 3)))) (+ 1880 h)) (list (+ x (* 30 (wave 1 (noise i 5)))) 860 (+ 1880 h (- long)))) (lambda (n) (v (mix 84 12 n) 0 0)) *cloth* '(58 112 78)))
                                    (loop for i below 14 do (ball (+ 40 (* 330 (cos (* .55 i)))) (+ 380 (* 60 (noise i 4 60))) (+ 1250 h (* 45 i)) 46 46 40 *plain* '(200 214 196) :sides 5 :rings 3)))))))
          (in-place (0 0 0) (let ((*mode* :mirror)) (hall) (fighters)))
          ;; Shallow water over tiles
          (floor-of *tiles* '(28 82 88) :mode :mix :alpha 150 :scale 1900)
          (shadows *you* *it* coat it heave) (cast-shadows '(.62 .66 .7))
          ;; Rings where something stands in it
          (loop for (x y) in (list (list (- *you* 520) 0) (list (+ *you* 260) 60) (list (+ *it* 200) 200) (list (- *it* 480) -200)) for k from 0 do
            (dotimes (i 3)
              (let* ((n (mod (+ *time* (/ i 3.0) (* .2 k)) 1)) (r (+ 160 (* 620 n))))
                (sheet (coerce (loop for q in (list r (+ r 34)) collect (coerce (loop for j below 20 for a = (* +tau+ (/ j 20.0)) collect (v (+ x (* q (cos a))) (+ y (* q (sin a))) 8)) 'vector)) 'vector) *veil* (shade '(150 225 215) (* .55 (- 1 n))) :wrap t :mode :add :flat (v 0 0 1)))))
          (hall) (fighters))
        ;; Daylight
        (loop for (x y w lean a) in '((-1500 -6800 1500 1700 .55) (700 -7600 1100 1500 .5) (3300 -5200 1000 1300 .5) (-3700 -5000 800 1200 .4) (1300 -1700 900 1100 .22))
              do (let ((c (shade '(120 190 176) (* a (+ 1 (* .12 (wave 1 (noise w 1)))))))) (sheet (vector (vector (v x y 8500) (v (+ x w) y 8500)) (vector (v (- x (* .4 lean)) y 4000) (v (+ x w (* -.2 lean)) y 4000)) (vector (v (- x lean) y 0) (v (+ x w (* -.6 lean)) y 0))) *shaft*
                       (lambda (u n p) (declare (ignore u p)) (shade c (- 1 (* .85 n)))) :mode :add :flat (v 0 0 1))))
        (dotimes (i 46) (light-sprite *halo* (v (* 7000 (- (noise i 1 91) .5)) (- 1000 (* 6000 (noise i 2 91))) (+ (* 3400 (noise i 3 91)) (* 60 (wave 1 (noise i 4 91))))) 60 '(100 170 156)))
        ;; Drips
        (dotimes (i 7) (let* ((n (mod (+ *time* (noise i 1 92)) 1)) (x (- (* 6400 (noise i 2 92)) 3200)) (z (- 3400 (* 3400 n n)))) (ribbon (list (list x 900 z) (list x 900 (+ z 130))) (v 13 0 0) *plain* '(200 250 240))))
        (let ((*lights* ()) (*sky* '(.05 .11 .13)) (*ground* '(.03 .06 .08))) 
          (slab -3700 -2700 3300 4200 -200 6000 *blocks* rock) (slab 2750 3700 3300 4200 -200 6000 *blocks* rock))))))

;;; 3. Last light. The roof went long ago and nobody is coming to fix it.
(defun last-light ()
  (let* ((coat (make-coat :cloth '(58 66 116) :lining '(150 60 60) :scarf '(248 232 214) :metal '(170 160 178) :leather '(98 64 60) :skin '(248 206 176) :blade '(255 250 240) :lantern '(255 176 90)))
         (it (make-effigy :stone '(182 158 160) :dark '(92 70 90) :trim '(176 96 62) :cloth '(120 40 56) :face '(255 232 210) :heart '(255 150 50) :edge '(255 246 224)))
         (rock '(148 112 118)) (heave (heaving)) (reds '((236 92 40) (250 150 50) (206 50 40) (255 190 80))))
    (labels ((leaf (p a b s c) (let* ((i (v (* s (cos a)) (* s .5 (sin b)) (* s (sin a)))) (j (v (* s -.7 (sin a) (cos b)) (* s .8 (sin b)) (* s .7 (cos a)))))
                                 (sheet (vector (vector (v- (v- p i) j) (v- (v+ p i) j)) (vector (v+ (v- p i) j) (v+ (v+ p i) j))) *leaf* c)))
             (branch (p way long thick depth seed)
               (let* ((bend (v (- (noise seed 1 depth) .5) (* .6 (- (noise seed 2 depth) .5)) (* .5 (noise seed 3 depth)))) (mid (v+ p (v* way (* .5 long)))) (end (v+ mid (v* (unit (v+ way (v* bend .9))) (* .5 long)))))
                 (tube (list (append p (list thick)) (append mid (list (* .8 thick))) (append end (list (* .55 thick)))) *cloth* '(74 46 58) :sides 5 :cap nil)
                 (if (zerop depth)
                     (dotimes (i 15) (leaf (v+ end (v (* long 1.9 (- (noise seed i 1) .5)) (* long 1.2 (- (noise seed i 2) .5)) (* long 1.2 (- (noise seed i 3) .45)))) (* 6 (noise seed i 4)) (+ (* 6 (noise seed i 5)) (* .4 (wave 1 (noise seed i 6)))) (* long .24) (nth (mod (+ i seed) 4) reds)))
                     (dotimes (i 3) (branch end (unit (v+ way (v (* 2.0 (- (noise seed i 7) .5)) (* 1.2 (- (noise seed i 8) .5)) (* .5 (noise seed i 9))))) (* .72 long) (* .55 thick) (1- depth) (+ (* 7 seed) i 1)))))))
      (picture (:mist '((226 122 88) 9000 34000))
        (backdrop '((0 . (62 44 98)) (.22 . (128 64 112)) (.42 . (222 104 88)) (.56 . (255 176 92)) (.66 . (255 214 130)) (1 . (255 200 120))))
        (let* ((*sky* '(.52 .36 .56)) (*ground* '(.36 .2 .24)) (*sun* (unit (v -.32 -.95 .62)))
               (*lights* (list (list (unit (v -.25 -.9 .42)) '(1.15 .62 .28)) (list (v (- *you* 100) 500 850) '(.7 .4 .16) 1700))))
          ;; Sun, clouds and hills
          (set-fog *s* 226 122 88 90000 90000) (let ((c (v 1160 -30000 2300))) (light-sprite *halo* c 19000 '(190 92 40) :bias 0) (light-sprite *orb* c 3500 '(255 240 190) :mode :mix :alpha 256 :bias 0))
          (set-fog *s* 226 122 88 90000 90000)
          (loop for (x z w tall) in '((-9000 10500 9000 330) (4500 8800 11000 420) (9000 12600 9000 380) (-3500 7000 7000 210) (3000 5400 5200 160) (-12000 7600 8000 260)) for i from 0
                do (plane (v (- (+ x (* 160 (wave 1 (* .1 i)))) (/ w 2)) -29500 z) (v w 0 0) (v 0 0 tall) *ribbon* (if (< z 7500) '(255 150 96) '(206 92 110)) :mode :mix :alpha 170 :cell 30000 :scale w))
          (loop for (y base amp c k) in '((-29000 2700 2700 (190 88 92) 1) (-26000 1500 2000 (142 62 86) 2) (-22000 700 1500 (96 44 74) 3))
                do (let ((*lights* ()) (*sky* '(1 1 1)) (*ground* '(1 1 1)))
                     (sheet (vector (coerce (loop for i to 40 for u = (/ i 40.0) collect (v (- (* 32000 u) 16000) y (+ base (* amp (+ (* .5 (sin (+ (* 7 u) k))) (* .3 (sin (+ (* 17 u) (* 2 k)))) (* .28 (noise i k 70))))))) 'vector)
                                    (coerce (loop for i to 40 for u = (/ i 40.0) collect (v (- (* 32000 u) 16000) y -4000)) 'vector)) *plain* c :flat (v 0 1 0))))
          (set-fog *s* 236 130 92 9500 40000)
          (floor-of *tiles* '(176 126 122) :from -9500 :scale 2300 :wide 11000)
          (shadows *you* *it* coat it heave) (cast-shadows '(.44 .38 .58))
          ;; What is left of the hall
          (plane (v -11000 -9500 -900) (v 22000 0 0) (v 0 0 900) *blocks* rock)
          (loop for (x tall) in '((-6300 3000) (-3700 5200) (2500 4300) (5000 5200) (7700 2300))
                do (column x -8600 360 tall *stone* rock :flute .09))
          (loop for (x tall) in '((-3500 6000) (4300 1500)) do (column x -3300 400 tall *stone* rock :flute .1))
          (arch -9500 -3700 -8400 5700 1500 8200 420 *blocks* rock) (arch 5000 10500 -8400 5700 1500 8200 420 *blocks* rock)
          (in-place (3300 -4700 330 :yaw .2 :pitch .03) (tube '((-1300 0 0 340) (0 0 0 340) (1300 0 0 340)) *stone* rock :sides 16 :front '(0 0 1) :us 192 :shape (lambda (a n) (declare (ignore n)) (+ 1 (* .1 (cos (* 8 a)))))))
          (loop for i below 16 do (in-place ((- (* 10000 (noise i 1 52)) 5000) (- -1800 (* 5000 (noise i 2 52))) 40 :yaw (* 3 (noise i 3 52)) :pitch (* .5 (noise i 4 52))) (let ((q (+ 80 (* 170 (noise i 5 52))))) (slab (- q) q (- q) q (- q) (* .7 q) *stone* rock))))
          ;; Grass has the floor now.
          (loop for i below 620 for k = (floor i 9) for x = (+ (- (* 11000 (noise k 1 53)) 5500) (* 330 (- (noise i 7 53) .5))) for y = (+ (- 1900 (* 9500 (noise k 2 53))) (* 200 (- (noise i 8 53) .5))) for tall = (+ 70 (* 190 (noise i 3 53)))
                unless (< -900 y 700) do (let ((sway (+ (* 130 (- (noise i 9 53) .3)) (* 34 (wave 1 (+ (/ x 4000) (* .2 (noise i 4 53)))))))) (sheet (vector (vector (v (- x 15) y 0) (v (+ x 15) y 0)) (vector (v (+ x sway -6) y tall) (v (+ x sway 6) y tall))) *plain* (nth (mod i 3) '((196 128 76) (232 164 84) (150 96 78))))))
          (branch (v 3500 -6200 -100) (unit (v -.28 .1 1)) 2300 330 3 5)
          ;; Fallen leaves
          (loop for i below 190 do (let ((x (- (* 10500 (noise i 1 54)) 5000)) (y (- 1700 (* 8500 (noise i 2 54)))) (s (+ 45 (* 45 (noise i 3 54)))) (a (* 6 (noise i 4 54))))
            (let ((p (v x y 10)) (d (v (* s (cos a)) (* s (sin a)) 0)) (e (v (* s -.7 (sin a)) (* s .7 (cos a)) 0))) (sheet (vector (vector (v- (v- p d) e) (v- (v+ p d) e)) (vector (v+ (v- p d) e) (v+ (v+ p d) e))) *leaf* (nth (mod i 4) reds)))))
          (let ((*rim* '(1.5 .85 .42)) (*lift* .1) (*lights* (list* (list (v .2 .75 .55) '(.50 .42 .56)) *lights*)))
            (swordsman *you* coat :breath (wave 1))
            (rival *it* it :heave heave
                    :dress (lambda (h g way) (declare (ignore g way))
                             ;; A tree took root in it while it slept.
                             (flet ((spray (x y z way long seed) (let ((p (at (v x y (+ z h)))) (*rim* '(.8 .4 .2))) (let ((*place* nil)) (branch p (unit way) long 48 1 seed)))))
                               (spray 0 560 2130 (v .5 .1 1) 430 3) (spray -40 -480 2080 (v -.4 -.1 1) 380 8) (spray -260 100 2010 (v .9 0 .8) 400 12))
                             (loop for (pts) in '((((200 560 2060) (420 480 1880) (440 420 1640) (330 440 1440) (400 400 1200))) (((-120 700 2050) (-60 820 1800) (60 640 1600) (-20 560 1380))))
                                   do (tube (loop for (x y z) in pts for r in '(46 40 34 26 14) collect (list x y (+ z h) r)) *cloth* '(96 58 58) :sides 5)))))
          ;; Leaves in the air
          (loop for i below 62 for n = (mod (+ *time* (noise i 1 55)) 1) for z0 = (noise i 2 55)
                do (leaf (v (- 4600 (* 9200 n)) (- 1500 (* 5200 (noise i 3 55))) (+ 100 (* 3300 (mod (+ z0 (* -1 n (if (evenp i) 1 0))) 1)) (* 120 (wave 2 (noise i 4 55)))))
                         (+ (* +tau+ *time* (if (evenp i) 1 -1)) (* 6 (noise i 5 55))) (* +tau+ (+ *time* (noise i 6 55))) (+ 42 (* 50 (noise i 7 55))) (nth (mod i 4) reds)))
          (let ((*lights* ()) (*sky* '(.22 .11 .2)) (*ground* '(.16 .08 .14)) ) (column -2950 3700 280 6000 *stone* rock) (slab 2700 3600 3500 4100 0 330 *stone* rock)
            (loop for i below 26 do (let ((x (+ (if (evenp i) -2700 1900) (* 900 (noise i 1 56)))) (tall (+ 200 (* 330 (noise i 2 56))))) (sheet (vector (vector (v (- x 20) 3500 0) (v (+ x 20) 3500 0)) (vector (v (+ x 70 (* 40 (wave 1 (noise i 3 56)))) 3500 tall) (v (+ x 80 (* 40 (wave 1 (noise i 3 56)))) 3500 tall))) *plain* '(120 66 66))))))))))

(defparameter *ribbon* (texture-of (x y) (* 255 (expt (max 0 (- 1 (/ (abs (- y 31.5)) 32))) 1.3))))
(defparameter *studies*
  (append '((reliquary . "reliquary") (drowned . "drowned") (last-light . "last-light"))
          (list (cons (lambda () (let ((*rival* 'locust)) (reliquary))) "locust") (cons (lambda () (let ((*rival* 'fencer)) (last-light))) "fencer"))))
