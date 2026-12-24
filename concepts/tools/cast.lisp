;;;; The two fighters: a grave robber with a lantern, and the Sentry, an effigy
;;;; that got up and brought the lid of its own tomb.
(in-package :study)

(defstruct coat cloth lining scarf metal leather skin blade lantern)
(defun swordsman (x c &key (breath 0))
  (in-place (x 0 0 :yaw 0.42)
    (let* ((b (* 10 breath)) (cloth (coat-cloth c)) (metal (coat-metal c)) (leather (coat-leather c)))
      ;; Legs: weight on the back foot, the other ready to step.
      (flet ((leg (hx hy kx ky kz fx fy)
               (tube `((,hx ,hy 900 125 120) (,(mix hx kx .5) ,(mix hy ky .5) ,(mix 900 kz .5) 112 105) (,kx ,ky ,kz 78 76)) *cloth* leather :sides 7)
               (tube `((,kx ,ky ,(+ kz 45) 84 80) (,(mix kx fx .35) ,(mix ky fy .35) ,(mix kz 90 .35) 92 84) (,(mix kx fx .8) ,(mix ky fy .8) ,(mix kz 90 .8) 62 60) (,fx ,fy 60 64 62)) *bands* metal :sides 7)
               (tube `((,(- fx 85) ,fy 45 45 52) (,(+ fx 50) ,fy 58 55 58) (,(+ fx 215) ,fy 24 22 40)) *iron* metal :front '(0 0 1) :sides 6)
               (ball (+ kx 40) ky (+ kz 20) 62 62 80 *iron* metal :sides 6 :rings 4)))
        (leg -30 120 -170 190 500 -470 200) (leg 40 -110 330 -150 520 350 -160))
      ;; Coat tails, open at the front and pulled back by the wind.
      (flet ((tails (from to hem back colour lift)
               (sheet (coerce (loop for j to 6 for n = (/ j 6.0) collect
                                (coerce (loop for i to 10 for u = (/ i 10.0) for a = (mix from to u)
                                              for r = (+ 165 lift (* 250 (expt n 1.2)) (* 38 n (sin (+ (* 9 a) (* +tau+ *time*)))))
                                              collect (at (v (- (* r (cos a)) (* back n n) (* 46 n n (wave 1 (* 0.4 u))))
                                                             (* r (+ 0.9 (* 0.28 (sin (* 3.14 (min 1 (* 1.6 n)))))) (sin a)) (+ (mix 1120 hem n) (* 60 n (sin (* 13 a))) b))))
                                        'vector)) 'vector)
                      *cloth* colour)))
        (tails 0.75 5.53 330 330 (coat-lining c) -14) (tails 0.72 3.05 350 360 cloth 0) (tails 3.2 5.56 300 420 cloth 0))
      ;; Body
      (tube `((-20 0 ,(+ 880 b) 150 165) (-10 0 ,(+ 1040 b) 138 150) (20 0 ,(+ 1200 b) 165 195) (45 0 ,(+ 1350 b) 172 225) (70 0 ,(+ 1450 b) 110 150) (85 0 ,(+ 1520 b) 62 62)) *cloth* cloth :sides 10)
      (tube `((-12 0 ,(+ 985 b) 158 172) (-8 0 ,(+ 1050 b) 156 170)) *bands* leather :sides 10 :cap nil)
      (in-place (150 40 (+ 1015 b)) (slab -14 14 -42 42 -42 42 *plain* (coat-blade c) :cell 200))
      ;; Sword, held low in both hands and pointing at trouble
      (let* ((hand (list 455 215 (+ 1035 b))) (tip (list 1330 60 (+ 1590 b (* 8 breath)))) (way (unit (v- tip hand)))
             (hilt (v- hand (v* way 190))) (guard (v+ hand (v* way 95))))
        (flet ((arm (sx sy sz ex ey ez hx hy hz)
                 (tube `((,sx ,sy ,sz 92 88) (,(mix sx ex .5) ,(mix sy ey .5) ,(mix sz ez .5) 80 78) (,ex ,ey ,ez 66 64)) *cloth* cloth :sides 7)
                 (tube `((,ex ,ey ,ez 80 78) (,(mix ex hx .3) ,(mix ey hy .3) ,(mix ez hz .3) 84 80) (,(mix ex hx .85) ,(mix ey hy .85) ,(mix ez hz .85) 52 50)) *bands* metal :sides 7)
                 (ball hx hy hz 60 56 58 *iron* leather :sides 6 :rings 4)))
          (arm 70 -215 (+ 1380 b) 330 -250 (+ 1130 b) (first hilt) (+ 20 (second hilt)) (+ 20 (third hilt)))
          (tube (list (append hilt '(24 24)) (append guard '(24 24))) *bands* leather :sides 6)
          (tube (list (append (v- guard '(-60 0 95)) '(20 16)) (append guard '(34 26)) (append (v+ guard '(-60 0 95)) '(20 16))) *iron* (coat-blade c) :sides 6)
          (tube (append (list (append guard '(40 13))) (loop for n in '(.3 .46 .62 .77 .9 1.0) for w in '(43 45 45 41 30 3) collect (append (v+ (v+ hand (v* (v- tip hand) n)) (v* '(30 0 -58) (sin (* 3.1416 n)))) (list w 9))))
                *plain* (coat-blade c) :sides 4 :front '(-0.5 0 1) :glow 0.75)
          (arm 35 225 (+ 1390 b) 130 385 (+ 1110 b) (first hand) (second hand) (third hand)))
        ;; Layered plates on the near shoulder
        (loop for i from 2 downto 0 do
          (ball (+ 28 (* 14 i)) (+ 262 (* 22 i)) (- (+ 1418 b) (* 62 i)) (- 128 (* 10 i)) (- 105 (* 8 i)) 78 *stone* metal :sides 8 :rings 4))
        (light-sprite *glint* (at (v+ hand (v* (v- tip hand) .93))) (+ 330 (* 60 (wave 2))) '(150 150 160)))
      ;; Mantle, scarf and hood
      (tube `((75 0 ,(+ 1545 b) 95 110) (60 0 ,(+ 1480 b) 165 215) (35 0 ,(+ 1390 b) 215 292) (5 0 ,(+ 1270 b) 236 300)) *cloth* cloth :sides 12 :cap nil
            :shape (lambda (a n) (+ 1 (* 0.09 n (sin (* 5 a))))))
      (tube `((80 0 ,(+ 1475 b) 135 142) (95 0 ,(+ 1525 b) 146 146) (98 0 ,(+ 1580 b) 112 112)) *cloth* (coat-scarf c) :sides 9 :cap nil)
      (tube `((150 0 ,(+ 1560 b) 60 62) (160 0 ,(+ 1640 b) 86 78) (140 0 ,(+ 1720 b) 82 80) (110 0 ,(+ 1770 b) 40 40)) *plain* (coat-skin c) :sides 8 :glow 0.12)
      (tube `((215 0 ,(+ 1662 b) 10 74) (238 0 ,(+ 1684 b) 14 72)) *plain* '(26 20 26) :sides 6 :front '(0 0 1)) ; shadow over the eyes
      (tube `((222 0 ,(+ 1700 b) 118 112) (150 0 ,(+ 1712 b) 138 126) (40 0 ,(+ 1705 b) 142 124) (-70 0 ,(+ 1660 b) 104 92) (-190 0 ,(+ 1575 b) 52 44) (-280 0 ,(+ 1470 b) 8 8))
            *cloth* cloth :front '(0 0 1) :sides 9 :cap nil)
      (loop for (side long drop) in '((70 1250 210) (-60 980 60)) for k from 0 do
        (ribbon (loop for i to 10 for n = (/ i 10.0)
                      collect (list (- -10 (* long n)) (+ side (* 60 n (sin (+ (* 5 n) k)))) (+ 1500 b (* drop (- n (* n n 1.1))) (* 95 n (sin (- (+ (* 7.5 n) (* 1.7 k)) (* +tau+ *time*)))))))
                (lambda (n) (v 10 40 (mix 130 (if (zerop k) 150 95) n))) *cloth* (coat-scarf c) :vs 180))
      ;; The lantern. Whatever the room is like, you can always see yourself.
      (in-place (-150 250 (+ 860 b) :pitch (* 0.12 (wave 1)))
        (tube '((0 0 120 8) (0 0 60 8)) *plain* metal :sides 4)
        (tube '((0 0 70 12) (0 0 45 62) (0 0 38 62)) *iron* metal :sides 6)
        (tube '((0 0 38 44) (0 0 -62 44)) *plain* (coat-lantern c) :sides 6 :glow 2.4)
        (tube '((0 0 -62 60) (0 0 -82 60)) *iron* metal :sides 6)
        (light-sprite *halo* (at (v 0 30 -10)) (+ 640 (* 40 (wave 3))) (shade (coat-lantern c) 0.62))))))

(defstruct effigy stone dark trim cloth face heart edge)
(defun lid (e)
  "The lid of a tomb, with whoever is meant to be under it."
  (let ((outline '((-250 0) (-400 1380) (-250 1900) (250 1900) (400 1380) (250 0))) (stone (effigy-stone e)))
    (flet ((pt (p x n) (at (v x (* n (first p)) (+ 950 (* n (- (second p) 950)))))))
      (loop for (a b) on (append outline (list (first outline))) while b
            do (sheet (vector (vector (pt a -60 1) (pt b -60 1)) (vector (pt a 50 1) (pt b 50 1)) (vector (pt a 90 .9) (pt b 90 .9)) (vector (pt a 60 .86) (pt b 60 .86))) *stone* stone
                      :centres (make-array 4 :initial-element (at (v 0 0 950))) :us 40))
      (loop for x in '(-60 60) for n in '(1 .86) do
        (loop for (a b) on (append outline (list (first outline))) while b
              do (sheet (vector (vector (at (v x 0 950)) (at (v x 0 950))) (vector (pt a x (/ n 2)) (pt b x (/ n 2))) (vector (pt a x n) (pt b x n))) *carved* (shade stone .8)
                        :flat (unit (v- (at (v (signum x) 0 0)) (at (v 0 0 0))))))))
    ;; The figure
    (tube '((70 0 160 30 90) (90 0 330 60 130) (100 0 800 80 165) (110 0 1150 95 200) (95 0 1330 70 215) (80 0 1390 30 90)) *carved* (shade stone 1.12) :sides 9 :shape (lambda (a n) (declare (ignore n)) (+ 1 (* 0.07 (cos (* 9 a))))))
    (ball 105 0 1530 95 92 130 *stone* (effigy-face e) :sides 8)
    (tube '((70 0 1530 70 190) (84 0 1540 70 190)) *bands* (effigy-trim e) :front '(0 0 1) :sides 12)
    (dolist (s '(-1 1)) (tube `((120 ,(* s 190) 1240 48 44) (175 ,(* s 120) 1010 44 40) (200 ,(* s -70) 1140 34 32)) *stone* (shade stone 1.15) :sides 6))))

(defun sentry (x e &key dress (heave 0))
  "Winding up an overhead. DRESS adds what its tomb has done to it."
  (in-place (x 0 0 :yaw 0.5 :way -1)
    (let* ((stone (effigy-stone e)) (dark (effigy-dark e)) (trim (effigy-trim e)) (h (* 22 heave)))
      ;; The lid, dragged aside to make room for the blow
      (in-place (700 -430 0 :yaw 0.62 :pitch 0.1 :roll -0.07) (lid e))
      ;; Legs like the feet of a wardrobe
      (flet ((leg (hy kx ky kz fx fy)
               (tube `((-20 ,hy 1050 190 180) (,(* .5 kx) ,(mix hy ky .5) ,(mix 1050 kz .5) 200 185) (,kx ,ky ,kz 165 160)) *bands* dark :sides 8 :vs 48)
               (tube `((,kx ,ky ,(+ kz 90) 175 165) (,(mix kx fx .4) ,(mix ky fy .4) ,(mix kz 90 .4) 200 186) (,fx ,fy 130 158 150) (,(+ fx 40) ,fy 0 235 185)) *stone* stone :sides 8)
               (ball (+ kx 85) ky (+ kz 45) 135 130 155 *iron* trim :sides 7 :rings 4)))
        (leg 230 -190 290 560 -330 330) (leg -220 260 -270 580 330 -300))
      ;; Skirts of stone and a strip of what was once cloth
      (tube `((0 0 ,(+ 1230 h) 300 350) (-10 0 ,(+ 1080 h) 400 480) (-10 0 ,(+ 830 h) 450 560) (-20 0 ,(+ 560 h) 500 600) (-30 0 ,(+ 390 (* .5 h)) 560 640)) *pleats* stone :sides 14 :cap nil :us 128
            :shape (lambda (a n) (+ 1 (* 0.08 n (cos (* 7 a))))))
      (tube `((-30 0 ,(+ 455 (* .5 h)) 560 640) (-30 0 ,(+ 375 (* .5 h)) 585 662)) *bands* trim :sides 14 :cap nil :us 256 :shape (lambda (a n) (declare (ignore n)) (+ 1 (* 0.08 (cos (* 7 a))))))
      (sheet (coerce (loop for j to 6 for n = (/ j 6.0) collect
                       (coerce (loop for i to 3 collect (at (v (+ 430 (* 190 n) (* 60 n (wave 1 (* .3 n)))) (- (* 105 i) 60 (* 30 n)) (+ (mix 1190 300 n) h (* (if (oddp i) 60 0) (expt n 6)))))) 'vector)) 'vector)
             *brocade* (effigy-cloth e))
      ;; Chest: far too much of it, split down the front
      (let ((stops '((0 1150 285 325) (10 1250 270 310) (35 1370 320 390) (75 1560 440 545) (85 1730 480 600) (50 1890 420 560) (20 2000 270 400) (20 2050 130 180))))
        (tube (loop for (x z a b) in stops collect (list x 0 (+ z h) a b)) *stone* stone :sides 14 :us 128
              :shape (lambda (a n) (+ 1 (* 0.05 (if (< 0.3 n 0.8) 1 0) (cos (* 4 a))))))
        ;; Plates, each tucked under the one above
        (loop for (z0 z1) in '((1500 1370) (1635 1480) (1770 1610) (1900 1745)) for i from 0 do
          (flet ((ring (z more) (loop for ((x0 za a0 b0) (x1 zb a1 b1)) on stops when (and zb (<= za z zb))
                                      return (let ((n (/ (- z za) (f (- zb za))))) (list (mix x0 x1 n) 0 (+ z h) (+ more (mix a0 a1 n)) (+ more (mix b0 b1 n)))))))
            (tube (list (ring z0 4) (ring (+ z1 26) 40) (ring z1 44) (ring z1 6)) *stone* (shade stone (+ .86 (* .06 i))) :sides 14 :cap nil :us 128 :vs 40)))
        ;; Hoops of metal, belted on by somebody who wanted it to stay down
        (loop for (x z a b) in '((3 1195 300 345) (22 1330 318 372)) for w in '(75 34) do
          (tube `((,x 0 ,(+ z h) ,a ,b) (,(+ x 4) 0 ,(+ z h w) ,(+ a 14) ,(+ b 16))) *bands* trim :sides 14 :cap nil :us 192))
        (tube `((30 0 ,(+ 1905 h) 425 570) (25 0 ,(+ 1975 h) 330 465) (35 0 ,(+ 2035 h) 225 300)) *carved* (shade trim .9) :sides 14 :cap nil :us 192)
        (flet ((skin (a z out)
                 (loop for ((x0 z0 a0 b0) (x1 z1 a1 b1)) on stops when (and z1 (<= z0 z z1))
                       return (let* ((n (/ (- z z0) (f (- z1 z0)))) (a* (+ out (mix a0 a1 n))) (b* (+ out (mix b0 b1 n))))
                                (at (v (+ (mix x0 x1 n) (* a* (cos a))) (* b* (sin a)) (+ z h)))))))
          (flet ((crack (stops out tex colour glow wide)
                   (let ((*glow* glow))
                     (sheet (coerce (loop for (a z w) in stops collect (vector (skin (- a (* w wide)) z (+ 34 out)) (skin a z (+ 46 out)) (skin (+ a (* w wide)) z (+ 34 out)))) 'vector) tex colour)))
                 (middle () '((.50 1290 .004) (.44 1380 .03) (.52 1470 .055) (.43 1560 .085) (.51 1650 .10) (.42 1740 .075) (.50 1830 .045) (.45 1910 .004))))
            (crack (middle) 22 *plain* '(26 18 20) 0 2.1) (crack (middle) 34 *plain* (shade (effigy-heart e) .55) .7 1.25) (crack (middle) 42 *plain* (effigy-heart e) (+ 1.0 (* .3 heave)) .6)
            (dolist (side '(((.55 1475 .02) (.74 1520 .018) (.88 1490 .012) (1.08 1540 .002)) ((.55 1660 .024) (.76 1715 .02) (.95 1700 .012) (1.2 1770 .002)) ((.40 1560 .024) (.22 1610 .018) (.05 1590 .002))))
              ;; Side cracks run across, so they get their width from Z.
              (let ((*glow* .45)) (sheet (coerce (loop for (a z w) in side collect (vector (skin a (- z (* 420 w)) 62) (skin a (+ z (* 420 w)) 62))) 'vector) *plain* (effigy-heart e)))))
          (light-sprite *halo* (skin .46 1640 200) (+ 1050 (* 90 heave)) (shade (effigy-heart e) .42))))
      ;; Head: small, calm, asleep
      (tube `((150 40 ,(+ 1960 h) 110 110) (215 60 ,(+ 2040 h) 90 90)) *bands* dark :sides 7 :cap nil)
      (tube `((250 70 ,(+ 1990 h) 58 62) (268 74 ,(+ 2050 h) 104 100) (262 74 ,(+ 2150 h) 118 112) (240 74 ,(+ 2230 h) 100 98) (225 74 ,(+ 2275 h) 30 30)) *stone* (effigy-face e) :sides 9 :glow .1)
      (dolist (s '(20 128)) (tube `((362 ,(- s 28) ,(+ 2142 h) 7 14) (374 ,s ,(+ 2132 h) 9 14) (362 ,(+ s 28) ,(+ 2142 h) 7 14)) *plain* '(38 30 34) :front '(0 0 1) :sides 4)) ; shut eyes
      (tube `((372 74 ,(+ 2140 h) 10 14) (392 74 ,(+ 2100 h) 16 18) (370 74 ,(+ 2080 h) 8 14)) *plain* (effigy-face e) :sides 5)
      (tube `((366 48 ,(+ 2050 h) 6 8) (372 74 ,(+ 2046 h) 7 8) (366 100 ,(+ 2050 h) 6 8)) *plain* '(58 40 42) :front '(0 0 1) :sides 4)
      (tube `((215 74 ,(+ 2080 h) 190 178) (195 74 ,(+ 2170 h) 176 166) (170 74 ,(+ 2290 h) 128 120) (150 74 ,(+ 2350 h) 40 40)) *iron* trim :sides 10 :cap nil
            :shape (lambda (a n) (declare (ignore n)) (if (< (abs (- (mod (+ a 3.14159) +tau+) 3.14159)) 0.85) 0.3 1)))
      ;; Far arm on the lid
      (tube `((60 -520 ,(+ 1800 h) 190 180) (260 -640 ,(+ 1500 h) 165 155) (430 -600 1330 130 125)) *iron* dark :sides 7)
      (tube '((430 -600 1360 160 150) (540 -520 1300 165 155) (640 -420 1330 105 100)) *bands* stone :sides 7)
      ;; Near arm and a sword cut from a door
      (let* ((s (list 10 540 (+ 1880 h))) (el (list -330 760 (+ 2140 h))) (hand (list -190 560 (+ 2480 h))) (tip (list -1560 330 (+ 2230 h (* 20 heave)))) (way (unit (v- tip hand))) (g* (v+ hand (v* way 190))))
        (tube (list (append s '(195 185)) (append (mixl s el .5) '(180 172)) (append el '(140 134))) *iron* dark :sides 8)
        (tube (list (append (v+ el (v* (v- hand el) -.12)) '(150 146)) (append (mixl el hand .35) '(182 174)) (append (mixl el hand .9) '(112 108))) *bands* stone :sides 8)
        (tube (list (append (v- hand (v* way 330)) '(34 34)) (append (v+ hand (v* way 170)) '(34 34))) *bands* dark :sides 6)
        (ball (first hand) (second hand) (third hand) 125 118 118 *stone* stone :sides 7)
        (let ((g g*) (n '(0.2 0.1 -1)))
          (tube (list (append g '(80 46)) (append (v+ g (v* way 60)) '(210 46)) (append (v+ g (v* way 700)) '(205 38)) (append (v+ g (v* way 1130)) '(240 30)) (append (v+ g (v* way 1230)) '(60 16))) *carved* (shade stone .82) :front n :sides 6)
          ;; Only the edge is still sharp.
          (let ((off (v* (unit n) 215)))
            (tube (list (append (v+ (v+ g off) (v* way 80)) '(14 10)) (append (v+ (v+ g off) (v* way 700)) '(34 13)) (append (v+ (v+ g (v* off 1.13)) (v* way 1130)) '(34 12)) (append (v+ (v+ g (v* off .6)) (v* way 1270)) '(3 3)))
                  *plain* (effigy-edge e) :front n :sides 4 :glow .8)
            (light-sprite *glint* (at (v+ (v+ g off) (v* way (mix 250 1050 (mod *time* 1))))) (+ 700 (* 180 (wave 2))) '(200 196 190))))
        ;; Shoulders like roof tiles
        (loop for i from 2 downto 0 do
          (ball (- -20 (* 60 i)) (+ 560 (* 45 i)) (+ 1960 h (* -30 i)) (- 290 (* 22 i)) (- 250 (* 16 i)) (- 190 (* 12 i)) *stone* (if (= i 1) trim stone) :sides 9 :rings 4))
        (loop for i from 1 downto 0 do (ball (+ 40 (* 40 i)) (- -540 (* 60 i)) (+ 1930 h (* -90 i)) 250 230 180 *stone* (if (= i 1) trim stone) :sides 9 :rings 4))
        (when dress (funcall dress h g* way))))))

(defun visage (e &key (crown t))
  "The face they all share, looking forward, with the origin inside the head."
  (let ((c (effigy-face e)))
    (tube '((-5 0 -125 58 62) (8 0 -65 104 98) (2 0 35 118 110) (-20 0 115 100 96) (-35 0 160 30 30)) *stone* c :sides 9 :glow .1)
    (dolist (s '(-54 54)) (tube `((102 ,(- s 28) 27 7 14) (114 ,s 17 9 14) (102 ,(+ s 28) 27 7 14)) *plain* '(38 30 34) :front '(0 0 1) :sides 4))
    (tube '((112 0 25 10 14) (132 0 -15 16 18) (110 0 -35 8 14)) *plain* c :sides 5)
    (tube '((106 -26 -65 6 8) (112 0 -69 7 8) (106 26 -65 6 8)) *plain* '(58 40 42) :front '(0 0 1) :sides 4)
    (when crown
      (tube '((-45 0 -35 184 172) (-65 0 55 172 162) (-90 0 175 126 118) (-110 0 235 40 40)) *iron* (effigy-trim e) :sides 10 :cap nil
            :shape (lambda (a n) (declare (ignore n)) (if (< (abs (- (mod (+ a 3.14159) +tau+) 3.14159)) .85) .3 1))))))
(defun bone (pts radii tex c &key (sides 6)) (tube (loop for p in pts for r in radii collect (append p (if (listp r) r (list r)))) tex c :sides sides))

(defun locust (x e &key (heave 0))
  "Folded up in the air and about to come down. Two arms hold sickles. The other two never stopped praying."
  (in-place (x 0 (+ 120 (* 40 heave)) :yaw 0.45 :way -1)
    (let* ((wrap (effigy-stone e)) (dark (effigy-dark e)) (trim (effigy-trim e)) (flap (wave 2)))
      ;; The shroud it was buried in, which it has learned to use
      (dolist (s '(-1 1))
        (sheet (coerce (loop for j to 7 for n = (/ j 7.0) collect
                         (coerce (loop for i to 16 for u = (/ i 16.0) for a = (+ (mix 1.95 2.95 u) (* .09 flap n)) ; the angle from straight ahead
                                       for tip = (abs (cos (* 6.2832 u))) for r = (* n 1330 (- 1 (* .3 n (- 1 tip)) (* .12 u)))
                                       collect (at (v (+ 150 (* r (cos a))) (* s (+ 90 (* n (- 640 (* 260 u)))))
                                                      (+ 1850 (* r (sin a)) (* 34 n (sin (+ (* 12 u) (* 2 s) (* +tau+ *time*))))))))
                                 'vector)) 'vector)
               *cloth* (lambda (u n p) (declare (ignore p))
                         (shade (mixl (effigy-cloth e) (shade (effigy-cloth e) .5) n) (if (> (abs (cos (* 6.2832 u))) .93) .45 1.15))))
        ;; The bones it stretched the cloth over
        (dolist (u '(0 .5 1.0))
          (flet ((p (n) (let* ((a (+ (mix 1.95 2.95 u) (* .09 flap n))) (r (* n 1330 (- 1 (* .12 u))))) (list (+ 150 (* r (cos a))) (* s (+ 92 (* n (- 640 (* 260 u))))) (+ 1850 (* r (sin a)))))))
            (bone (list (p 0) (p .5) (p 1.03)) '(30 20 5) *stone* wrap :sides 5))))
      ;; Legs that bend like nothing anybody buried
      (loop for s in '(-1 1) for d in '(-130 0) do
        (bone `((-190 ,(* s 100) 1500) (,(+ d -430) ,(* s 210) 1800) (,(+ d -640) ,(* s 220) 2130)) '(105 96 50) *bands* wrap :sides 7)
        (ball (+ d -650) (* s 220) 2140 72 66 72 *iron* trim :sides 6 :rings 4)
        (bone `((,(+ d -650) ,(* s 220) 2130) (,(+ d -690) ,(* s 215) 1640) (,(+ d -560) ,(* s 200) 1130)) '(48 40 34) *bands* wrap)
        (bone `((,(+ d -560) ,(* s 200) 1130) (,(+ d -330) ,(* s 200) 960) (,(+ d -190) ,(* s 200) 900)) '(40 34 6) *iron* dark))
      ;; A body with room inside
      (bone '((-250 0 1430) (-170 0 1520) (-60 0 1610)) '(60 108 72) *bands* wrap :sides 8)
      (bone '((-60 0 1610) (60 0 1680) (240 0 1790)) '(46 44 50) *stone* dark)
      (dotimes (i 5)
        (let* ((n (/ i 4.0)) (x (mix 0 235 n)) (z (mix 1600 1770 n)) (r (+ 118 (* 62 (sin (* 2.6 (+ .15 n)))))))
          (dotimes (k 10) (let ((a (* +tau+ (/ k 10.0))) (b (* +tau+ (/ (1+ k) 10.0))))
            (flet ((p (a) (list (+ x (* r .55 (sin a) -1)) (* r (cos a)) (+ z (* r .95 (sin a)))))) (bone (list (p a) (p b)) '(19 19) *plain* wrap :sides 4))))))
      (ball 110 0 1660 88 80 88 *plain* (effigy-heart e) :sides 7 :rings 5 :glow 1.1)
      (light-sprite *halo* (at (v 150 160 1660)) (+ 900 (* 110 heave)) (shade (effigy-heart e) .6))
      (bone '((215 -290 1830) (240 0 1880) (215 290 1830)) '(66 90 66) *bands* wrap :sides 7)
      ;; Neck too long, face as calm as ever
      (bone '((240 0 1860) (390 20 1960) (500 40 1930)) '(58 46 52) *bands* wrap)
      (in-place (590 50 1950 :pitch -.22 :yaw .2) (visage e)
        (dolist (s '(-60 60)) (bone `((40 ,s 160) (180 ,(* 2 s) 420) (-120 ,(* 3 s) 640)) '(15 11 3) *plain* trim :sides 4)))
      ;; Hands at prayer
      (dolist (s '(-1 1)) (bone `((250 ,(* s 150) 1730) (400 ,(* s 190) 1530) (560 ,(* s 24) 1600) (640 ,(* s 12) 1700)) '(38 34 28 10) *stone* (effigy-face e)))
      ;; Sickles where the other hands were
      (loop for s in '(-1 1) for (ex ez wx wz) in '((520 2290 900 2000) (430 2330 860 2130)) do
        (bone `((215 ,(* s 290) 1830) (,ex ,(* s 430) ,ez)) '(72 52) *bands* wrap)
        (ball ex (* s 430) ez 64 60 64 *iron* trim :sides 6 :rings 4)
        (bone `((,ex ,(* s 430) ,ez) (,(mix ex wx .5) ,(* s 390) ,(+ 30 (mix ez wz .5))) (,wx ,(* s 330) ,wz)) '(56 66 40) *bands* wrap)
        (tube (loop for (dx dz w) in '((-30 40 30) (120 -20 58) (260 -170 62) (340 -380 52) (350 -600 34) (290 -800 3)) collect (list (+ wx dx) (* s 330) (+ wz dz) w 9)) *plain* (effigy-edge e) :front '(1 0 .6) :sides 4 :glow .7)
        (when (= s 1) (light-sprite *glint* (at (v (+ wx 290) 340 (- wz 790))) (+ 420 (* 120 (wave 2))) '(200 196 190)))))))

(defun fencer (x e &key (heave 0))
  "It holds its own head out for you to swing at. The long blade is waiting behind."
  (in-place (x 0 0 :yaw 0.4 :way -1)
    (let* ((stone (effigy-stone e)) (dark (effigy-dark e)) (trim (effigy-trim e)) (h (* 16 heave)) (heart (effigy-heart e)))
      ;; A train that drags behind, and legs like a wading bird's
      (sheet (coerce (loop for j to 9 for n = (/ j 9.0) collect
                       (coerce (loop for i to 8 for a = (mix 1.35 4.93 (/ i 8.0)) for r = (+ 135 (* 230 n))
                                     collect (at (v (- (* r (cos a)) (* 760 n n n) (* 50 n (wave 1 (* .3 n)))) (* r 1.05 (sin a)) (+ (max 12 (- 1390 (* 1480 n))) (* 26 n (sin (* 5 a))) h)))) 'vector)) 'vector)
             *pleats* (lambda (u n p) (declare (ignore u p)) (mixl (effigy-cloth e) (shade (effigy-cloth e) .55) n)) :us 128)
      (flet ((leg (s kx kz fx)
               (bone `((0 ,(* s 80) 1380) (,(* .5 kx) ,(* s 105) ,(mix 1380 kz .5)) (,kx ,(* s 120) ,kz)) '(98 82 54) *cloth* dark :sides 7)
               (ball kx (* s 120) kz 62 58 70 *iron* trim :sides 6 :rings 4)
               (bone `((,kx ,(* s 120) ,kz) (,(mix kx fx .35) ,(* s 125) ,(mix kz 60 .35)) (,fx ,(* s 130) 70)) '(56 66 36) *bands* stone :sides 7)
               (bone `((,(- fx 30) ,(* s 130) 60) (,(+ fx 90) ,(* s 130) 46) (,(+ fx 330) ,(* s 130) 14)) '(46 40 5) *iron* stone)))
        (leg -1 330 790 480) (leg 1 -60 760 -400))
      ;; Laced in far too tightly
      (tube `((0 0 ,(+ 1330 h) 150 180) (0 0 ,(+ 1430 h) 165 190) (5 0 ,(+ 1570 h) 88 98) (15 0 ,(+ 1720 h) 132 160) (25 0 ,(+ 1870 h) 175 225) (15 0 ,(+ 1985 h) 120 190) (15 0 ,(+ 2060 h) 62 66)) *pleats* stone :sides 12 :us 96)
      (loop for z in '(1500 1570 1640) do (tube `((,(if (= z 1570) 5 8) 0 ,(+ z h) ,(if (= z 1570) 98 122) ,(if (= z 1570) 108 138)) (8 0 ,(+ z 24 h) ,(if (= z 1570) 98 122) ,(if (= z 1570) 108 138))) *bands* trim :sides 12 :cap nil))
      (tube `((158 60 ,(+ 1720 h) 8 5) (196 74 ,(+ 1810 h) 12 26) (206 78 ,(+ 1880 h) 12 34) (160 66 ,(+ 1960 h) 8 6)) *plain* heart :sides 5 :glow .9)
      ;; A stone ruff with nothing on it
      (sheet (coerce (loop for (r z) in '((60 2050) (240 2075) (390 2120) (400 2142) (240 2105) (60 2085)) collect
                       (coerce (loop for i below 36 for a = (* +tau+ (/ i 36.0)) collect (at (v (+ 15 (* r (cos a))) (* r (sin a)) (+ z h (* (/ r 400.0) (if (evenp i) 34 -34)))))) 'vector)) 'vector)
             *stone* (effigy-face e) :wrap t)
      (tube `((15 0 ,(+ 2080 h) 50 52) (15 0 ,(+ 2130 h) 40 42)) *plain* heart :sides 7 :glow .8)
      (let ((p (at (v 15 0 (+ 2280 h)))) (k (+ 1 (* .1 (wave 3))))) (light-sprite *flame* p (* 430 k) (shade heart .9)) (light-sprite *halo* p (* 1000 k) (shade heart .5)))
      ;; The bait
      (dolist (s '(-1 1)) (ball 5 (* s 215) (+ 1950 h) 92 88 100 *stone* trim :sides 8 :rings 4))
      (bone `((20 -225 ,(+ 1930 h)) (330 -270 ,(+ 1720 h)) (720 -120 ,(+ 1800 h))) '(66 50 40) *cloth* dark)
      (bone `((300 -268 ,(+ 1735 h)) (400 -240 ,(+ 1735 h)) (660 -145 ,(+ 1785 h))) '(62 66 44) *bands* stone)
      (in-place (780 -60 (+ 1650 h (* 14 (wave 1 .3))) :yaw (+ .35 (* .1 (wave 1))) :scale 1.12)
        (visage e)
        (loop for i below 7 do (bone `((,(- -70 (* 9 i)) ,(* 32 (- i 3)) 100) (,(- -100 (* 10 i)) ,(* 42 (- i 3)) -120) (,(- -150 (* 20 (wave 1 (* .1 i)))) ,(* 44 (- i 3)) ,(- -330 (* 30 (mod (* i 3) 5))))) '(26 22 3) *cloth* dark :sides 4)))
      (ball 740 -105 (+ 1880 h) 52 58 50 *stone* stone :sides 6 :rings 4)
      ;; The trap
      (let* ((hand (list -560 330 (+ 1960 h))) (tip (list -1150 200 (+ 3010 h (* 24 heave)))) (way (unit (v- tip hand))) (g (v+ hand (v* way 110))))
        (bone `((20 225 ,(+ 1930 h)) (-240 480 ,(+ 1760 h)) ,hand) '(70 52 40) *cloth* dark)
        (bone `((-215 460 ,(+ 1770 h)) (-300 460 ,(+ 1800 h)) (-510 355 ,(+ 1930 h))) '(64 70 46) *bands* stone)
        (tube (list (append (v- hand (v* way 150)) '(22 22)) (append g '(22 22))) *bands* dark :sides 6)
        (ball (first hand) (second hand) (third hand) 56 54 54 *stone* stone :sides 6 :rings 4)
        (tube (list (append (v+ g '(-120 0 -60)) '(14 14)) (append g '(30 30)) (append (v+ g '(120 0 60)) '(14 14))) *iron* trim :sides 6)
        (tube (loop for n in '(0 .1 .5 .85 1) for w in '(24 27 23 15 2) collect (append (v+ (mixl g tip n) (v* '(-70 0 -40) (sin (* 3.1416 n)))) (list w 8))) *plain* (effigy-edge e) :front '(1 0 .55) :sides 4 :glow .8)
        (light-sprite *glint* (at (mixl g tip (mix .15 .9 *time*))) (+ 520 (* 120 (wave 2))) '(200 196 190))))))

(defvar *rival* 'sentry)
(defun rival (x e &key dress (heave 0))
  (ecase *rival* (sentry (sentry x e :dress dress :heave heave)) (locust (locust (- x 180) e :heave heave)) (fencer (fencer (+ x 60) e :heave heave))))
