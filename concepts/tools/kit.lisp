;;;; Clay for art studies: lofted bodies, cloth, stone and light, drawn by
;;;; DEFMECH's software rasterizer. This is for pictures, not for the game.
;;;; X runs along the fight, Z is up, and the camera stands at positive Y.
(defpackage :study (:use :cl :defmech.raster))
(in-package :study)

(defmacro f (x) `(coerce ,x 'single-float))
(defconstant +tau+ 6.2831855f0)
(defvar *s*)                            ; the picture
(defvar *mask*)                         ; where shadows fall
(defvar *time* 0f0 "From 0 to 1 over a loop.")
(defun noise (a &optional (b 0) (c 0))
  "A repeatable number from 0 to 1."
  (let ((h (logand #xffffffff (+ (* a 374761393) (* b 668265263) (* c 1274126177)))))
    (setf h (logand #xffffffff (* 1103515245 (logxor h (ash h -13)))))
    (/ (logand 1023 (ash h -14)) 1023f0)))
(defun wave (cycles &optional (offset 0)) (sin (* +tau+ (+ (* cycles *time*) offset))))
(defun mix (a b n) (+ a (* n (- b a))))
(defun mixl (a b n) (mapcar (lambda (p q) (mix p q n)) a b))
(defun shade (c n) (mapcar (lambda (v) (* v n)) c))

;;; Vectors and places
(defun v (x y z) (list (f x) (f y) (f z)))
(defun v+ (a b) (mapcar #'+ a b))
(defun v- (a b) (mapcar #'- a b))
(defun v* (a n) (mapcar (lambda (p) (* p n)) a))
(defun dot (a b) (loop for p in a for q in b sum (* p q)))
(defun size (a) (sqrt (dot a a)))
(defun unit (a) (let ((n (size a))) (if (< n 1f-6) (v 0 0 1) (v* a (/ n)))))
(defun cross (a b)
  (destructuring-bind (ax ay az) a (destructuring-bind (bx by bz) b
    (list (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx))))))
(defvar *place* nil "Origin and three axes, or NIL for the world itself.")
(defun at (p)
  (if *place*
      (destructuring-bind (o i j k) *place*
        (v+ o (v+ (v* i (first p)) (v+ (v* j (second p)) (v* k (third p))))))
      p))
(defun turned (x y z &key (yaw 0) (pitch 0) (roll 0) (scale 1) (way 1))
  "A place at X Y Z. YAW swings forward towards the camera and WAY -1 mirrors it along the fight."
  (flet ((spin (a b n) (let ((c (cos n)) (s (sin n))) (values (v+ (v* a c) (v* b s)) (v- (v* b c) (v* a s))))))
    (let ((i (v 1 0 0)) (j (v 0 1 0)) (k (v 0 0 1)))
      (multiple-value-setq (i j) (spin i j (f yaw)))
      (multiple-value-setq (i k) (spin i k (f pitch)))
      (multiple-value-setq (j k) (spin j k (f roll)))
      (flet ((fix (a) (list (* way scale (first a)) (* scale (second a)) (* scale (third a)))))
        (list (v x y z) (fix i) (fix j) (fix k))))))
(defmacro in-place ((&rest where) &body body)
  `(let ((*place* (let ((new (turned ,@where)))
                    (if *place* (cons (at (first new))
                                      (mapcar (lambda (a) (v- (at a) (first *place*))) (rest new)))
                        new))))
     ,@body))

;;; Light
(defvar *lights* () "Lists of position, colour and reach. No reach means the position is a direction.")
(defvar *sky* '(0.3 0.3 0.4))
(defvar *ground* '(0.2 0.15 0.15))
(defvar *rim* nil "Colour of an outline of light, which lifts a figure off the room.")
(defvar *lift* 0f0 "Light added to every side of a figure.")
(defvar *glow* 0f0 "How much of a surface's own colour shows without light.")
(defvar *mode* :draw)                   ; :draw, :mirror or :shadow
(defvar *sun* (v 0 0 1))
(defun lit (p n colour)
  (let* ((up (+ 0.5f0 (* 0.5f0 (third n)))) (sum (mapcar (lambda (g s) (+ *lift* *glow* (mix g s up))) *ground* *sky*)))
    (dolist (l *lights*)
      (destructuring-bind (where shine &optional reach) l
        (let* ((to (if reach (v- where p) where)) (d (size to)) (facing (/ (dot n to) (max 1f0 d)))
               (facing (if reach facing (dot n (unit to))))
               (fade (if reach (let ((q (- 1 (/ (* d d) (* reach reach))))) (if (plusp q) (* q q) 0f0)) 1f0))
               (much (* fade (max 0f0 (/ (+ facing 0.25f0) 1.25f0)))))
          (when (plusp much) (setf sum (mapcar (lambda (a b) (+ a (* b much))) sum shine))))))
    (when *rim*
      (let* ((e (unit (v- (list (eye-x *s*) (eye-y *s*) (eye-z *s*)) p))) (edge (- 1 (abs (dot n e)))) (much (* (expt edge 2.5) (max 0.15 (+ 0.5 (* 0.5 (third n)))))))
        (setf sum (mapcar (lambda (a b) (+ a (* b much))) sum *rim*))))
    (mapcar (lambda (c s) (f (max 0 (min 255 (* c s))))) colour sum)))

;;; Everything ends up as a corner
(defun emit (p rgb u w)
  (destructuring-bind (x y z) p
    (destructuring-bind (r g b) rgb
      (ecase *mode*
        (:draw (corner *s* (f x) (f y) (f z) (f u) (f w) r g b))
        (:mirror (corner *s* (f x) (f y) (f (- z)) (f u) (f w) r g b))
        (:shadow (let ((n (/ (max 0 z) (third *sun*))))
                   (corner *mask* (f (- x (* n (first *sun*)))) (f (- y (* n (second *sun*)))) 0f0 (f u) (f w) 255f0 255f0 255f0)))))))
(defun face (tex mode alpha)
  (if (eq *mode* :shadow) (when (eq mode :solid) (polygon *mask* tex)) (polygon *s* tex :mode mode :alpha alpha)))
(defmacro on-picture (&body body) `(with-corners ((if (eq *mode* :shadow) *mask* *s*)) ,@body))

(defun sheet (rows tex colour &key wrap centres (us 64) (vs 64) (u0 0) (v0 0) (mode :solid) (alpha 256) flat)
  "Join a grid of world points. CENTRES, one a row, say which side is out. Without
them the surface is cloth and is lit on the side we see."
  (let* ((nv (length rows)) (nu (length (aref rows 0))) (last (if wrap nu (1- nu)))
         (lit (make-array (list nv nu))))
    (flet ((pt (j i) (aref (aref rows (max 0 (min (1- nv) j))) (if wrap (mod i nu) (max 0 (min (1- nu) i))))))
      (dotimes (j nv)
        (dotimes (i nu)
          (let* ((p (pt j i)) (n (unit (cross (v- (pt j (1+ i)) (pt j (1- i))) (v- (pt (1+ j) i) (pt (1- j) i)))))
                 (out (cond (flat nil) (centres (v- p (aref centres j))) (t (v- (list (eye-x *s*) (eye-y *s*) (eye-z *s*)) p))))
                 (n (cond (flat flat) ((minusp (dot n out)) (v* n -1)) (t n)))
                 (c (if (functionp colour) (funcall colour (/ i (max 1f0 (f last))) (/ j (max 1f0 (f (1- nv)))) p) colour)))
            (setf (aref lit j i) (if (eq *mode* :shadow) '(255f0 255f0 255f0) (lit p n c))))))
      (dotimes (j (1- nv))
        (dotimes (i last)
          (flet ((put (j i) (emit (pt j i) (aref lit j (if wrap (mod i nu) i)) (+ u0 (* us (/ i (f last)))) (+ v0 (* vs (/ j (f (1- nv))))))))
            (on-picture (put j i) (put j (1+ i)) (put (1+ j) (1+ i)) (put (1+ j) i))
            (face tex mode alpha)))))))

(defun tube (path tex colour &key (sides 8) (front '(1 0 0)) shape (us 64) (vs 64) (cap t) (glow *glow*))
  "Loft along PATH, whose stops are (x y z front-radius side-radius)."
  (let* ((n (length path)) (path (coerce path 'vector)) (*glow* glow) (rows (make-array n)) (centres (make-array n)))
    (flet ((c (i) (let ((p (aref path (max 0 (min (1- n) i))))) (v (first p) (second p) (third p)))))
      (dotimes (j n)
        (let* ((way (unit (v- (c (1+ j)) (c (1- j))))) (front (mapcar #'float front)) (a (unit (v- front (v* way (dot way front))))) (b (cross way a))
               (ra (fourth (aref path j))) (rb (or (fifth (aref path j)) ra)) (row (make-array sides)))
          (dotimes (i sides)
            (let* ((t* (* +tau+ (/ (+ i 0.5) sides))) (m (if shape (funcall shape t* (/ j (max 1.0 (1- n)))) 1)))
              (setf (aref row i) (at (v+ (c j) (v+ (v* a (* m ra (cos t*))) (v* b (* m rb (sin t*)))))))))
          (setf (aref rows j) row (aref centres j) (at (c j)))))
      (sheet rows tex colour :wrap t :centres centres :us us :vs vs)
      (when cap
        (loop for j in (list 0 (1- n)) for way in (list (v- (c 0) (c 1)) (v- (c (1- n)) (c (- n 2))))
              do (let* ((o (aref centres j)) (tip (at (v+ (c j) way))) (norm (unit (v- tip o))) (row (aref rows j))
                        (col (if (functionp colour) (funcall colour 0.5 (if (zerop j) 0 1) o) colour)))
                   (when (> (size (v- (aref row 0) o)) 8)
                     (dotimes (i sides)
                       (let ((p (aref row i)) (q (aref row (mod (1+ i) sides))))
                         (on-picture (emit o (lit o norm col) 32 32) (emit p (lit p norm col) 10 10) (emit q (lit q norm col) 54 10))
                         (face tex :solid 256))))))))))
(defun ball (x y z rx ry rz tex colour &key (sides 8) (rings 5) (glow *glow*))
  (tube (loop for i to rings for a = (* +tau+ 1/2 (/ i rings)) collect (list x y (- z (* rz (cos a))) (max 1 (* rx (sin a))) (max 1 (* ry (sin a)))))
        tex colour :sides sides :cap nil :glow glow))

(defun plane (o du dv tex colour &key (cell 1100) (scale 1200) (mode :solid) (alpha 256) out)
  "A flat piece, cut up so that light and texture behave."
  (let* ((o (at o)) (w (if *place* (v- (at du) (first *place*)) du)) (h (if *place* (v- (at dv) (first *place*)) dv))
         (nu (max 1 (min 40 (ceiling (size w) cell)))) (nv (max 1 (min 40 (ceiling (size h) cell)))) (n (unit (cross w h))))
    (when (minusp (dot n (v- (v+ o (v+ (v* w 0.5) (v* h 0.5))) (or out (v- (v* o 2) (list (eye-x *s*) (eye-y *s*) (eye-z *s*))))))) (setf n (v* n -1)))
    (let ((rows (make-array (1+ nv))))
      (dotimes (j (1+ nv))
        (setf (aref rows j) (coerce (loop for i to nu collect (v+ o (v+ (v* w (/ (f i) nu)) (v* h (/ (f j) nv))))) 'vector)))
      (sheet rows tex colour :flat n :us (* 64 (/ (size w) scale)) :vs (* 64 (/ (size h) scale)) :mode mode :alpha alpha))))
(defun slab (x0 x1 y0 y1 z0 z1 tex colour &key (scale 1200) (cell 1100) (in 0) top)
  "A block. IN draws its top in, and TOP may colour it."
  (let* ((c (at (v (/ (+ x0 x1) 2) (/ (+ y0 y1) 2) (/ (+ z0 z1) 2)))))
    (flet ((side (a b c* d col)
             (let* ((rows (vector (vector (at a) (at b)) (vector (at d) (at c*)))) (n (unit (cross (v- (at b) (at a)) (v- (at d) (at a))))))
               (when (minusp (dot n (v- (at a) c))) (setf n (v* n -1)))
               (let* ((nu (max 1 (min 24 (ceiling (size (v- (at b) (at a))) cell)))) (nv (max 1 (min 24 (ceiling (size (v- (at d) (at a))) cell))))
                      (g (make-array (1+ nv))))
                 (dotimes (j (1+ nv))
                   (let ((l (mixl (aref (aref rows 0) 0) (aref (aref rows 1) 0) (/ (f j) nv))) (r (mixl (aref (aref rows 0) 1) (aref (aref rows 1) 1) (/ (f j) nv))))
                     (setf (aref g j) (coerce (loop for i to nu collect (mixl l r (/ (f i) nu))) 'vector))))
                 (sheet g tex col :flat n :us (* 64 (/ (size (v- (at b) (at a))) scale)) :vs (* 64 (/ (size (v- (at d) (at a))) scale)))))))
      (let* ((a (v x0 y0 z0)) (b (v x1 y0 z0)) (c* (v x1 y1 z0)) (d (v x0 y1 z0))
             (e (v (+ x0 in) (+ y0 in) z1)) (g (v (- x1 in) (+ y0 in) z1)) (h (v (- x1 in) (- y1 in) z1)) (i (v (+ x0 in) (- y1 in) z1)))
        (side d c* h i colour) (side a b g e colour) (side a d i e colour) (side b c* h g colour) (side e g h i (or top colour))))))

(defun ribbon (points width tex colour &key (us 64) (vs 64))
  "Cloth along POINTS. WIDTH is a direction, or a function of how far along."
  (sheet (coerce (loop for p in points for i from 0
                       for w = (if (functionp width) (funcall width (/ i (max 1.0 (1- (length points))))) width)
                       collect (vector (at (v- (apply #'v p) (v* w 0.5))) (at (apply #'v p)) (at (v+ (apply #'v p) (v* w 0.5)))))
                 'vector)
         tex colour :us us :vs vs))
(defun light-sprite (tex p size rgb &key (mode :add) (alpha 256) (bias 200000))
  (unless (eq *mode* :shadow)
    (destructuring-bind (x y z) p (destructuring-bind (r g b) rgb
      (sprite *s* tex (f x) (f y) (f (if (eq *mode* :mirror) (- z) z)) (f size) (f r) (f g) (f b) :mode mode :alpha alpha :bias bias)))))

;;; Textures are brightness only
(defmacro texture-of ((x y) &body body) `(make-texture (lambda (,x ,y) (declare (ignorable ,x ,y)) ,@body)))
(defun grain (x y k n) (* n (- (noise x y k) 0.5)))
(defun blotch (x y k n) ; smooth and seamless
  (flet ((at (a b) (noise (mod a 8) (mod b 8) k)))
    (let* ((a (floor x 8)) (b (floor y 8)) (u (/ (mod x 8) 8.0)) (w (/ (mod y 8) 8.0)))
      (* n (- (mix (mix (at a b) (at (1+ a) b) u) (mix (at a (1+ b)) (at (1+ a) (1+ b)) u) w) 0.5)))))
(defparameter *plain* (texture-of (x y) 128))
(defparameter *stone* (texture-of (x y) (+ 118 (grain x y 1 26) (blotch x y 2 50))))
(defparameter *blocks*
  (texture-of (x y)
    (let* ((row (floor y 32)) (x* (mod (+ x (* row 32)) 64)) (y* (mod y 32)) (tone (* 22 (- (noise (floor x* 64) row 5) 0.5))))
      (cond ((or (< y* 1) (< x* 1)) 52) ((or (< y* 2) (< x* 2)) 82) ((or (= y* 2) (= x* 2)) 146)
            (t (+ 116 tone (grain x y 3 24) (blotch x y 4 44)))))))
(defparameter *tiles*
  (texture-of (x y)
    (let ((x* (mod x 32)) (y* (mod y 32)) (tone (* 34 (- (noise (floor x 32) (floor y 32) 8) 0.5))))
      (if (or (< x* 1) (< y* 1)) 56 (+ 118 tone (grain x y 6 20) (blotch x y 7 40))))))
(defparameter *checks*
  (texture-of (x y)
    (let ((x* (mod x 32)) (y* (mod y 32)))
      (+ (if (or (< x* 1) (< y* 1)) 40 (if (evenp (+ (floor x 32) (floor y 32))) 128 66)) (grain x y 6 14) (blotch x y 7 34)))))
(defparameter *cloth* (texture-of (x y) (+ 118 (* 12 (sin (* +tau+ (/ x 16.0)))) (grain x y 9 16) (blotch x y 10 24))))
(defparameter *brocade* ; cloth with a woven border and a repeating flower
  (texture-of (x y)
    (let* ((dx (- (mod x 16) 7.5)) (dy (- (mod (+ y (* 8 (mod (floor x 16) 2))) 16) 7.5)) (d (sqrt (+ (* dx dx) (* dy dy)))))
      (+ (cond ((or (< x 3) (> x 60)) 200) ((< (abs (- d (+ 3.4 (* 1.6 (cos (* 4 (atan dy (+ dx 0.01)))))))) 0.8) 178) (t 108)) (grain x y 9 14)))))
(defparameter *iron* (texture-of (x y) (+ 116 (grain x y 11 22) (blotch x y 12 56) (if (> (noise x y 13) 0.985) 70 0))))
(defparameter *bands* (texture-of (x y) (let ((y* (mod y 16))) (cond ((< y* 2) 60) ((< y* 4) 190) (t (+ 118 (grain x y 14 22) (blotch x y 15 30)))))))
(defparameter *carved* ; rows of small letters nobody reads any more, between ruled lines
  (texture-of (x y)
    (let ((y* (mod y 16)) (x* (mod x 5)))
      (cond ((= y* 0) 70) ((= y* 1) 150)
            ((and (< 4 y* 13) (< x* 4) (evenp (floor y 16)) (> (noise (floor x 5) (+ x* (* 4 (floor y* 2))) (+ 16 (floor y 16))) 0.52)) 88)
            (t (+ 122 (grain x y 17 18) (blotch x y 18 34)))))))
(defparameter *pleats* (texture-of (x y) (let ((n (mod x 8))) (+ (aref #(92 108 122 132 138 132 120 106) n) (grain x y 21 14) (blotch x y 22 26)))))
(defun disc (fn) (texture-of (x y) (let ((d (/ (sqrt (+ (expt (- x 31.5) 2) (expt (- y 31.5) 2))) 32))) (if (>= d 1) 0 (funcall fn d x y)))))
(defparameter *halo* (disc (lambda (d x y) (declare (ignore x y)) (* 255 (expt (- 1 d) 2.2)))))
(defparameter *smoke* (disc (lambda (d x y) (* (- 1 (* d d)) (+ 70 (blotch x y 19 60))))))
(defparameter *orb* (disc (lambda (d x y) (declare (ignore x y)) 128)))
(defparameter *flame* (texture-of (x y) (let* ((h (/ (- 63 y) 63.0)) (w (* 15 (expt (max 0 (- 1 h)) 0.7) (min 1 (* 5 (+ h 0.08))))) (d (abs (- x 31.5)))) (if (< d w) (* 255 (- 1 (* 0.5 (/ d w)))) 0))))
(defparameter *glint* (texture-of (x y) (let* ((a (/ (abs (- x 31.5)) 32)) (b (/ (abs (- y 31.5)) 32))) (* 255 (max 0 (- 1 (* 9 (sqrt (* a b))) (max a b)))))))
(defparameter *shaft* (texture-of (x y) (let ((d (/ (abs (- x 31.5)) 32))) (* 200 (expt (max 0 (- 1 d)) 1.4) (+ 0.75 (* 0.5 (noise (floor x 3) 1 20)))))))
(defparameter *fall* (texture-of (x y) (let ((d (/ (abs (- x 31.5)) 32))) (* 230 (expt (max 0 (- 1 d)) .8) (max .05 (- (+ (* 1.1 (noise (floor x 2) 1 23)) (* .5 (sin (* +tau+ (+ (/ y 32.0) (noise (floor x 3) 2 24)))))) .15))))))
(defparameter *veil* (texture-of (x y) 110))
(defparameter *leaf* (texture-of (x y) (let* ((a (/ (- x 31.5) 32)) (b (/ (- y 31.5) 32))) (if (< (abs b) (* 0.62 (- 1 (* a a)) (if (< (mod (+ x 40) 11) 3) 0.7 1))) (if (< (abs b) 0.06) 90 128) 0))))

;;; Pictures
(defun sky-row (y colours)
  "COLOURS is a list of (height . colour), from the top of the picture down."
  (loop for ((a . ca) (b . cb)) on colours when (or (null cb) (<= a y b)) return (if cb (mixl ca cb (/ (- y a) (max 0.001 (- b a)))) ca)))
(defun backdrop (colours)
  (dotimes (y (surface-h *s*)) (let ((c (mapcar #'round (sky-row (/ y (f (surface-h *s*))) colours))))
    (dotimes (x (surface-w *s*)) (put-pixel *s* x y (first c) (second c) (third c))))))
(defun cast-shadows (dark)
  "Darken what is already drawn wherever the mask was touched."
  (let ((p (surface-pixels *s*)) (m (defmech.raster::surface-depth *mask*)))
    (dotimes (i (length p))
      (when (plusp (aref m i))
        (let ((c (aref p i))) (setf (aref p i) (logior #xff000000 (ash (floor (* (ldb (byte 8 16) c) (first dark))) 16) (ash (floor (* (ldb (byte 8 8) c) (second dark))) 8) (floor (* (ldb (byte 8 0) c) (third dark))))))))))
(defun save-ppm (path)
  (with-open-file (o path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (let* ((w (surface-w *s*)) (h (surface-h *s*)) (out (make-array (* 3 w h) :element-type '(unsigned-byte 8))))
      (map nil (lambda (c) (write-byte (char-code c) o)) (format nil "P6~%~d ~d~%255~%" w h))
      (loop for p across (surface-pixels *s*) for i from 0 by 3
            do (setf (aref out i) (ldb (byte 8 16) p) (aref out (+ i 1)) (ldb (byte 8 8) p) (aref out (+ i 2)) (ldb (byte 8 0) p)))
      (write-sequence out o))))
