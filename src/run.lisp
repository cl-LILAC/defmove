;;;; A run is a seed and the buttons that were held on each tick, so any moment of
;;;; it can be visited again exactly.
(defpackage :defmove.run
  (:use :cl :defmove.duel)
  (:export :run :make-run* :run-duel :run-count :run-buttons :run-watching :run-only :run-seed :run-past
           :play :watch :leave :seek :advance :take-over :save-run :load-run))
(in-package :defmove.run)

(defstruct (run (:constructor %make-run))
  (seed 1 :type (unsigned-byte 32)) (only nil :type symbol) (gear () :type list)
  (duel nil)
  (buttons (make-array 65536 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*)))
  (count 0 :type fixnum)                ; ticks recorded
  (watching nil))
(defun open-duel (run)
  (let ((only (run-only run)))
    (make-duel* :style (find-style 'defmove.roster::swordsman) :gear (run-gear run) :seed (run-seed run)
                ;; Practice is one kind of rival for as long as you last. Otherwise it is the tombs.
                :next (if only (lambda (d) (defmove.roster:next-rival d (and (not (eq only :any)) only))) #'defmove.road:next-room)
                :spoils (and (not only) #'defmove.road:spoils) :think #'defmove.brain:think)))
(defun make-run* (&key (seed 1) only gear)
  (let ((run (%make-run :seed seed :only only :gear gear)))
    (setf (run-duel run) (open-duel run)) run))
(defun play (run mask)
  "One tick with the player's buttons."
  (let ((n (run-count run)))
    (when (= n (length (run-buttons run)))
      (setf (run-buttons run) (replace (make-array (* 2 n) :element-type '(unsigned-byte 8)) (run-buttons run))))
    (setf (aref (run-buttons run) n) mask (run-count run) (1+ n))
    (step-duel (run-duel run) mask)))
(defun run-past (run) (duel-tick (run-duel run)))
(defun advance (run)
  "One tick of a recording. Return false at its end."
  (let ((at (run-past run)))
    (when (< at (run-count run)) (step-duel (run-duel run) (aref (run-buttons run) at)) t)))
(defun seek (run tick)
  (let ((tick (max 0 (min tick (run-count run)))))
    (when (< tick (run-past run)) (setf (run-duel run) (open-duel run)))
    (loop while (< (run-past run) tick) do (advance run))
    run))
(defun watch (run &optional (from 0)) (setf (run-watching run) t) (seek run from))
(defun leave (run) (seek run (run-count run)) (setf (run-watching run) nil) run)
(defun take-over (run)
  "Play on from the moment being watched. What came after it is forgotten."
  (setf (run-count run) (run-past run) (run-watching run) nil) run)

(defun save-run (run path)
  "Write the run as Lisp data, with equal neighbours counted together."
  (ensure-directories-exist path)
  (let ((new (make-pathname :type "new" :defaults path)))
    (with-open-file (out new :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (prin1 (list :defmove 3 :seed (run-seed run) :only (and (run-only run) (symbol-name (run-only run)))
                     :gear (mapcar #'symbol-name (run-gear run)) :digest (digest (run-duel run)) :at (run-past run)
                     :buttons (let ((b (run-buttons run)) (n (run-count run)))
                                (loop with i = 0 while (< i n)
                                      collect (let ((j (or (position (aref b i) b :start i :end n :test #'/=) n)))
                                                (prog1 (cons (aref b i) (- j i)) (setf i j))))))
               out)))
    (rename-file new path)))
(defun load-run (path)
  "Read a saved run. The second value is false if the rules have changed since."
  (let* ((data (with-open-file (in path) (with-standard-io-syntax (let ((*read-eval* nil)) (read in)))))
         (fields (cddr data)))
    (unless (and (eq (first data) :defmove) (eql (second data) 3)) (error "~a is not a run this version can play." path))
    (flet ((name (s) (and s (or (find-symbol s :defmove.roster) (error "There is no ~a here." s)))))
      (let ((run (make-run* :seed (getf fields :seed) :only (name (getf fields :only)) :gear (mapcar (lambda (s) (or (find-symbol s :defmove.loot) (error "There is no ~a here." s))) (getf fields :gear)))))
        (loop for (mask . n) in (getf fields :buttons) do (dotimes (i n) (play run mask)))
        (seek run (getf fields :at))
        (values run (= (getf fields :digest) (digest (run-duel run))))))))
