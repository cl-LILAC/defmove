;;;; Draw the art studies: sbcl --script concepts/tools/studies.lisp STUDY [WIDTH HEIGHT FRAMES]
;;;; DEFMECH's checkout must be next to this one, for its rasterizer.
(let ((here (directory-namestring *load-truename*)) (*error-output* (make-broadcast-stream)) (*standard-output* (make-broadcast-stream)))
  (dolist (file (list (merge-pathnames "../../../defmech/src/raster.lisp" here) (merge-pathnames "kit.lisp" here) (merge-pathnames "cast.lisp" here) (merge-pathnames "rooms.lisp" here)))
    (load file)))
(in-package :study)
(destructuring-bind (name &optional (w "426") (h "240") (frames "1")) (rest sb-ext:*posix-argv*)
  (let ((w (parse-integer w)) (h (parse-integer h)) (n (parse-integer frames)) (draw (car (rassoc name *studies* :test #'string=))))
    (setf *s* (make-surface* w h) *mask* (make-surface* w h))
    (dotimes (i n)
      (setf *time* (f (/ i n)))
      (funcall draw)
      (save-ppm (if (= n 1) (format nil "build/~a-~d.ppm" name w) (format nil "build/~a-~d-~2,'0d.ppm" name w i))))))
