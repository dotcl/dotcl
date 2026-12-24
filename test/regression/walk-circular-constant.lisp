;;; The compiler's walks over a form do not descend into a quoted constant, which
;;; may be circular: compiling each of these ends.

(defstruct %wcc-box x)

(defun %wcc-loop (x)
  (loop with z = (car '#1=(1 . #1#)) for i from z below x collect (car '#2=(2 . #2#))))

(defun %wcc-do ()
  (do ((i 0 (+ i (car '#1=(1 . #1#))))) ((>= i 3) i)))

(defun %wcc-setf (a)
  (setf (%wcc-box-x a) (car '#1=(5 . #1#)))
  (%wcc-box-x a))

(defun %wcc-ash (x)
  (declare (type fixnum x))
  (logand (+ (car '#1=(1 . #1#)) (ash x 1)) 255))

(defun %wcc-u64 (x)
  (let ((u (logand x 255)))
    (declare (type (unsigned-byte 64) u))
    (list u (car '#1=(1 . #1#)))))

(defun %wcc-alias (x)
  (flet ((g (a) a))
    (let ((f #'g))
      (list (funcall f x) (car '#1=(1 . #1#))))))

(defun %wcc-string ()
  (let ((s (make-string 3 :initial-element #\z)))
    (setf (char s 0) (car '#1=(#\a . #1#)))
    s))

(defun %wcc-dotimes (x)
  (dotimes (i x (car '#1=(1 . #1#))) (car '#2=(2 . #2#))))

(deftest walk-circular-constant
  (list (%wcc-loop 3) (%wcc-do) (%wcc-setf (make-%wcc-box)) (%wcc-ash 3) (%wcc-u64 7)
        (%wcc-alias 4) (%wcc-string) (%wcc-dotimes 3))
  ((2 2) 3 5 7 (7 1) (4 1) "azz" 1))
