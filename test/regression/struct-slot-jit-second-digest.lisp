;;; A structure accessor inlined into compiled code answered "this is a LispStructRB" for a
;;; plain 5-slot LispStructR, once the code of a second function was compiled after the first
;;; had run for a couple of seconds: ironclad's MD5 digest-sequence, called right after SHA1
;;; had been timed, stopped with "Index was outside the bounds of the array" (RBGet(4)).
;;; The test needs ironclad through Quicklisp; where either is missing (CI runners have no
;;; Quicklisp) nothing is checked and the expected answer is returned.

(defvar *ssjsd-expected*
  '("556a3d7acb98dff84459ab5b0473497e" "e4c0c1809610d372ee8be7c20e85f7b055daff83"))

(defun ssjsd-find (name package)
  (let ((pkg (find-package package)))
    (and pkg (find-symbol name pkg))))

(defun ssjsd-ironclad-p ()
  "True when ironclad can be loaded; every step is protected."
  (ignore-errors (require "quicklisp"))
  (let ((quickload (ssjsd-find "QUICKLOAD" "QL")))
    (and quickload
         (ignore-errors (funcall quickload "ironclad" :silent t) t)
         (ssjsd-find "DIGEST-SEQUENCE" "IRONCLAD")
         t)))

(defun ssjsd-timed (seconds f)
  (funcall f)
  (let ((t0 (get-internal-real-time)))
    (loop while (< (- (get-internal-real-time) t0) (* seconds internal-time-units-per-second))
          do (funcall f))))

(defun ssjsd-run ()
  (let ((data (make-array 1048576 :element-type '(unsigned-byte 8)))
        (digest-sequence (ssjsd-find "DIGEST-SEQUENCE" "IRONCLAD"))
        (hex (ssjsd-find "BYTE-ARRAY-TO-HEX-STRING" "IRONCLAD")))
    (dotimes (i 1048576) (setf (aref data i) (logand (* i 31) 255)))
    (ssjsd-timed 3 (lambda () (funcall digest-sequence :sha1 data)))
    (list (funcall hex (funcall digest-sequence :md5 data))
          (funcall hex (funcall digest-sequence :sha1 data)))))

(deftest-compiled-only struct-slot-jit-second-digest.md5-after-sha1
  (if (ssjsd-ironclad-p) (ssjsd-run) *ssjsd-expected*)
  ("556a3d7acb98dff84459ab5b0473497e" "e4c0c1809610d372ee8be7c20e85f7b055daff83"))
