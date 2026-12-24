;;; Storing a character that is not a BASE-CHAR into a base string is a TYPE-ERROR (CLHS 15.1.2.2);
;;; base characters and ordinary strings are unaffected.

(defun %bss-new () (make-string 3 :element-type 'base-char :initial-element #\a))
(defmacro %bss (form) `(handler-case (list :ok ,form) (type-error () (list :type-error))))

(deftest base-string-store-check.errors
  (let ((lam (code-char 955)))
    (list (%bss (let ((s (%bss-new))) (setf (char s 0) lam) s))
          (%bss (let ((s (%bss-new))) (setf (schar s 1) lam) s))
          (%bss (let ((s (%bss-new))) (setf (aref s 2) lam) s))
          (%bss (let ((s (%bss-new))) (replace s (coerce (list lam lam) 'string)) s))
          (%bss (let ((s (%bss-new))) (fill s lam) s))
          (%bss (let ((v (make-array 2 :element-type 'base-char :initial-element #\a))) (setf (aref v 0) lam) v))
          (%bss (make-string 2 :element-type 'base-char :initial-element lam))))
  ((:type-error) (:type-error) (:type-error) (:type-error) (:type-error) (:type-error) (:type-error)))

(deftest base-string-store-check.valid
  (let ((lam (code-char 955)))
    (list (%bss (let ((s (%bss-new))) (setf (char s 0) #\b) (setf (aref s 2) (code-char 127)) (char-code (char s 2))))
          (%bss (let ((s (%bss-new))) (replace s "xy") s))
          (%bss (let ((s (%bss-new))) (fill s #\z) s))
          (%bss (let ((s (make-string 3 :initial-element #\a))) (setf (char s 0) lam) (char-code (char s 0))))
          (%bss (let ((s (make-array 2 :element-type 'character :adjustable t :fill-pointer 0)))
                  (vector-push-extend lam s) (char-code (aref s 0))))
          (%bss (char-code (char (coerce "ab" 'simple-base-string) 1)))))
  ((:ok 127) (:ok "xya") (:ok "zzz") (:ok 955) (:ok 955) (:ok 98)))
