;;; (MAKE-ARRAY n :ELEMENT-TYPE 'CHARACTER) is the simple string it is typed as, not an object-array vector of
;;; characters: its stores take the string fast path (a library such as flexi-streams builds its result so).
;;; The string is a smaller object than the vector made for the same call with BASE-CHAR (which stays a vector),
;;; so the bytes one call allocates tell them apart without a clock.

;;; The least of ten batches: an allocation another activity of the thread adds to a batch (JIT, a tier-up, a GC
;;; callback) only raises it, so the minimum is the call's own size and does not move with the load.
(defun %mac-bytes (thunk)
  (declare (function thunk))
  (dotimes (i 50) (funcall thunk))
  (let ((best nil))
    (dotimes (k 10)
      (let ((a (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
        (dotimes (i 50) (funcall thunk))
        (let ((per (/ (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") a) 50)))
          (when (or (null best) (< per best)) (setf best per)))))
    best))

(deftest make-array-character-string.is-a-string-object
  (let ((chars (%mac-bytes (lambda () (make-array 100 :element-type 'character))))
        (base (%mac-bytes (lambda () (make-array 100 :element-type 'base-char)))))
    (< chars base))
  t)

(deftest make-array-character-string.with-initial-element
  (let ((chars (%mac-bytes (lambda () (make-array 100 :element-type 'character :initial-element #\a))))
        (base (%mac-bytes (lambda () (make-array 100 :element-type 'base-char :initial-element #\a)))))
    (< chars base))
  t)

(deftest make-array-character-string.values
  (let ((a (make-array 3 :element-type 'character))
        (b (make-array 3 :element-type 'character :initial-element #\z))
        (n 4))
    (setf (schar a 1) #\q)
    (list (char-code (char a 0)) (char a 1) (type-of a) (simple-string-p a) b
          (let ((c (make-array n :element-type 'character :initial-element #\x))) (list c (length c)))
          (let ((c (make-array 3 :element-type 'character :fill-pointer 1))) (list (length c) (array-has-fill-pointer-p c)))
          (let ((c (make-array 3 :element-type 'character :adjustable t))) (list (adjustable-array-p c)))))
  (0 #\q (simple-array character (3)) t "zzz" ("xxxx" 4) (1 t) (t)))
