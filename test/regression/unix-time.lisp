;;; DOTCL:UNIX-TIME: the wall clock to 100 ns, as seconds and nanoseconds since the Unix epoch.

(deftest unix-time.shape
  (multiple-value-bind (sec nsec) (dotcl:unix-time)
    (list (integerp sec) (integerp nsec) (<= 0 nsec 999999999) (zerop (mod nsec 100))))
  (t t t t))

(deftest unix-time.agrees-with-universal-time
  ;; within two seconds of GET-UNIVERSAL-TIME, which counts from 1900 (2208988800 s earlier)
  (let ((sec (dotcl:unix-time)) (ut (- (get-universal-time) 2208988800)))
    (<= (abs (- sec ut)) 2))
  t)

(deftest unix-time.below-a-second-and-not-going-back
  (let ((calls (loop repeat 2000 collect (multiple-value-bind (s n) (dotcl:unix-time) (+ (* s 1000000000) n)))))
    (list (apply #'<= calls)
          (> (length (remove-duplicates (mapcar (lambda (x) (mod x 1000000000)) calls))) 10)
          (< (- (car (last calls)) (first calls)) 1000000000)))
  (t t t))

(deftest unix-time.measures-a-sleep
  (let* ((a (multiple-value-bind (s n) (dotcl:unix-time) (+ (* s 1000000000) n)))
         (b (progn (sleep 0.2) (multiple-value-bind (s n) (dotcl:unix-time) (+ (* s 1000000000) n))))
         (ms (/ (- b a) 1000000.0)))
    (<= 190 ms 400))
  t)
