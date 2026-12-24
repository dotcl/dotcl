;;; LOOP ... THEREIS TEST, where TEST is T or NIL itself, branches on the test instead of building the
;;; object and asking IsTruthy about it; (SETQ V TEST) in a test position stores T or NIL on the arms. A test
;;; that returns another true object keeps returning it.

(setf dotcl:*save-sil* t)

(defun lt-sil (fn) (%flat-text (dotcl:function-sil fn)))

(declaim (inline lt-hi-p))
(defun lt-hi-p (code) (<= #xd800 code #xdbff))

(defun lt-surr (s start end) (declare (type (simple-array character (*)) s) (fixnum start end))
  (loop for i fixnum from start below end thereis (lt-hi-p (char-code (schar s i)))))
(defun lt-direct (s start end) (declare (type (simple-array character (*)) s) (fixnum start end))
  (loop for i fixnum from start below end thereis (<= 65 (char-code (schar s i)) 90)))
(defun lt-find (list) (loop for x in list thereis (and (> x 2) (* x 10))))
(defun lt-member (list) (loop for x in list thereis (member x '(5 6))))
(defun lt-always (list) (loop for x in list always (evenp x)))
(defun lt-never (list) (loop for x in list never (> x 100)))
(defun lt-nested (rows) (loop for r in rows thereis (loop for x in r thereis (eq x :hit))))
(defun lt-nested2 (rows) (loop for r in rows always (loop for x in r thereis (eql x 1))))
(defun lt-setq (x) (let ((v 99)) (when (setq v (zerop x)) (return-from lt-setq (list :yes v))) (list :no v)))
(defvar *lt-special* 7)
(defun lt-setq-special (x) (when (setq *lt-special* (consp x)) (return-from lt-setq-special *lt-special*)) *lt-special*)
(defun lt-shadow (x) (flet ((consp (y) (and y 42))) (let ((v 0)) (if (setq v (consp x)) v :no))))

(deftest loop-thereis.values
  (let ((a (make-string 5 :initial-element #\a)) (b (make-string 5 :initial-element #\a)) (c (make-string 5 :initial-element #\a)))
    (setf (char b 0) (code-char #xd800) (char c 4) (code-char #xdbff))
    (list (lt-surr (make-string 0) 0 0) (lt-surr a 0 5) (lt-surr b 0 5) (lt-surr c 0 5) (lt-surr c 0 4)
          (lt-surr b 1 5) (lt-direct (make-string 3 :initial-element #\A) 0 3) (lt-direct a 0 5)
          (lt-direct (make-string 0) 0 0)))
  (nil nil t t nil nil t nil nil))

(deftest loop-thereis.non-boolean-values-are-kept
  (list (lt-find '(1 2 3 4)) (lt-find '(1 2)) (lt-find nil) (lt-member '(1 5 7)) (lt-member '(1 2)))
  (30 nil nil (5 6) nil))

(deftest loop-thereis.always-never-nested-empty
  (list (lt-always '(2 4 6)) (lt-always '(2 3)) (lt-always nil) (lt-never '(1 2 3)) (lt-never '(1 200)) (lt-never nil)
        (lt-nested '((1 2) (3 :hit))) (lt-nested '((1) (2))) (lt-nested nil) (lt-nested2 '((1) (0 1))) (lt-nested2 '((1) (0))))
  (t nil t t nil t t nil nil t nil))

(deftest loop-thereis.setq-in-a-test
  (list (lt-setq 0) (lt-setq 5) (lt-setq-special '(1)) (lt-setq-special 3) (lt-shadow 1) (lt-shadow nil))
  ((:yes t) (:no nil) t nil 42 :no))

(deftest loop-thereis.boolean-valued-functions-return-t-or-nil
  (let ((bad nil))
    (dolist (f '((< 1 2) (< 2 1) (> 2 1) (<= 1 1) (>= 1 2) (= 1 1) (= 1 2) (/= 1 2) (/= 1 1) (eq 'a 'a) (eq 'a 'b)
                 (eql 1 1) (eql 1 2) (equal "a" "a") (equal "a" "b") (equalp "a" "A") (equalp 1 2) (not nil) (not 1)
                 (null nil) (null 1) (atom 1) (atom (list 1)) (consp (list 1)) (consp 1) (listp nil) (listp 1)
                 (symbolp 'a) (symbolp 1) (numberp 1) (numberp 'a) (integerp 1) (integerp 1.5) (characterp #\a)
                 (characterp 1) (stringp "a") (stringp 1) (functionp #'car) (functionp 1) (zerop 0) (zerop 1)
                 (plusp 1) (plusp -1) (minusp -1) (minusp 1) (evenp 2) (evenp 3) (oddp 3) (oddp 2)
                 (char= #\a #\a) (char= #\a #\b) (char< #\a #\b) (char< #\b #\a) (char> #\b #\a) (char> #\a #\b)
                 (char<= #\a #\a) (char<= #\b #\a) (char>= #\a #\a) (char>= #\a #\b)
                 (< 1 2 3) (<= 1 2 2) (= 1 1 1) (char< #\a #\b #\c)))
      (let ((r (eval f)))
        (unless (or (eq r t) (eq r nil)) (push (list f r) bad))))
    bad)
  nil)

(deftest-emitting-only loop-thereis.shape
  (list (and (search "IsTruthy" (lt-sil #'lt-surr)) t) (and (search "IsTruthy" (lt-sil #'lt-direct)) t)
        (and (search "IsTruthy" (lt-sil #'lt-find)) t) (and (search "IsTruthy" (lt-sil #'lt-member)) t))
  (nil nil t t))
