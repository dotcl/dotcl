;;; COERCE of a long list to a string, and the errors a dotted or non-character list still signals.

(defun %clsl-error-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (type-error () t)))

(deftest coerce-list-string-long.boundaries
  (loop for n in '(0 1 15 16 17 33 100)
        collect (let* ((l (loop for i below n collect (code-char (+ 97 (mod i 26)))))
                       (s (coerce l 'string))
                       (want (with-output-to-string (out)
                               (dolist (c l) (write-char c out)))))
                  (list n (length s) (string= s want) (simple-string-p s))))
  ((0 0 t t) (1 1 t t) (15 15 t t) (16 16 t t)
   (17 17 t t) (33 33 t t) (100 100 t t)))

(deftest coerce-list-string-long.dotted-and-non-character
  (let ((dotted (loop for i below 40 collect #\a))
        (bad (loop for i below 40 collect #\a)))
    (setf (cdr (last dotted)) 7)
    (setf (car (last bad)) 1)
    (list (%clsl-error-p (lambda () (coerce dotted 'string)))
          (%clsl-error-p (lambda () (coerce dotted 'simple-string)))
          (%clsl-error-p (lambda () (coerce bad 'string)))))
  (t t t))

(defun %clsl-string-of (&rest codes)
  (with-output-to-string (out)
    (dolist (c codes) (write-char (code-char c) out))))

(deftest coerce-list-string-long.unicode
  (let* ((codes '(955 12354 65535))
         (l (mapcar #'code-char codes))
         (s (coerce l 'string)))
    (list (string= s (apply #'%clsl-string-of codes)) (length s)))
  (t 3))

;; Boundaries around the 16-element probe, the other string types, and lists that never end.
(defun %clsl-chars (n) (loop for i below n collect (code-char (+ 97 (mod i 26)))))

(deftest coerce-list-string-long.dotted-at-the-probe-boundary
  (loop for n in '(1 14 15 16 17 31 32 33 64)
        collect (let ((l (%clsl-chars n)))
                  (setf (cdr (last l)) 7)
                  (%clsl-error-p (lambda () (coerce l 'string)))))
  (t t t t t t t t t))

(deftest coerce-list-string-long.non-character-anywhere
  (loop for n in '(1 15 16 17 33 70)
        collect (loop for pos in (list 0 (floor n 2) (1- n))
                      always (let ((l (%clsl-chars n)))
                               (setf (nth pos l) :x)
                               (%clsl-error-p (lambda () (coerce l 'string))))))
  (t t t t t t))

(deftest coerce-list-string-long.circular
  (list (let ((l (%clsl-chars 20))) (setf (cdr (last l)) l) (%clsl-error-p (lambda () (coerce l 'string))))
        (let ((l (%clsl-chars 20))) (setf (cdr (last l)) (cdr l)) (%clsl-error-p (lambda () (coerce l 'string))))
        (let ((l (%clsl-chars 3))) (setf (cdr (last l)) l) (%clsl-error-p (lambda () (coerce l 'string))))
        (let ((l (%clsl-chars 1))) (setf (cdr l) l) (%clsl-error-p (lambda () (coerce l 'string)))))
  (t t t t))

(deftest coerce-list-string-long.result-types
  (let ((l (%clsl-chars 40)))
    (list (stringp (coerce l 'string)) (stringp (coerce l 'simple-string))
          (string= (coerce l 'string) (coerce l 'simple-string))
          (string= (coerce l 'string) (coerce l '(vector character)))
          (length (coerce l '(string 40)))
          (%clsl-error-p (lambda () (coerce l '(string 41))))
          (equal (coerce nil 'string) "")
          (let ((s (coerce l 'string))) (setf (char s 0) #\Z) (list (char s 0) (car l)))))
  (t t t t 40 t t (#\Z #\a)))

(deftest coerce-list-string-long.list-is-not-modified
  (let* ((l (%clsl-chars 40)) (copy (copy-list l)))
    (coerce l 'string)
    (equal l copy))
  t)
