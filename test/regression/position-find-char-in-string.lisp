;;; POSITION and FIND of a character in a string with the default test (or CHAR= / EQL) search the
;;; characters with the vectorized span search: the same answers as a plain loop for every start, end
;;; and direction, empty strings, one character, surrogate halves, characters without case, special case
;;; letters, and strings that are not simple.

(defun %pfc-ref (c s start end from-end)
  (let ((end (or end (length s))))
    (if from-end
        (loop for i from (1- end) downto start when (char= (char s i) c) return i)
        (loop for i from start below end when (char= (char s i) c) return i))))

(defun %pfc-strings ()
  (list "" "a" "ab" "aXbXc" "XXXX" "hello world, hello"
        (coerce (list (code-char #xd83d) (code-char #xde00) #\a (code-char #xd83d) (code-char #xde01)) 'string)
        (coerce (list (code-char #x3042) (code-char #x3044) (code-char #x3042)) 'string)
        (coerce (list (code-char #xdf) #\s (code-char #x130) #\i (code-char #x131) (code-char #xdf)) 'string)
        (make-string 70 :initial-element #\a)
        (let ((s (make-string 300 :initial-element #\b))) (setf (char s 200) #\z) s)
        (make-string 40 :element-type 'base-char :initial-element #\q)
        (let ((a (make-array 10 :element-type 'character :fill-pointer 6 :initial-element #\k)))
          (setf (char a 2) #\m) (setf (char a 8) #\m) a)
        (let ((base (make-string 20 :initial-element #\d)))
          (setf (char base 7) #\y)
          (make-array 10 :element-type 'character :displaced-to base :displaced-index-offset 4))))

(defun %pfc-chars ()
  (list #\a #\b #\X #\z #\q #\k #\m #\y #\d #\s #\i (code-char #x3042) (code-char #xdf) (code-char #x130)
        (code-char #x131) (code-char #xd83d) (code-char #xde00) #\Space #\,))

(deftest position-find-char-in-string.same-as-loop
  (let ((bad '()))
    (dolist (s (%pfc-strings))
      (dolist (c (%pfc-chars))
        (let ((n (length s)))
          (dolist (start (remove-duplicates (list 0 1 (min 2 n) (floor n 2) n)))
            (dolist (end (remove-duplicates (list nil n (floor n 2) start)))
              (when (and (<= start n) (<= start (or end n)))
                (dolist (fe '(nil t))
                  (let ((want (%pfc-ref c s start end fe))
                        (got-p (position c s :start start :end end :from-end fe))
                        (got-f (find c s :start start :end end :from-end fe))
                        (got-t (position c s :start start :end end :from-end fe :test #'char=))
                        (got-e (position c s :start start :end end :from-end fe :test #'eql)))
                    (unless (and (eql want got-p) (eql got-t want) (eql got-e want)
                                 (eql got-f (and want c)))
                      (push (list s c start end fe want got-p got-f got-t got-e) bad))))))))))
    bad)
  nil)

(deftest position-find-char-in-string.bounds-errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (err (lambda () (position #\a "abc" :start 4)))
          (err (lambda () (position #\a "abc" :end 4)))
          (err (lambda () (position #\a "abc" :start 2 :end 1)))
          (err (lambda () (find #\a "abc" :start 3 :end 4)))
          (position #\a "abc" :start 3) (position #\a "" :from-end t)))
  (:error :error :error :error nil nil))

(deftest position-find-char-in-string.case-folding-is-unchanged
  (list (position #\a "xxA" :test #'char-equal) (position #\A "xxa" :test #'char-equal :from-end t)
        (find #\a "xxA" :test #'char-equal) (position #\i (coerce (list (code-char #x130) #\i) 'string) :test #'char-equal)
        (count #\a "aAaA") (count #\a "aAaA" :test #'char-equal))
  (2 2 #\A 1 2 4))

(defun %pfc-hits () (dotnet:static "DotCL.Runtime" "StringSpanSearches"))

(deftest-compiled-only position-find-char-in-string.span-search-used
  (let ((s (make-string 1000 :initial-element #\a)) (before (%pfc-hits)))
    (dotimes (i 100) (position #\z s) (find #\z s) (position #\a s :from-end t))
    ;; case folding keeps its own loop and does not count
    (dotimes (i 10) (position #\z s :test #'char-equal))
    (- (%pfc-hits) before))
  300)
