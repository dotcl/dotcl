;;; CASE with a long list of characters, integers or symbols as the keys of one clause answers like a
;;; list of EQL tests, for keys that match, keys that are of another type, and the clauses after it.

(defun %cmk-char (c)
  (case c
    ((#\{ #\[ #\] #\} #\" #\: #\,) :punct)
    ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\-) :number)
    (#\a :a)
    (t :other)))

(defun %cmk-int (n)
  (case n
    ((1 2 3 4 5 6 7 8 9 10) :small)
    ((100 200 300 400 500 600 700 800) :hundreds)
    ((-1 -2 -3 -4 -5 -6 -7) :negative)
    (t :other)))

(defun %cmk-sym (s)
  (case s
    ((:a :b :c :d :e :f :g :h) :first)
    ((x y z u v w q) :second)
    ((nil) :nil)
    (t :other)))

(defun %cmk-mixed (x)
  (case x
    ((#\a 1 :k "no" 2.5 nil t y z w) :hit)
    (t :miss)))

(deftest case-many-atom-keys.characters
  (mapcar #'%cmk-char (list #\{ #\, #\" #\0 #\9 #\- #\a #\z #\Space 1 "{" nil 'a))
  (:punct :punct :punct :number :number :number :a :other :other :other :other :other :other))

(deftest case-many-atom-keys.integers
  (mapcar #'%cmk-int (list 1 10 11 100 800 801 -1 -7 -8 0 1.0 #\a "1" nil (expt 2 70)))
  (:small :small :other :hundreds :hundreds :other :negative :negative :other :other :other :other :other :other :other))

(deftest case-many-atom-keys.symbols
  (mapcar #'%cmk-sym (list :a :h :i 'x 'q 'p nil t "x" 1))
  (:first :first :other :second :second :other :nil :other :other :other))

(deftest case-many-atom-keys.mixed-kinds-in-one-list
  (mapcar #'%cmk-mixed (list #\a 1 :k "no" 2.5 nil t 'y 'z 'w 2 'k #\b 2.5d0))
  (:hit :hit :hit :miss :hit :hit :hit :hit :hit :hit :miss :miss :miss :miss))
