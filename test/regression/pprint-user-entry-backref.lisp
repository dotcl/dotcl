;;; Under a pprint dispatch table that has a user entry for conses (or for structures), *PRINT-CIRCLE* labels the
;;; first print of a shared or circular object #n= and every later one #n#, wherever the object is met: as an element
;;; of a list that no entry claims, of a vector, of a structure, or inside another logical block. The function of an
;;; entry prints the object, never the reference to it.

(defun ppb-brace (s x)
  (pprint-logical-block (s x :prefix "{" :suffix "}")
    (loop (pprint-exit-if-list-exhausted)
          (write (pprint-pop) :stream s)
          (pprint-exit-if-list-exhausted)
          (write-char #\Space s))))

(defstruct ppb-pt a b)

(defun ppb-show (type form &key (circle t))
  (let ((*print-pretty* t) (*print-circle* circle) (table (copy-pprint-dispatch nil)))
    (set-pprint-dispatch type 'ppb-brace 0 table)
    (let ((*print-pprint-dispatch* table))
      (write-to-string (eval form)))))

(deftest pprint-backref.shared-cons-in-containers
  (list (ppb-show 'cons '(let ((x (list 1 2))) (list x x)))
        (ppb-show 'cons '(let ((x (list 1 2))) (vector x x)))
        (ppb-show 'cons '(let ((x (list 1 2))) (make-ppb-pt :a x :b x)))
        (ppb-show '(cons (member foo)) '(let ((x (list 'foo 1))) (list x x)))
        (ppb-show '(cons (member foo)) '(let ((x (list 'foo 1))) (vector x x)))
        (ppb-show '(cons (member foo)) '(let ((x (list 'foo 1))) (list (list x) (list x x)))))
  ("{#1={1 2} #1#}" "#(#1={1 2} #1#)" "#S(PPB-PT :A #1={1 2} :B #1#)"
   "(#1={FOO 1} #1#)" "#(#1={FOO 1} #1#)" "((#1={FOO 1}) (#1# #1#))"))

(deftest pprint-backref.circular-lists
  (list (ppb-show 'cons '(let ((c (list 1 2))) (setf (cddr c) c) c))
        (ppb-show 'cons '(let ((c (list 1 2))) (setf (cddr c) c) (list 0 c)))
        (ppb-show 'cons '(let ((c (list 1 2))) (setf (cddr c) c) (list c c)))
        (ppb-show 'cons '(let ((c (list 1 2))) (setf (cddr c) c) (list c (list c)))))
  ("#1={1 2 . #1#}" "{0 #1={1 2 . #1#}}" "{#1={1 2 . #1#} #1#}" "{#1={1 2 . #1#} {#1#}}"))

(deftest pprint-backref.nested-blocks
  (list (ppb-show 'cons '(let ((x (list 1 2))) (list (list x) (list x))))
        (ppb-show 'cons '(let ((x (list 1 2))) (list (vector x) (vector x))))
        (let ((*print-pretty* t) (*print-circle* t) (x (list 1 2)))
          (write-to-string (list x (list x)) :pprint-dispatch (let ((tb (copy-pprint-dispatch nil))) (set-pprint-dispatch 'cons 'ppb-brace 0 tb) tb))))
  ("{{#1={1 2}} {#1#}}" "{#(#1={1 2}) #(#1#)}" "{#1={1 2} {#1#}}"))

(defun ppb-pt-text (s x) (declare (ignore x)) (write-string "<pt>" s))

(deftest pprint-backref.entry-for-a-type-that-is-not-cons
  (flet ((show (form)
           (let ((*print-pretty* t) (*print-circle* t) (table (copy-pprint-dispatch nil)))
             (set-pprint-dispatch 'ppb-pt 'ppb-pt-text 0 table)
             (let ((*print-pprint-dispatch* table)) (write-to-string (eval form))))))
    (list (show '(let ((p (make-ppb-pt :a 1 :b 2))) (list p p)))
          (show '(let ((p (make-ppb-pt :a 1 :b 2))) (vector p p)))
          (show '(list (make-ppb-pt) (make-ppb-pt)))))
  ("(#1=<pt> #1#)" "#(#1=<pt> #1#)" "(<pt> <pt>)"))

(deftest pprint-backref.no-circle-no-labels
  (list (ppb-show 'cons '(let ((x (list 1 2))) (list x x)) :circle nil)
        (ppb-show 'cons '(let ((x (list 1 2))) (vector x x)) :circle nil)
        (ppb-show '(cons (member foo)) '(let ((x (list 'foo 1))) (list x x)) :circle nil)
        (ppb-show 'cons '(let ((x (list 1 2))) (list x (list 3 x))) :circle nil))
  ("{{1 2} {1 2}}" "#({1 2} {1 2})" "({FOO 1} {FOO 1})" "{{1 2} {3 {1 2}}}"))

(deftest pprint-backref.unshared-objects-have-no-labels
  (list (ppb-show 'cons '(list (list 1) (list 2) (vector (list 3))))
        (ppb-show '(cons (member foo)) '(list (list 'foo 1) (list 'foo 2))))
  ("{{1} {2} #({3})}" "({FOO 1} {FOO 2})"))
