;;; The direct POSITION entries answer a character in a string before the
;;; keyword parser and general sequence dispatch, with and without :START.

(defun %position-string-fast-hits ()
  (dotnet:static "DotCL.Runtime" "PositionStringFastPathHits"))

(deftest position-string-start-fast-path.values
  (list (position #\- "abc-def")
        (position #\a "abc-def")
        (position #\f "abc-def")
        (position #\z "abc-def")
        (position #\- "")
        (position #\- "abc-def" :start 0)
        (position #\- "abc-def" :start 2)
        (position #\- "abc-def" :start 4)
        (position #\- "abc-def" :start nil)
        (position #\a "abc-def" :start 1)
        (position #\c "abc-def" :start 3)
        (position #\- "abc-def" :start 7)
        (position #\- "abc-def" :from-end t)
        (position #\Space "abc def" :start 3)
        (position (code-char 955)
                  (concatenate 'string "a" (string (code-char 955)) "b")
                  :start 1)
        (position #\- "abc-def" :start 3 :allow-other-keys t))
  (3 0 6 nil nil 3 3 nil 3 nil nil nil 3 3 1 3))

(deftest position-string-start-fast-path.errors
  (list (handler-case (position #\- "abc-def" :start -1) (error () :error))
        (handler-case (position #\- "abc-def" :start 8) (error () :error))
        (handler-case (position #\- "abc-def" :start (expt 2 40)) (error () :error))
        (handler-case (position #\- "abc-def" :start "x") (error () :error))
        (handler-case (position #\- "abc-def" :bogus 1) (error () :error)))
  (:error :error :error :error :error))

(deftest position-string-start-fast-path.direct-entry
  (let* ((dash (concatenate 'string "abc" "-def"))
         (space (concatenate 'string "abc" " " "def"))
         (before (%position-string-fast-hits))
         (results (list (position #\- dash)
                        (position #\- dash :start 4)
                        (position #\a dash :start 1)
                        (position #\Space space :start 3)))
         (hits (- (%position-string-fast-hits) before)))
    (list results (>= hits 4)))
  ((3 nil nil 3) t))

;; Strings that are not plain LispStrings (a fill-pointer string, a base string, a displaced one), :END / :FROM-END / :TEST, other items
;; and sequences, the bounds of :START, surrogate halves. The values are those of SBCL.
(deftest position-string-start-fast-path.boundaries
  (let ((fp (make-array 6 :element-type 'character :adjustable t :fill-pointer 4 :initial-contents "ab-cde"))
        (base (make-string 5 :element-type 'base-char :initial-element #\x))
        (disp (make-array 4 :element-type 'character :displaced-to (make-string 8 :initial-element #\q) :displaced-index-offset 2)))
    (setf (char base 3) #\-)
    (flet ((e (thunk) (handler-case (funcall thunk) (error () :error))))
      (list (position #\- fp) (position #\- fp :start 3) (position #\e fp) (position #\e fp :start 1)
            (position #\- base) (position #\- base :start 4) (position #\q disp :start 2)
            (position #\a "banana" :start 2) (position #\a "banana" :start 2 :end 4) (position #\a "banana" :start 2 :from-end t)
            (position #\A "banana" :start 1) (position #\a "banana" :start 6) (position #\a "banana" :start 2 :test #'char-equal)
            (position 97 "banana" :start 1) (position "a" "banana" :start 1) (position #\a #(#\b #\a) :start 1)
            (position #\a '(#\b #\a) :start 1) (e (lambda () (position #\a "banana" :start 7)))
            (e (lambda () (position #\a "banana" :start -1))) (e (lambda () (position #\a "banana" :start 1.5)))
            (position #\a "banana" :start 5)
            (position (code-char #xD83D) (coerce (list #\a (code-char #xD83D) (code-char #xDE00)) 'string) :start 1)
            (position #\- "a-b-c" :start 2) (position #\- "a-b-c" :start 4))))
  (2 nil nil nil 3 nil 2 3 3 5 nil nil 3 nil nil 1 1 :error :error :error 5 1 3 nil))
