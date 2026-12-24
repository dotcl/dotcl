;;; OPEN with a :DIRECTION that is not :INPUT / :OUTPUT / :IO / :PROBE is a type-error
;;; (it was a plain error).

(defmacro %teo (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-open-direction.bad-values
  (list (%teo (open (merge-pathnames "dotcl-no-such-file-direction" (regression-temp-dir/)) :direction 5))
        (%teo (open (merge-pathnames "dotcl-no-such-file-direction" (regression-temp-dir/)) :direction 'a))
        (%teo (open (merge-pathnames "dotcl-no-such-file-direction" (regression-temp-dir/)) :direction nil)))
  ((5 (member :input :output :io :probe)) (a (member :input :output :io :probe))
   (nil (member :input :output :io :probe))))

(deftest type-error-open-direction.valid-values
  (let ((path (merge-pathnames "dotcl-open-direction-test.txt" (regression-temp-dir/))))
    (with-open-file (o path :direction :output :if-exists :supersede) (write-line "x" o))
    (prog1 (list (with-open-file (i path :direction :input) (read-line i))
                 (with-open-file (i path) (read-line i)))
      (delete-file path)))
  ("x" "x"))
