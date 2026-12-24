;;; REMOVE-DUPLICATES / DELETE-DUPLICATES with :TEST #'STRING= on more than 16 elements whose keys are all
;;; strings use a table of the strings instead of comparing pairs. Keys that are symbols, characters or
;;; not designators at all take the pairwise scan. The expected answers are those of SBCL.

(defun %rds-names (n) (loop for i below n collect (format nil "n~D" (mod (* i 7) 11))))
(defstruct rds-item name v)
(defun %rds-items (n) (loop for i below n collect (make-rds-item :name (format nil "k~D" (mod (* i 5) 9)) :v i)))
(defun %rds-run (thunk) (handler-case (funcall thunk) (type-error () :type-error) (error () :error)))

(deftest remove-duplicates-string=.hash-path
  (list
   (remove-duplicates (%rds-names 30) :test #'string=)
   (remove-duplicates (%rds-names 30) :test #'string= :from-end t)
   (coerce (remove-duplicates (coerce (%rds-names 30) 'vector) :test #'string=) 'list)
   (remove-duplicates (%rds-names 30) :test #'string= :start 5 :end 25 :from-end t)
   (mapcar #'rds-item-v (remove-duplicates (%rds-items 40) :test #'string= :key #'rds-item-name))
   (mapcar #'rds-item-v (remove-duplicates (%rds-items 40) :test #'string= :key #'rds-item-name :from-end t))
   (remove-duplicates (append (%rds-names 20) (list "N1" "n1" "")) :test #'string=)
   (length (delete-duplicates (copy-list (%rds-names 100)) :test #'string=))
   (length (delete-duplicates (coerce (%rds-names 100) 'vector) :test #'string= :from-end t))
   (length (remove-duplicates (%rds-names 17) :test #'string=))
   (length (remove-duplicates (%rds-names 16) :test #'string=)))
  (("n1" "n8" "n4" "n0" "n7" "n3" "n10" "n6" "n2" "n9" "n5")
 ("n0" "n7" "n3" "n10" "n6" "n2" "n9" "n5" "n1" "n8" "n4")
 ("n1" "n8" "n4" "n0" "n7" "n3" "n10" "n6" "n2" "n9" "n5")
 ("n0" "n7" "n3" "n10" "n6" "n2" "n9" "n5" "n1" "n8" "n4" "n0" "n7" "n3" "n10" "n6" "n10" "n6" "n2"
  "n9" "n5")
 (31 32 33 34 35 36 37 38 39) (0 1 2 3 4 5 6 7 8)
 ("n8" "n4" "n0" "n7" "n3" "n10" "n6" "n2" "n9" "n5" "N1" "n1" "") 11 11 11 11)
)

(deftest remove-duplicates-string=.designators-and-errors
  (list
   (length (%rds-run (lambda () (remove-duplicates (append (%rds-names 20) (list 'n1 "n1")) :test #'string=))))
   (%rds-run (lambda () (remove-duplicates (append (%rds-names 20) (list 5)) :test #'string=))))
  (12 :type-error))

(defun %rds-err (thunk)
  (handler-case (funcall thunk) (type-error (e) (list :type-error (type-error-datum e))) (error (e) (type-of e))))

(deftest remove-duplicates-string=.test-not-and-error-data
  ;; :TEST-NOT keeps the pairwise scan; a key that is not a string designator signals the TYPE-ERROR with
  ;; the same datum as before, wherever it sits and whichever way the scan goes.
  (list
   (length (remove-duplicates (%rds-names 30) :test-not #'string=))
   (remove-duplicates (subseq (%rds-names 30) 0 20) :test-not #'string= :from-end t)
   (%rds-err (lambda () (remove-duplicates (append (%rds-names 20) (list 5)) :test #'string=)))
   (%rds-err (lambda () (remove-duplicates (append (%rds-names 20) (list 7 8)) :test #'string= :from-end t)))
   (%rds-err (lambda () (remove-duplicates (%rds-names 20) :test #'string= :key #'length)))
   (%rds-err (lambda () (remove-duplicates (append (list 1.5) (%rds-names 20)) :test #'string=)))
   (length (remove-duplicates (append (%rds-names 20) (list #\a #\a)) :test #'string=)))
  (1 ("n0" "n0") (:type-error 5) (:type-error 7) (:type-error 2) (:type-error 1.5) 12))
