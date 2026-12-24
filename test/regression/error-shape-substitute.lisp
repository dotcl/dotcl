;;; SUBSTITUTE into a string with a non-character NEWITEM: the TYPE-ERROR names that item as
;;; its datum and CHARACTER as the expected type, on every path (whole string, :start / :end,
;;; :count, :from-end, the -IF forms and the destructive NSUBSTITUTE).

(defun %essub-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))))

(deftest error-shape-substitute.non-character-newitem
  (list (%essub-error (lambda () (substitute 1 #\a "banana")))
        (%essub-error (lambda () (substitute 1 #\a "banana" :from-end t)))
        (%essub-error (lambda () (substitute 1 #\a "banana" :count 1)))
        (%essub-error (lambda () (substitute 1 #\a "banana" :start 1 :end 3)))
        (%essub-error (lambda () (substitute-if 1 #'alpha-char-p "banana")))
        (%essub-error (lambda () (nsubstitute 1 #\a (copy-seq "banana")))))
  ((1 character) (1 character) (1 character) (1 character) (1 character) (1 character)))

;;; A non-character NEWITEM is only an error when something is replaced, and characters work.
(deftest error-shape-substitute.valid-inputs
  (list (substitute 1 #\z "banana")
        (substitute #\x #\a "banana")
        (substitute #\x #\a "banana" :start 1 :end 3)
        (substitute #\x #\a "banana" :from-end t :count 1)
        (substitute #\x #\a "")
        (substitute 1 2 '(2 3))
        (coerce (substitute 1 #\a #(#\a #\b)) (quote list)))
  ("banana" "bxnxnx" "bxnana" "bananx" "" (1 3) (1 #\b)))
