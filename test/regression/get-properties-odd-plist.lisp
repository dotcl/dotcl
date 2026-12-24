;;; GET-PROPERTIES on a plist with an indicator and no value after it is a type-error when the walk
;;; reaches it; a well-formed plist, an indicator found before the bad part, and an empty plist are
;;; unchanged.

(defun %gpo-error-p (thunk)
  (handler-case (progn (funcall thunk) nil) (type-error () t)))

(deftest get-properties-odd-plist.malformed
  (list (%gpo-error-p (lambda () (get-properties '(a 1 b) '(b))))
        (%gpo-error-p (lambda () (get-properties '(a) '(a))))
        (%gpo-error-p (lambda () (get-properties '(a 1 b) '(c))))
        (%gpo-error-p (lambda () (get-properties '(a 1 . b) '(c))))
        (%gpo-error-p (lambda () (get-properties '(a 1 b 2) 5))))
  (t t t t t))

(deftest get-properties-odd-plist.well-formed
  (list (multiple-value-list (get-properties '(a 1 b 2) '(b)))
        (multiple-value-list (get-properties '(a 1 b) '(a)))
        (multiple-value-list (get-properties '(x 1 y 2 z 3) '(z y)))
        (multiple-value-list (get-properties '(a 1 b 2) '(c)))
        (multiple-value-list (get-properties nil '(a)))
        (multiple-value-list (get-properties '(:a 1 :b nil) '(:b))))
  ((b 2 (b 2)) (a 1 (a 1 b)) (y 2 (y 2 z 3)) (nil nil nil) (nil nil nil) (:b nil (:b nil))))

;;; The datum of the type-error is the part that is not a cons, never the whole plist (a dotted list
;;; is still of type LIST, which ansi-test GET-PROPERTIES.ERROR.5/.6 check).
(deftest get-properties-odd-plist.datum
  (flet ((datum (plist inds)
           (handler-case (progn (get-properties plist inds) :no-error)
             (type-error (e) (list (type-error-datum e) (typep (type-error-datum e) (type-error-expected-type e)))))))
    (list (datum '(a 1 b 2 c 3 . d) '(x y))
          (datum '(a 1 b 2 c . d) '(x y))
          (datum '(a 1 b) '(c))))
  ((d nil) (d nil) (nil nil)))
