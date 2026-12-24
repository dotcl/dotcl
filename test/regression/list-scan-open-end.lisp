;;; FIND, POSITION, COUNT and their -IF forms over a list without :END do not measure the list first: the scan
;;; stops at the match or at the end. Values and errors are those of the measured scan, and those of SBCL.

(defun %lso-outcome (thunk)
  (handler-case (funcall thunk)
    (type-error () :type-error)))

(defvar *lso-list* (list 1 2 3 2 5 2))

(deftest list-scan-open-end.find
  (let ((l *lso-list*))
    (mapcar (lambda (thunk) (%lso-outcome thunk))
            (list (lambda () (find 2 l)) (lambda () (find 2 l :start 2))
                  (lambda () (find 2 l :start 2 :end 3)) (lambda () (find 2 l :start 6))
                  (lambda () (find 2 l :start 7)) (lambda () (find 2 l :start -1))
                  (lambda () (find 2 l :end nil)) (lambda () (find 2 l :end 0))
                  (lambda () (find 9 l)) (lambda () (find 2 l :from-end t))
                  (lambda () (find 2 l :from-end t :start 4)) (lambda () (find 2 nil))
                  (lambda () (find 2 nil :start 1)) (lambda () (find 2 '(1 2) :start 1 :end 0)))))
  (2 2 nil nil :type-error :type-error 2 nil nil 2 2 nil :type-error :type-error))

(deftest list-scan-open-end.position
  (let ((l *lso-list*))
    (mapcar (lambda (thunk) (%lso-outcome thunk))
            (list (lambda () (position 2 l)) (lambda () (position 2 l :from-end t))
                  (lambda () (position 2 l :start 2)) (lambda () (position 2 l :start 6))
                  (lambda () (position 2 l :start 7)) (lambda () (position 9 l))
                  (lambda () (position 2 l :key #'1+)) (lambda () (position 3 l :key #'1+))
                  (lambda () (position 3 l :test #'<)) (lambda () (position 3 l :test-not #'=))
                  (lambda () (position 2 '(1 2) :start 2 :end 2)))))
  (1 5 3 nil :type-error nil 0 1 4 0 nil))

(deftest list-scan-open-end.if-forms
  (let ((l *lso-list*))
    (mapcar (lambda (thunk) (%lso-outcome thunk))
            (list (lambda () (find-if #'evenp l)) (lambda () (find-if #'evenp l :from-end t))
                  (lambda () (find-if-not #'evenp l)) (lambda () (find-if #'evenp l :start 7))
                  (lambda () (position-if #'evenp l)) (lambda () (position-if #'evenp l :from-end t))
                  (lambda () (position-if-not #'oddp l :from-end t))
                  (lambda () (position-if #'evenp l :start 3 :end 4))
                  (lambda () (position-if #'oddp 5)))))
  (2 2 1 :type-error 1 5 5 3 :type-error))

(deftest list-scan-open-end.count
  (let ((l *lso-list*))
    (mapcar (lambda (thunk) (%lso-outcome thunk))
            (list (lambda () (count 2 l)) (lambda () (count 2 l :start 2))
                  (lambda () (count 2 l :from-end t))
                  (lambda () (count 2 l :from-end t :key #'identity))
                  (lambda () (count 2 l :end 3)) (lambda () (count 2 l :start 7))
                  (lambda () (count-if #'evenp l)) (lambda () (count-if #'evenp l :from-end t))
                  (lambda () (count-if #'evenp l :start 1 :end 4))
                  (lambda () (count-if #'evenp l :start 7))
                  (lambda () (count 2 '(1 2) :start 2 :end 1)))))
  (3 2 3 3 1 :type-error 3 3 2 :type-error :type-error))

;; A dotted tail: an answer before it is returned, as SBCL does, and a scan that reaches it is an error.
(deftest list-scan-open-end.dotted-tail
  (let ((d (list* 1 2 3 4)))
    (mapcar (lambda (thunk) (%lso-outcome thunk))
            (list (lambda () (find 1 d)) (lambda () (position 1 d))
                  (lambda () (find 4 d)) (lambda () (find 9 d)) (lambda () (position 9 d))
                  (lambda () (count 1 d)) (lambda () (count-if #'oddp d))
                  (lambda () (find-if #'zerop d)) (lambda () (position-if #'zerop d)))))
  (1 0 :type-error :type-error :type-error :type-error :type-error :type-error :type-error))

;; The key is applied only to the elements the scan visits.
(deftest list-scan-open-end.key-calls
  (list (let ((n 0)) (find 9 '(1 2 3) :key (lambda (x) (incf n) x)) n)
        (let ((n 0)) (position 2 '(1 2 3 4) :key (lambda (x) (incf n) x)) n)
        (let ((n 0)) (count 2 '(1 2 3 4) :key (lambda (x) (incf n) x)) n)
        (let ((n 0)) (count-if (lambda (x) (incf n) (> x 1)) '(1 2 3 4)) n)
        (let ((n 0)) (find 5 '(1 2 3 4 5 6 7) :key (lambda (x) (incf n) x)) n))
  (3 2 4 4 5))

(deftest list-scan-open-end.long-list
  (let ((l (loop for i below 100000 collect i)))
    (list (position 5 l :key (lambda (x) x))
          (find 99999 l :test #'eql)
          (count 5 l :key (lambda (x) x))
          (position 99999 l :key (lambda (x) x))
          (position -1 l)))
  (5 99999 1 99999 nil))
