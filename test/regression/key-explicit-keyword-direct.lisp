;;; A &key parameter written ((:kw var) default) names a keyword in the KEYWORD package, so a function
;;; and a method with only such or plain keys get the typed entries (no keyword = required only, one
;;; pair = required + 2) like a plain &key: no argument array per call.

(defvar *kxd-special* :unset)
(defun kxd-f (a &key (start 0) ((:end e) (+ start 10)) ((:real-start-pos *kxd-special*) nil) ((:flag f) nil f-p))
  (list a start e *kxd-special* f f-p))

(defgeneric kxd-g (o a &key start end))
(defmethod kxd-g ((o integer) a &key (start 0) ((:end e) 5)) (list o a start e))

(defun kxd-sink (thunk) (funcall thunk))

(deftest key-explicit-keyword-direct.values
  (list (kxd-f 1)
        (kxd-f 1 :start 3)
        (kxd-f 1 :end 7)
        (kxd-f 1 :real-start-pos 9)
        (kxd-f 1 :flag nil)
        (kxd-f 1 :start 2 :end 4 :real-start-pos 5 :flag t)
        *kxd-special*)
  ((1 0 10 nil nil nil)
   (1 3 13 nil nil nil)
   (1 0 7 nil nil nil)
   (1 0 10 9 nil nil)
   (1 0 10 nil nil t)
   (1 2 4 5 t t)
   :unset))

(deftest key-explicit-keyword-direct.method-values
  (list (kxd-g 1 2) (kxd-g 1 2 :start 3) (kxd-g 1 2 :end 9) (kxd-g 1 2 :start 3 :end 9))
  ((1 2 0 5) (1 2 3 5) (1 2 0 9) (1 2 3 9)))

(deftest key-explicit-keyword-direct.errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (err (lambda () (kxd-f 1 :bogus 2)))
          (err (lambda () (kxd-f 1 :start)))
          (err (lambda () (kxd-f 1 'cl-user::start 2)))
          (err (lambda () (kxd-f 1 :bogus 2 :allow-other-keys t)))
          (err (lambda () (kxd-g 1 2 :bogus 3)))))
  (:error :error :error :no-error :error))

(deftest-compiled-only key-explicit-keyword-direct.no-array-per-call
  (let ((rows nil))
    ;; The result list is 6 conses (192 B) for the defun and 4 (128 B) for the method; an argument
    ;; array is 56 B more, so the budgets sit between the two.
    (dolist (spec (list (list "defun, no keyword" 230 (lambda () (kxd-f 1)))
                        (list "defun, one pair" 230 (lambda () (kxd-f 1 :start 3)))
                        (list "method, one pair" 150 (lambda () (kxd-g 1 2 :start 3)))))
      (funcall (third spec))
      (let ((got (/ (min-allocated-bytes (lambda () (dotimes (i 1000) (kxd-sink (third spec)))) 5)
                    1000.0)))
        (when (> got (second spec)) (push (list (first spec) got) rows))))
    rows)
  nil)
