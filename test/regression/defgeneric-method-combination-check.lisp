;;; DEFGENERIC checks its :METHOD-COMBINATION: an undefined name, or options a short-form combination
;;; does not take, is an error at the DEFGENERIC; the standard combinations and the order options pass.

(define-method-combination mcc-sum :operator + :identity-with-one-argument t)

(define-method-combination mcc-long (&optional (order :most-specific-first)) ((all *))
  (:arguments x)
  `(progn ,@(mapcar (lambda (m) `(call-method ,m)) all)))

(defmacro %mc-err (form)
  `(handler-case (progn (eval ',form) :ok) (error () :error)))

(deftest defgeneric-mc-check.undefined-name
  (list (%mc-err (defgeneric mcc-g1 (x) (:method-combination no-such-combination-xyz)))
        (%mc-err (defgeneric mcc-g2 (x) (:method-combination no-such-combination-xyz :most-specific-last))))
  (:error :error))

(deftest defgeneric-mc-check.bad-options
  (list (%mc-err (defgeneric mcc-g3 (x) (:method-combination + :bogus-option)))
        (%mc-err (defgeneric mcc-g4 (x) (:method-combination + :most-specific-last :most-specific-first)))
        (%mc-err (defgeneric mcc-g5 (x) (:method-combination + 5)))
        (%mc-err (defgeneric mcc-g6 (x) (:method-combination mcc-sum :bogus)))
        (%mc-err (defgeneric mcc-g7 (x) (:method-combination standard :most-specific-last))))
  (:error :error :error :error :error))

(deftest defgeneric-mc-check.valid-combinations
  (list (%mc-err (defgeneric mcc-v1 (x) (:method-combination +)))
        (%mc-err (defgeneric mcc-v2 (x) (:method-combination + :most-specific-last)))
        (%mc-err (defgeneric mcc-v3 (x) (:method-combination and :most-specific-first)))
        (%mc-err (defgeneric mcc-v4 (x) (:method-combination list)))
        (%mc-err (defgeneric mcc-v5 (x) (:method-combination append :most-specific-last)))
        (%mc-err (defgeneric mcc-v6 (x) (:method-combination or)))
        (%mc-err (defgeneric mcc-v7 (x) (:method-combination nconc)))
        (%mc-err (defgeneric mcc-v8 (x) (:method-combination max)))
        (%mc-err (defgeneric mcc-v9 (x) (:method-combination min :most-specific-first)))
        (%mc-err (defgeneric mcc-v10 (x) (:method-combination progn)))
        (%mc-err (defgeneric mcc-v11 (x) (:method-combination standard)))
        (%mc-err (defgeneric mcc-v12 (x))))
  (:ok :ok :ok :ok :ok :ok :ok :ok :ok :ok :ok :ok))

(deftest defgeneric-mc-check.user-defined-combinations
  (list (%mc-err (defgeneric mcc-u1 (x) (:method-combination mcc-sum)))
        (%mc-err (defgeneric mcc-u2 (x) (:method-combination mcc-sum :most-specific-last)))
        (%mc-err (defgeneric mcc-u3 (x) (:method-combination mcc-long :most-specific-last))))
  (:ok :ok :ok))

(deftest defgeneric-mc-check.still-dispatches
  (progn
    (defgeneric mcc-d1 (x) (:method-combination + :most-specific-last))
    (defmethod mcc-d1 + ((x integer)) 1)
    (defmethod mcc-d1 + ((x number)) 10)
    (defgeneric mcc-d2 (x) (:method-combination mcc-sum))
    (defmethod mcc-d2 mcc-sum ((x integer)) 2)
    (defmethod mcc-d2 mcc-sum ((x number)) 20)
    (list (mcc-d1 5) (mcc-d2 5)))
  (11 22))
