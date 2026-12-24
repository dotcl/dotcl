;;; MAKE-RANDOM-STATE with an argument that is not a random state, T or NIL names
;;; (OR RANDOM-STATE BOOLEAN) as the expected type (it was NIL).

(defmacro %terst (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-make-random-state.bad-argument
  (list (%terst (make-random-state 5)) (%terst (make-random-state 'a)) (%terst (make-random-state "s"))
        (%terst (make-random-state 1.5)))
  ((5 (or random-state boolean)) (a (or random-state boolean)) ("s" (or random-state boolean))
   (1.5 (or random-state boolean))))

(deftest type-error-make-random-state.still-works
  (list (random-state-p (make-random-state)) (random-state-p (make-random-state t))
        (random-state-p (make-random-state nil)) (random-state-p (make-random-state *random-state*)))
  (t t t t))
