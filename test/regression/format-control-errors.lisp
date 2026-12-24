;;; FORMAT control errors CLHS 22.3 makes: ~:[ takes exactly two clauses, ~? needs its argument list, a
;;; modifier may not be repeated. The near-valid forms keep working.

(defmacro %fce (form) `(handler-case (list :ok ,form) (error () (list :error))))

(deftest format-control-errors.errors
  (list (%fce (format nil "~:[a~]" nil))
        (%fce (format nil "~:[a~]" t))
        (%fce (format nil "~:[a~;b~;c~]" t))
        (%fce (format nil "~? " "x"))
        (%fce (format nil "~?" "x"))
        (%fce (format nil "~::A" 1))
        (%fce (format nil "~@@A" 1))
        (%fce (format nil "~::@S" 1)))
  ((:error) (:error) (:error) (:error) (:error) (:error) (:error) (:error)))

(deftest format-control-errors.valid
  (list (%fce (format nil "~:[a~;b~]" t))
        (%fce (format nil "~:[a~;b~]" nil))
        (%fce (format nil "~@[x~A~]" 3))
        (%fce (format nil "~@[x~]" nil))
        (%fce (format nil "~[a~;b~;c~]" 1))
        (%fce (format nil "~[a~;b~:;c~]" 7))
        (%fce (format nil "~? " "x" nil))
        (%fce (format nil "~?" "~A-~A" '(1 2)))
        (%fce (format nil "~@? " "x"))
        (%fce (format nil "~@?" "~A" 5))
        (%fce (format nil "~:@A" nil))
        (%fce (format nil "~@:A" nil))
        (%fce (format nil "~:S" nil)))
  ((:ok "b") (:ok "a") (:ok "x3") (:ok "") (:ok "b") (:ok "c") (:ok "x ") (:ok "1-2")
   (:ok "x ") (:ok "5") (:ok "()") (:ok "()") (:ok "()")))
