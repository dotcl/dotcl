;;; Only 0-9 are digits: decimal digits of other scripts are not digit-char-p, alphanumericp or
;;; parse-integer input (a listed deviation from SBCL).

(deftest ascii-only-digits.digit-char-p
  (list (digit-char-p (code-char #x663)) (digit-char-p (code-char #xFF13)) (digit-char-p #\7))
  (nil nil 7))

(deftest ascii-only-digits.alphanumericp
  (list (alphanumericp (code-char #x663)) (alphanumericp (code-char #xFF13)) (alphanumericp #\7)
        (alphanumericp #\a))
  (nil nil t t))

(deftest ascii-only-digits.parse-integer
  (list (handler-case (parse-integer (string (code-char #x663))) (error () :error))
        (handler-case (parse-integer (string (code-char #xFF13))) (error () :error))
        (parse-integer "42"))
  (:error :error 42))
