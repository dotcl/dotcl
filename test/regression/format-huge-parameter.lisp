;;; A FORMAT parameter so large that the output cannot be sized is a STORAGE-CONDITION with a
;;; FORMAT message, not a raw arithmetic-overflow text.

(deftest format-huge-parameter.storage-condition
  (list (handler-case (format nil "~999999999999f" 1/3) (storage-condition () :storage-condition))
        (handler-case (format nil "~99999999999a" 1) (storage-condition () :storage-condition))
        (handler-case (funcall (formatter "~999999999999f") nil 1/3) (storage-condition () :storage-condition)))
  (:storage-condition :storage-condition :storage-condition))

(deftest format-huge-parameter.message
  (let ((m (handler-case (format nil "~999999999999f" 1/3) (storage-condition (c) (princ-to-string c)))))
    (and (search "FORMAT" m) (not (search "Arithmetic operation" m)) t))
  t)

;;; The refusal comes before any output is built: these used to grow a string by about 4 GB first.
(deftest format-huge-parameter.refused-before-building
  (list (handler-case (format nil "~99999999999a" 1) (storage-condition () :storage-condition))
        (handler-case (format nil "~99999999999999999999D" 1) (storage-condition () :storage-condition))
        (handler-case (format nil "~V@a" 99999999999 1) (storage-condition () :storage-condition)))
  (:storage-condition :storage-condition :storage-condition))

;;; A huge number that does not size any output is an ordinary parameter: a comma interval, a
;;; conditional selector, a negative width.
(deftest format-huge-parameter.not-a-size
  (list (format nil "~2,,,,1000000000000000000r" 17)
        (format nil "~100000000000000000000000000000000[a~;b~;c~;d~]" 3)
        (format nil "~-99999999999a" 1)
        (handler-case (format nil "~99999999999@T") (storage-condition () :storage-condition))
        (handler-case (format nil "~1,99999999999,2,,e" 1.5) (storage-condition () :storage-condition)))
  ("10001" "" "1" :storage-condition :storage-condition))
