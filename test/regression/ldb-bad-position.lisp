;;; (LDB (BYTE SIZE POS) X) with a variable position that is no non-negative integer signals a TYPE-ERROR, as
;;; BYTE does, whether SIZE is written as a constant or computed.

(defun lbp-literal-size (pos x) (ldb (byte 8 pos) x))
(defun lbp-variable-size (size pos x) (ldb (byte size pos) x))
(defun lbp-literal-position (x) (ldb (byte 8 -1) x))
(defun lbp-answer (function &rest arguments)
  (handler-case (apply function arguments) (type-error () :type-error)))

(deftest ldb-bad-position.literal-size
  (mapcar (lambda (p) (lbp-answer #'lbp-literal-size p #xFFFF)) (list -1 -100 (- (expt 2 70)) 1.5 8 (expt 2 70)))
  (:type-error :type-error :type-error :type-error 255 0))

(deftest ldb-bad-position.variable-size
  (mapcar (lambda (p) (lbp-answer #'lbp-variable-size 8 p #xFFFF)) (list -1 -100 (- (expt 2 70)) 1.5 8 (expt 2 70)))
  (:type-error :type-error :type-error :type-error 255 0))

(deftest ldb-bad-position.written-position
  (lbp-answer #'lbp-literal-position 5)
  :type-error)

;; A field wider than 62 bits, and a position past the fixnums, are read by the definition.
(deftest ldb-bad-position.wide-field
  (list (lbp-answer #'lbp-variable-size 64 0 -1) (lbp-answer #'lbp-variable-size 100 (expt 2 70) 5)
        (lbp-answer #'lbp-variable-size 64 -1 5) (lbp-answer #'lbp-literal-size (expt 2 70) -1))
  (18446744073709551615 0 :type-error 255))
