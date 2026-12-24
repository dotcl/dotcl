;;; (VALUES (f ...)) returns the primary value of the call only, so the call is not in tail position: it answers
;;; no value mode and the call + PRIMARYALONE pair reaches the peephole, which swaps in the entry that returns
;;; the primary alone. A tail call of GETHASH / FLOOR / READ-FROM-STRING / PARSE-INTEGER / INTERN under VALUES
;;; had been compiled to the Mode entry (called with the caller's mode, none for a generic function's method):
;;; it built a values record the PRIMARYALONE then dropped (yason's parse-number, 10000 records a parse).

(setf dotcl:*save-sil* t)
(defun vsp-gethash (h k) (values (gethash k h)))
(defun vsp-floor (a b) (values (floor a b)))
(defun vsp-rfs (s) (values (read-from-string s)))
(defun vsp-parse (s) (values (parse-integer s :radix 16)))
(defun vsp-intern (s) (values (intern s)))
(defun vsp-find (s) (values (find-symbol s)))
(defun vsp-rfs-special (s) (let ((*read-default-float-format* 'double-float)) (values (read-from-string s))))
(defun vsp-tail (h k) (gethash k h))
(setf dotcl:*save-sil* nil)

(defun %vsp-text (fn) (format nil "~S" (dotcl:function-sil fn)))
(defun %vsp-mode-call-p (fn) (and (search "Mode\"" (%vsp-text fn)) t))

(deftest-emitting-only values-single-call-primary.no-mode-entry
  (list (%vsp-mode-call-p #'vsp-gethash) (%vsp-mode-call-p #'vsp-floor) (%vsp-mode-call-p #'vsp-rfs)
        (%vsp-mode-call-p #'vsp-parse) (%vsp-mode-call-p #'vsp-intern) (%vsp-mode-call-p #'vsp-find)
        (%vsp-mode-call-p #'vsp-rfs-special)
        ;; a plain tail call still answers its caller's mode
        (%vsp-mode-call-p #'vsp-tail))
  (nil nil nil nil nil nil nil t))

(defvar *vsp-table* (let ((h (make-hash-table))) (setf (gethash 1 h) :one (gethash 2 h) nil) h))

(deftest values-single-call-primary.values
  (list (multiple-value-list (vsp-gethash *vsp-table* 1)) (multiple-value-list (vsp-gethash *vsp-table* 2))
        (multiple-value-list (vsp-gethash *vsp-table* 3))
        (multiple-value-list (vsp-floor 17 5)) (multiple-value-list (vsp-floor -17 5))
        (multiple-value-list (vsp-rfs "123")) (multiple-value-list (vsp-rfs "(a b)")) (multiple-value-list (vsp-rfs "1.5"))
        (multiple-value-list (vsp-parse "ff")) (multiple-value-list (vsp-intern "VSP-SYM"))
        (multiple-value-list (vsp-find "CAR")) (multiple-value-list (vsp-find "VSP-NOPE-XYZ"))
        (multiple-value-list (vsp-rfs-special "2.5"))
        (type-of (vsp-rfs-special "2.5")) (type-of (vsp-rfs "2.5"))
        (multiple-value-bind (v p) (vsp-gethash *vsp-table* 1) (list v p))
        (nth-value 1 (vsp-floor 17 5))
        (multiple-value-list (vsp-tail *vsp-table* 1)) (multiple-value-list (vsp-tail *vsp-table* 3))
        (handler-case (vsp-gethash :not-a-table 1) (error () :type-error))
        (handler-case (vsp-parse "zz") (parse-error () :parse-error)))
  ((:one) (nil) (nil) (3) (-4) (123) ((a b)) (1.5) (255) (vsp-sym) (car) (nil)
   (2.5d0) double-float single-float (:one nil) nil (:one t) (nil nil) :type-error :parse-error))
