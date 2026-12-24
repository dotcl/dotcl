;;; (IF (MEMBER x '(chars...)) ...) and WHEN / UNLESS on it compile to comparisons: the SIL
;;; has no call of the list search (Runtime.Member). A value use still gets the tail.

(setf dotcl:*save-sil* t)

(defun %mli-ws (c) (if (member c '(#\Space #\Linefeed #\Return #\Tab)) :ws :other))
(defun %mli-when (c) (when (member c '(#\a #\b)) :ab))
(defun %mli-unless (c) (unless (member c '(1 2 3)) :not-small))
(defun %mli-tail (c) (member c '(#\a #\b)))

(deftest-compiled-only member-literal-in-if.no-list-search
  (flet ((sil (f) (%flat-text (dotcl:function-sil f))))
    (list (null (search "Runtime.Member" (sil #'%mli-ws)))
          (null (search "Runtime.Member" (sil #'%mli-when)))
          (null (search "Runtime.Member" (sil #'%mli-unless)))
          (not (null (search "Runtime.Member" (sil #'%mli-tail))))))
  (t t t t))

(deftest member-literal-in-if.values
  (list (mapcar #'%mli-ws (list #\Space #\Tab #\a nil 1))
        (mapcar #'%mli-when (list #\a #\b #\c 1))
        (mapcar #'%mli-unless (list 1 3 4 :x))
        (%mli-tail #\b) (%mli-tail #\z))
  ((:ws :ws :other :other :other) (:ab :ab nil nil) (nil nil :not-small :not-small) (#\b) nil))
