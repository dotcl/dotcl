;;; Startup.Sym keeps a small cache in front of its dictionary, keyed by the identity hash of the name string
;;; (the callers pass string literals). Two names whose identity hashes collided used to replace each other on every
;;; call: a new cache slot (32 B) and a dictionary lookup for each, so a call path that used both allocated 64 B
;;; more in one process than in another, depending only on what the process had hashed before. That is how the
;;; WRITE :BASE rows of two allocation tests failed on one machine and passed on another. The cache is now two
;;; ways: two colliding names both stay.

(deftest sym-front-cache-collision.colliding-names-do-not-allocate
  ;; DOTCL:SYM-FRONT-COLLISION-BYTES finds two copies of different names with the same identity hash, checks that
  ;; both resolve to the right symbols, then calls Startup.Sym on them alternately 20000 times and answers the bytes
  ;; allocated (before: 640000, 32 for every call); -1 is a wrong symbol and NIL no colliding pair
  (let ((bytes (dotcl:sym-front-collision-bytes)))
    (list (integerp bytes) (and (integerp bytes) (< bytes 2000) (>= bytes 0))))
  (t t))

(deftest sym-front-cache-collision.many-names-resolve
  ;; a few thousand distinct strings of distinct names: the answers are the symbols the names say
  (let ((bad nil))
    (dolist (name '("CAR" "CDR" "CONS" "LIST" "APPEND" "MAPCAR" "LENGTH" "ELT" "NTH" "REVERSE" "SORT" "FIND" "POSITION"
                    "MEMBER" "ASSOC" "GETHASH" "REMHASH" "MAKE-HASH-TABLE" "STRING" "SYMBOL-NAME" "INTERN" "FORMAT"))
      (dotimes (i 200)
        (let ((copy (copy-seq name)))
          (unless (eq (intern copy "COMMON-LISP") (find-symbol name "COMMON-LISP")) (push name bad)))))
    bad)
  nil)
