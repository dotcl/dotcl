;;; Result-type specifiers of the sequence constructors: a fixed length in a
;;; string type, an invalid element type, (member nil), and a CONS result type
;;; that cannot be empty.

(defun rts-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error () :type-error)
    (error () :error)))

(deftest result-type.concatenate-member-and-eql
  (list (concatenate '(member nil) nil)
        (concatenate '(eql nil) nil)
        (concatenate '(or null (member nil)) nil)
        (typep (concatenate '(member nil) nil) '(member nil))
        (rts-error (lambda () (concatenate '(member nil) '(1))))
        (rts-error (lambda () (concatenate '(eql nil) '(1)))))
  (nil nil nil t :type-error :type-error))

(deftest result-type.coerce-fixed-length
  (list (coerce (coerce '(1 2) '(vector (unsigned-byte 8) 2)) 'list)
        (typep (coerce '(1 2) '(vector (unsigned-byte 8) 2)) '(vector (unsigned-byte 8) 2))
        (rts-error (lambda () (coerce '(1 2) '(vector (unsigned-byte 8) 3))))
        (coerce "abc" '(string 3))
        (rts-error (lambda () (coerce "abc" '(string 4))))
        (coerce '(1 0 1) '(bit-vector 3))
        (rts-error (lambda () (coerce '(1 0 1) '(bit-vector 4))))
        (coerce nil '(member nil))
        (rts-error (lambda () (coerce '(1) 'integer))))
  ((1 2) t :type-error "abc" :type-error #*101 :type-error nil :type-error))

(deftest result-type.map-fixed-string-length
  (list (rts-error (lambda () (map '(string 2) #'identity "abc")))
        (rts-error (lambda () (map '(simple-string 2) #'identity "abc")))
        (rts-error (lambda () (map '(string 3) #'identity '(#\a #\b))))
        (rts-error (lambda () (map '(base-string 2) #'identity "abc")))
        (rts-error (lambda () (map '(simple-base-string 2) #'identity "abc")))
        (rts-error (lambda () (map '(vector character 2) #'identity "abc")))
        (map '(string 2) #'identity "ab")
        (map '(base-string 2) #'identity "ab")
        (typep (map '(base-string 2) #'identity "ab") '(base-string 2))
        (map '(vector character 2) #'identity "ab"))
  (:type-error :type-error :type-error :type-error :type-error :type-error
   "ab" "ab" t "ab"))

(deftest result-type.merge-fixed-string-length
  (list (rts-error (lambda () (merge '(string 4) "ac" "b" #'char<)))
        (rts-error (lambda () (merge '(simple-string 4) "ac" "b" #'char<)))
        (rts-error (lambda () (merge '(base-string 3) "a" "b" #'char<)))
        (rts-error (lambda () (merge '(simple-base-string 3) "a" "b" #'char<)))
        (rts-error (lambda () (merge '(vector character 3) "a" "b" #'char<)))
        (merge '(string 2) "a" "b" #'char<)
        (merge '(base-string 2) "a" "b" #'char<)
        (typep (merge '(base-string 2) "a" "b" #'char<) '(base-string 2))
        (merge '(vector character 2) "a" "b" #'char<))
  (:type-error :type-error :type-error :type-error :type-error
   "ab" "ab" t "ab"))

(deftest result-type.cons-result-empty-and-element-types
  (list (map 'cons #'identity nil)
        (merge 'cons nil nil #'<)
        (map '(cons integer) #'identity nil)
        (map '(cons t t) #'identity nil)
        (map 'cons #'identity '(1))
        (merge 'cons '(2) '(1) #'<)
        (map 'null #'identity nil)
        (rts-error (lambda () (map 'null #'identity '(1))))
        (rts-error (lambda () (concatenate 'cons nil)))
        (rts-error (lambda () (make-sequence 'cons 0)))
        (concatenate '(cons integer) "abc" nil)
        (length (concatenate '(cons t t) '(1) '(2))))
  (nil nil nil nil (1) (1 2) nil :type-error :type-error :type-error
   (#\a #\b #\c) 2))

(deftest result-type.make-sequence-member-and-union
  (list (rts-error (lambda () (make-sequence '(member nil) 1)))
        (rts-error (lambda () (make-sequence '(or null (member nil)) 1)))
        (make-sequence '(member nil) 0)
        (make-sequence '(or null (member nil)) 0)
        (make-sequence '(member nil) 0 :initial-element nil)
        (typep (make-sequence '(or null (cons t t)) 3) '(or null (cons t t))))
  (:type-error :type-error nil nil nil t))

(deftest result-type.fixed-vector-length
  (list (length (concatenate '(vector t 3) '(1) '(2 3)))
        (length (concatenate '(simple-array t (3)) '(1) '(2 3)))
        (length (map '(vector t 3) #'identity '(1 2 3)))
        (length (merge '(vector t 3) '(1 3) '(2) #'<))
        (rts-error (lambda () (concatenate '(vector t 3) '(1) '(2))))
        (rts-error (lambda () (map '(vector t 3) #'identity '(1 2))))
        (rts-error (lambda () (merge '(vector t 3) '(1) '(2) #'<)))
        (rts-error (lambda () (make-sequence '(vector t 3) 2))))
  (3 3 3 3 :type-error :type-error :type-error :type-error))

(deftest result-type.invalid-specifiers
  (list (rts-error (lambda () (coerce '(1) 'integer)))
        (rts-error (lambda () (coerce '(1) '(vector 3))))
        (rts-error (lambda () (coerce '(1) '(or integer string))))
        (rts-error (lambda () (coerce '(1) 'no-such-type-name)))
        (rts-error (lambda () (concatenate 'integer '(1))))
        (rts-error (lambda () (concatenate '(vector 3) '(1))))
        (rts-error (lambda () (concatenate '(or integer string) '(1))))
        (rts-error (lambda () (concatenate 'no-such-type-name '(1))))
        (rts-error (lambda () (map 'integer #'identity '(1))))
        (rts-error (lambda () (map '(vector 3) #'identity '(1))))
        (rts-error (lambda () (map '(or integer string) #'identity '(1))))
        (rts-error (lambda () (map 'no-such-type-name #'identity '(1))))
        (rts-error (lambda () (merge 'integer '(1) '(2) #'<)))
        (rts-error (lambda () (merge '(vector 3) '(1) '(2) #'<)))
        (rts-error (lambda () (merge '(or integer string) '(1) '(2) #'<)))
        (rts-error (lambda () (merge 'no-such-type-name '(1) '(2) #'<)))
        (rts-error (lambda () (make-sequence 'integer 1)))
        (rts-error (lambda () (make-sequence '(vector 3) 1)))
        (rts-error (lambda () (make-sequence '(or integer string) 1)))
        (rts-error (lambda () (make-sequence 'no-such-type-name 1))))
  (:type-error :error :type-error :error
   :type-error :type-error :type-error :type-error
   :type-error :type-error :type-error :type-error
   :type-error :error :type-error :type-error
   :type-error :type-error :type-error :type-error))

(deftest result-type.simple-vector-length-argument
  (list (coerce (concatenate '(simple-vector 2) '(1) '(2)) 'list)
        (coerce (map '(simple-vector 2) #'1+ '(1 2)) 'list)
        (coerce (merge '(simple-vector 2) (list 1) (list 2) #'<) 'list)
        (coerce (coerce '(1 2) '(simple-vector 2)) 'list)
        (rts-error (lambda () (concatenate '(simple-vector 3) '(1) '(2)))))
  ((1 2) (2 3) (1 2) (1 2) :type-error))

(deftest result-type.make-sequence-class-of-base-string
  (let ((class (class-of (make-array 4 :element-type 'base-char :fill-pointer 4
                                       :adjustable t :initial-contents "aaaa"))))
    (list (make-sequence class 4 :initial-element #\a)
          (typep (make-sequence class 2 :initial-element #\b) class)
          (make-sequence (class-of "abc") 3 :initial-element #\c)))
  ("aaaa" t "ccc"))
