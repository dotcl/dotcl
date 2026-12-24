;;; (MAKE-ARRAY n :ADJUSTABLE .. :FILL-POINTER ..) with literal keywords, for general elements or a packed
;;; numeric element type, builds the vector directly. The answers are those of the general path, which
;;; every other combination still takes: the element-type name, upgraded type, fill, fill pointer,
;;; adjustability, and the error of a bad fill pointer, a bad element type, or both (the first written wins).
;;; (LENGTH of a vector with a fill pointer is the fill pointer.)

(defun %mak-show (v)
  (list (array-element-type v) (length v) (and (array-has-fill-pointer-p v) (fill-pointer v))
        (adjustable-array-p v) (if (< (length v) 4) (coerce v 'list) :long)
        (simple-vector-p v) (typep v 'simple-array)))

(defmacro %mak-err (form) `(handler-case ,form (error (e) (type-of e))))

(deftest make-array-kw-general-fast.general-elements
  (list (%mak-show (make-array 3 :adjustable t))
        (%mak-show (make-array 3 :fill-pointer t))
        (%mak-show (make-array 3 :fill-pointer 1))
        (%mak-show (make-array 3 :fill-pointer 0 :adjustable t))
        (%mak-show (make-array 3 :initial-element 7 :adjustable t))
        (%mak-show (make-array 3 :initial-element 7 :fill-pointer 2))
        (%mak-show (make-array 3 :element-type 't :fill-pointer 2))
        (%mak-show (make-array 0 :adjustable t :fill-pointer t))
        (%mak-show (make-array 3 :adjustable nil :fill-pointer nil)))
  ((t 3 nil t (nil nil nil) nil nil) (t 3 3 t (nil nil nil) nil nil)
   (t 1 1 t (nil) nil nil) (t 0 0 t nil nil nil) (t 3 nil t (7 7 7) nil nil)
   (t 2 2 t (7 7) nil nil) (t 2 2 t (nil nil) nil nil) (t 0 0 t nil nil nil)
   (t 3 nil nil (nil nil nil) t t)))

(deftest make-array-kw-general-fast.numeric-elements
  (list (%mak-show (make-array 3 :element-type '(unsigned-byte 8) :fill-pointer 2))
        (%mak-show (make-array 3 :fill-pointer 2 :element-type '(unsigned-byte 8)))
        (%mak-show (make-array 3 :element-type 'fixnum :adjustable t :fill-pointer t))
        (%mak-show (make-array 3 :element-type 'double-float :fill-pointer 0))
        (%mak-show (make-array 3 :element-type 'single-float :adjustable t))
        (%mak-show (make-array 3 :element-type '(signed-byte 16) :fill-pointer 1))
        (%mak-show (make-array 3 :element-type '(unsigned-byte 70) :fill-pointer 1)))
  (((unsigned-byte 8) 2 2 t (0 0) nil nil) ((unsigned-byte 8) 2 2 t (0 0) nil nil)
   (fixnum 3 3 t (0 0 0) nil nil) (double-float 0 0 t nil nil nil)
   (single-float 3 nil t (0.0 0.0 0.0) nil nil) ((signed-byte 16) 1 1 t (0) nil nil)
   (t 1 1 t (0) nil nil)))

(deftest make-array-kw-general-fast.the-types-that-start-out-as-zeros-or-chars
  ;; INTEGER upgrades to T but starts out as zeros; bit, character and complex are not built here.
  (list (%mak-show (make-array 3 :element-type 'integer :fill-pointer 1))
        (%mak-show (make-array 3 :element-type 'bit :adjustable t))
        (%mak-show (make-array 2 :element-type 'character :fill-pointer 1))
        (%mak-show (make-array 2 :element-type 'base-char :adjustable t)))
  ((t 1 1 t (0) nil nil) (bit 3 nil t (0 0 0) nil nil)
   (character 1 1 t (#\Nul) nil nil) (base-char 2 nil t (#\Nul #\Nul) nil nil)))

(deftest make-array-kw-general-fast.errors-are-the-general-paths
  (list (%mak-err (make-array 3 :fill-pointer 4))
        (%mak-err (make-array 3 :fill-pointer -1))
        (%mak-err (make-array 3 :fill-pointer :x))
        (%mak-err (make-array 3 :element-type 'nosuchtype :adjustable t))
        (%mak-err (make-array 3 :element-type 'nosuchtype :fill-pointer :x))
        (%mak-err (make-array 3 :fill-pointer :x :element-type 'nosuchtype))
        (%mak-err (make-array '(2 2) :fill-pointer 1))
        (%mak-err (make-array 3 :element-type '(unsigned-byte 8) :initial-element 999 :adjustable t)))
  (type-error type-error type-error error error type-error error type-error))
