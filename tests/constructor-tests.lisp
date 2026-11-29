;;;; constructor-tests.lisp
;;;;
;;;; Author: Cole Scott

(in-package #:magicl-tests)

(deftest test-from-array ()
  (labels ((generate-list (dims &optional (offset 0) (type 'double-float))
             (if (null (cdr dims))
                 (loop :for i :from offset :below (+ offset (car dims)) :collect (coerce i type))
                 (let ((offset-step (reduce #'* (cdr dims))))
                   (loop :for i :from 1 :to (car dims)
                         :collect (generate-list (cdr dims) (+ offset (* (1- i) offset-step))))))))
    (loop :for dimensions :on '(6 5 4 3 2 1) :do
      (dolist (input-layout '(:row-major :column-major))
        (dolist (layout '(:row-major :column-major))
          ;; Test n-dims to n-dims
          (let* ((length (reduce #'* dimensions))
                 (array (make-array dimensions :initial-contents (generate-list dimensions) :element-type 'double-float))
                 (tensor (magicl:from-array array dimensions :layout layout :input-layout input-layout)))
            (loop :for i :below length :do
              (is (= i (apply #'magicl:tref tensor (magicl::from-row-major-index i dimensions))))))
          ;; Test 1-dim to n-dims
          (let* ((length (reduce #'* dimensions))
                 (array (make-array length :initial-contents (alexandria:iota length :step 1d0) :element-type 'double-float))
                 (tensor (magicl:from-array array dimensions :layout layout :input-layout input-layout)))
            (let ((index-function
                    (if (eq input-layout ':row-major)
                        #'magicl::from-row-major-index
                        #'magicl::from-column-major-index)))
              (loop :for i :below length :do
                (is (= i (apply #'magicl:tref tensor (funcall index-function i dimensions))))))))))))

(deftest test-from-array-untyped-element-type ()
  "magicl#108: FROM-ARRAY used to blow up with \"no compatible tensor
constructor for type T\" whenever ARRAY had no :ELEMENT-TYPE (so
ARRAY-ELEMENT-TYPE is T), even though every element was a concrete
numeric type. FROM-ARRAY must fall back to inferring the type from
ARRAY's first element in that case, the same way CONST infers from its
CONST argument."
  ;; The exact repro from the issue: a 1-D array built with no :ELEMENT-TYPE.
  (let ((tensor (magicl:from-array (make-array '(3) :initial-contents '(3d0 3d0 3d0)) '(3))))
    (is (eq 'double-float (magicl:element-type tensor)))
    (is (= 3d0 (magicl:tref tensor 0))))
  ;; A plain simple-vector, and a multi-dimensional array -- the reporter's
  ;; follow-up comment said the bug hit "regardless of the dimensions".
  (let ((tensor (magicl:from-array (make-array 3 :initial-contents '(1d0 2d0 3d0)) '(3))))
    (is (eq 'double-float (magicl:element-type tensor)))
    (is (= 2d0 (magicl:tref tensor 1))))
  (let ((tensor (magicl:from-array (make-array '(2 2) :initial-contents '((1d0 2d0) (3d0 4d0))) '(2 2))))
    (is (eq 'double-float (magicl:element-type tensor)))
    (is (= 4d0 (magicl:tref tensor 1 1))))
  ;; single-float and complex double-float, to confirm the inference isn't
  ;; hardcoded to double-float.
  (let ((tensor (magicl:from-array (make-array '(2) :initial-contents '(1.0 2.0)) '(2))))
    (is (eq 'single-float (magicl:element-type tensor))))
  (let ((tensor (magicl:from-array (make-array '(2) :initial-contents (list #C(1d0 2d0) #C(3d0 4d0))) '(2))))
    (is (equal '(complex double-float) (magicl:element-type tensor))))
  ;; An EMPTY array with no :ELEMENT-TYPE has no element to infer a type
  ;; from -- confirm this raises a clear error instead of reading out of
  ;; bounds via ROW-MAJOR-AREF at index 0 (flagged in review of PR #227).
  (signals error (magicl:from-array (make-array '(0)) '(0))))

(deftest test-constructor-with-value-types ()
  "Test that when a constructor accepts a TYPE and a VALUE, TYPE is preferred."
  (map nil (lambda (x)
             (let ((val (coerce 2 '(signed-byte 32)))) ;; Coerce just to be sure
               (is (equal x (magicl:element-type (magicl:const val '(2 2) :type x))))
               (is (equal x (magicl:element-type (magicl:eye '(2 2) :value val :type x))))
               (is (equal x (magicl:element-type (magicl:from-list (list val val val val) '(2 2) :type x))))
               (is (equal x (magicl:element-type (magicl:from-diag (list val val) :type x))))
               (unless (subtypep x 'complex)
                 (is (equal x (magicl:element-type (magicl:arange val :type x)))))))
       +magicl-types+)
  t)
