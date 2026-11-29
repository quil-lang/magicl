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

(deftest test-constructor-with-value-types ()
  "Test that when a constructor accepts a TYPE and a VALUE, TYPE is preferred."
  (map nil (lambda (x)
             (let ((val (coerce 2 '(signed-byte 32)))) ;; Coerce just to be sure
               (is (equal x (magicl:element-type (magicl:const val '(2 2) :type x))))
               (is (equal x (magicl:element-type (magicl:eye '(2 2) :value val :type x))))
               (is (equal x (magicl:element-type (magicl:from-list (list val val val val) '(2 2) :type x))))
               (is (equal x (magicl:element-type (magicl:from-diag (list val val) :type x))))
               (unless (subtypep x 'complex)
                 (is (equal x (magicl:element-type (magicl:arange val :type x)))))
               (is (equal x (magicl:element-type (magicl:linspace val val 2 :type x))))))
       +magicl-types+)
  t)

(deftest test-linspace ()
  "magicl#172: LINSPACE creates NUM evenly spaced elements between START and
STOP, inclusive of STOP by default (ENDPOINT T), matching numpy.linspace."
  (let ((tensor (magicl:linspace 0d0 10d0 5)))
    (is (equal '(0.0d0 2.5d0 5.0d0 7.5d0 10.0d0)
               (loop :for i :below 5 :collect (magicl:tref tensor i)))))
  ;; ENDPOINT NIL excludes STOP: NUM elements evenly cover [START, STOP).
  (let ((tensor (magicl:linspace 0d0 10d0 5 :endpoint nil)))
    (is (equal '(0.0d0 2.0d0 4.0d0 6.0d0 8.0d0)
               (loop :for i :below 5 :collect (magicl:tref tensor i)))))
  ;; NUM 1 returns just START, regardless of ENDPOINT.
  (is (= 5d0 (magicl:tref (magicl:linspace 5d0 99d0 1) 0)))
  ;; TYPE defaults to *DEFAULT-TENSOR-TYPE*, and can be overridden.
  (is (eq 'double-float (magicl:element-type (magicl:linspace 0d0 1d0 3))))
  (is (eq 'single-float (magicl:element-type (magicl:linspace 0.0 1.0 3 :type 'single-float)))))
