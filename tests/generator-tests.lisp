;;;; generator-tests.lisp
;;;;
;;;; Regression tests for src/generate-interface/generate-interface.lisp's
;;;; Fortran fixed-form line-continuation handling (magicl#206).

(in-package #:magicl-tests)

(deftest test-continuation-character-p ()
  "Column 6 of a Fortran fixed-form line continues the previous line when it
holds any character other than blank or zero -- not just $ or . LAPACK/BLAS
sources use different markers across versions and routines (seen in the
wild: $, ., +, *); LAPACK 3.12.0's BLAS/SRC/sgemm.f uses + (magicl#206)."
  (dolist (char '(#\$ #\. #\+ #\* #\X #\1))
    (is (magicl.generate-interface::continuation-character-p char)))
  (dolist (char '(#\Space #\0))
    (is (not (magicl.generate-interface::continuation-character-p char)))))

(defun %parse-fortran-string (lines)
  "Parse LINES (a list of fixed-form Fortran source lines, as strings) as a
standalone Fortran file via a throwaway temp file, returning the resulting
FORTRAN-FUNCTION."
  (let ((path (uiop:tmpize-pathname
               (merge-pathnames "magicl-generator-test.f" (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede)
             (dolist (line lines) (write-line line s)))
           (magicl.generate-interface::parse-fortran-file path))
      (ignore-errors (delete-file path)))))

(deftest test-extract-continued-line-plus-marker ()
  "magicl#206: LAPACK 3.12.0's BLAS/SRC/sgemm.f continues its SUBROUTINE
declaration with a + in column 6, which the generator used to silently drop,
truncating SGEMM from 13 arguments down to 9 (LDB, BETA, C, LDC lost)."
  (let ((ff (%parse-fortran-string
             '("      SUBROUTINE SGEMM(TRANSA,TRANSB,M,N,K,ALPHA,A,LDA,B,LDB,"
               "     +         BETA,C,LDC)"
               "      CHARACTER TRANSA,TRANSB"
               "      INTEGER M,N,K,LDA,LDB,LDC"
               "      REAL ALPHA,BETA"
               "      REAL A(LDA,*),B(LDB,*),C(LDC,*)"
               "      RETURN"
               "      END"))))
    (is (string-equal "SGEMM" (magicl.generate-interface::fortran-function-name ff)))
    (is (cl:= 13 (length (magicl.generate-interface::fortran-function-arguments ff))))
    (is (equal '("TRANSA" "TRANSB" "M" "N" "K" "ALPHA" "A" "LDA" "B" "LDB" "BETA" "C" "LDC")
               (mapcar #'first (magicl.generate-interface::fortran-function-arguments ff))))))

(deftest test-extract-continued-line-legacy-markers ()
  "The pre-existing $ and . continuation markers must keep working alongside +."
  (dolist (marker '(#\$ #\.))
    (let ((ff (%parse-fortran-string
               (list "      SUBROUTINE FAKE(TRANSA,TRANSB,M,N,K,ALPHA,A,LDA,B,LDB,"
                     (format nil "     ~C         BETA,C,LDC)" marker)
                     "      CHARACTER TRANSA,TRANSB"
                     "      INTEGER M,N,K,LDA,LDB,LDC"
                     "      REAL ALPHA,BETA"
                     "      REAL A(LDA,*),B(LDB,*),C(LDC,*)"
                     "      RETURN"
                     "      END"))))
      (is (cl:= 13 (length (magicl.generate-interface::fortran-function-arguments ff)))))))
