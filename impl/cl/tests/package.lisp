(defpackage #:castam-tests
  (:use #:cl #:fiveam)
  (:import-from #:castam
                #:parse-expression-raw
                #:parse-program-raw)
  (:export #:run-tests))

(in-package #:castam-tests)

(defun run-tests ()
  (run!))
