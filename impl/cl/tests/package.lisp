(defpackage #:castam-tests
  (:use #:cl #:fiveam)
  (:import-from #:castam
                #:parse-expression-raw
                #:parse-program-raw)
  (:export #:castam-all-tests
           #:castam-unit-tests
           #:castam-integration-tests
           #:run-tests
           #:run-unit-tests
           #:run-integration-tests))

(in-package #:castam-tests)

(def-suite castam-all-tests
  :description "All Castam tests (unit and integration).")

(def-suite castam-unit-tests
  :in castam-all-tests
  :description "Fast unit tests for parser, core, elaborator, runtime, and LSP.")

(def-suite castam-integration-tests
  :in castam-all-tests
  :description "Integration, stdlib, conformance, CLI, REPL, and end-to-end tests.")

(defun run-unit-tests ()
  (run! 'castam-unit-tests))

(defun run-integration-tests ()
  (run! 'castam-integration-tests))

(defun run-tests ()
  (run! 'castam-all-tests))
