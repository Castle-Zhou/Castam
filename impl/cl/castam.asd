(asdf:defsystem #:castam
  :description "The Castam programming language"
  :version "0.1.0"
  :depends-on (#:sb-posix)
  :build-operation "program-op"
  :build-pathname "dist/castam"
  :entry-point "castam:main"
  :components
  ((:module "src"
    :serial t
    :components ((:file "package")
                 (:file "source-text")
                 (:file "lexer")
                 (:file "ast")
                 (:file "parser")
                 (:file "doc-comment")
                 (:module "core"
                  :serial t
                  :components ((:file "value")
                               (:file "syntax")
                               (:file "env")
                               (:file "print")
                               (:file "serialize")
                               (:file "level")
                               (:file "builtins")
                               (:file "oracle-specs")
                               (:file "eval")
                               (:file "readback")
                               (:file "conversion")
                               (:file "family-case")
                               (:file "context")
                               (:file "subst")
                               (:file "unify")
                               (:file "positivity")
                               (:file "check")
                               (:file "multiplicity")
                               (:file "program")))
                 (:file "pretty")
                 (:module "elaborate"
                  :serial t
                  :components ((:file "resolve")
                               (:file "meta")
                               (:file "pattern")
                               (:file "prelude")
                               (:file "types")
                               (:file "expr")
                               (:file "control")
                               (:file "proof")
                               (:file "mutual")
                               (:file "program")
                               (:file "interface")
                               (:file "literal")
                               (:file "solver")
                               (:file "totality")))
                 (:module "runtime"
                  :serial t
                  :components ((:file "primitive-runtime")
                               (:file "value")
                               (:file "erase")
                               (:file "backend")
                               (:file "scheduler")
                               (:file "oracle")))
                 (:file "analysis")
                 (:file "driver")
                 (:file "ffi")
                 (:file "module")
                 (:file "format")
                 (:file "repl")
                 (:file "test-runner")
                 (:module "lsp"
                  :serial t
                  :components ((:file "json")
                               (:file "transport")
                               (:file "document")
                               (:file "workspace")
                               (:file "protocol")
                               (:file "analysis")
                               (:file "completion")
                               (:file "hover")
                               (:file "navigation")
                               (:file "inlay-hints")
                               (:file "code-actions")
                               (:file "semantic-tokens")
                               (:file "server")))
                 (:file "main")))))

(asdf:defsystem #:castam/tests
  :depends-on (#:castam #:fiveam)
  :components
  ((:module "tests"
    :serial t
    :components ((:file "package")
                 (:file "parser")
                 (:file "core-syntax")
                 (:file "core-value")
                 (:file "core-conversion")
                 (:file "core-kernel")
                 (:file "family-case")
                 (:file "elaborate")
                 (:file "generics")
                 (:file "dependent-types")
                 (:file "multiplicity")
                 (:file "modules")
                 (:file "single-file")
                 (:file "os")
                 (:file "concurrency")
                 (:file "stdlib")
                 (:file "format")
                 (:file "cli")
                 (:file "test-runner")
                 (:file "repl")
                 (:file "numeric")
                 (:file "conformance")
                 (:file "runtime")
                 (:file "primitive-runtime")
                 (:file "runtime-interface")
                 (:file "end-to-end")
                 (:file "analysis")
                 (:module "lsp"
                  :serial t
                  :components ((:file "json")
                               (:file "transport")
                               (:file "document")
                               (:file "server")
                               (:file "navigation")
                               (:file "cli"))))))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :castam-tests :run-tests)
               (error "Castam test suite failed"))))

(asdf:defsystem #:castam/unit-tests
  :depends-on (#:castam/tests)
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :castam-tests :run-unit-tests)
               (error "Castam unit test suite failed"))))

(asdf:defsystem #:castam/integration-tests
  :depends-on (#:castam/tests)
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call :castam-tests :run-integration-tests)
               (error "Castam integration test suite failed"))))
