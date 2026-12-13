(asdf:defsystem #:castam
  :description "The Castam programming language"
  :version "0.1.0"
  :components
  ((:module "src"
    :serial t
    :components ((:file "package")
                 (:file "lexer")
                 (:file "ast")
                 (:file "parser")
                 (:module "core"
                  :serial t
                  :components ((:file "syntax")
                               (:file "env")
                               (:file "print")))
                 (:file "main")))))

(asdf:defsystem #:castam/tests
  :depends-on (#:castam #:fiveam)
  :components
  ((:module "tests"
    :serial t
    :components ((:file "package")
                 (:file "parser")
                 (:file "core-syntax"))))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (uiop:symbol-call :castam-tests :run-tests)))
