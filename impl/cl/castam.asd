(asdf:defsystem #:castam
                :description "The Castam programming language"
                :version "0.1.0"
                :components
                ((:module "src"
                          :serial t
                          :components ((:file "package")
                                       (:file "lexer")
                                       (:file "main")))))
