(defpackage #:castam
  (:use #:cl)
  (:export #:main
           #:tokenize
           #:token
           #:token-kind
           #:token-lexeme
           #:token-value
           #:token-line
           #:token-column
           #:lexer-error
           #:lexer-error-message
           #:lexer-error-line
           #:lexer-error-column
           #:parse-expression-raw
           #:parse-program-raw
           #:check-source
           #:run-source
           #:check-project
           #:run-project
           #:diagnostic
           #:diagnostic-p
           #:diagnostic-phase
           #:diagnostic-code
           #:diagnostic-message
           #:diagnostic-span
           #:diagnostic-expected
           #:diagnostic-actual
           #:diagnostic-term
           #:diagnostic-details
           #:checked-program
           #:checked-program-p
           #:checked-program-definitions
           #:checked-program-global-env))
