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
           #:parse-program-raw))
