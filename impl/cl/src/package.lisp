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
           #:lex-error
           #:lex-error-message
           #:lex-error-line
           #:lex-error-column))
