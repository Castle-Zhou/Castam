(in-package #:castam)

(defun lexer-error->diagnostic (condition)
  (let ((line (lexer-error-line condition))
        (column (lexer-error-column condition)))
    (make-diagnostic
     :phase :lex
     :code :lex-error
     :message (lexer-error-message condition)
     :span (make-span
            :start-line line
            :start-column column
            :end-line line
            :end-column (1+ column)))))

(defun parser-error->diagnostic (condition)
  (let* ((token (parser-error-token condition))
         (line (token-line token))
         (column (token-column token))
         (end-column (+ column
                         (max 1 (length (token-lexeme token))))))
    (make-diagnostic
     :phase :parse
     :code :parse-error
     :message (parser-error-message condition)
     :span (make-span
            :start-line line
            :start-column column
            :end-line line
            :end-column end-column))))

(defun erasure-error->diagnostic (condition)
  (make-diagnostic
   :phase :erasure
   :code (erasure-error-code condition)
   :message (erasure-error-message condition)
   :span (erasure-error-span condition)
   :term (erasure-error-term condition)))

(defun runtime-error->diagnostic (condition)
  (make-diagnostic
   :phase :runtime
   :code (runtime-error-code condition)
   :message (runtime-error-message condition)
   :span (runtime-error-span condition)
   :term (runtime-error-term condition)
   :actual (runtime-error-value condition)))

(defun check-source (source &key (module-name "main"))
  (unless (stringp source)
    (return-from check-source
      (make-diagnostic
       :phase :parse
       :code :invalid-source
       :message "source must be a string")))
  (handler-case
      (let* ((program (parse-program-raw source))
             (result (elaborate-program
                      program :module-name module-name)))
        result)
    (lexer-error (condition)
      (lexer-error->diagnostic condition))
    (parser-error (condition)
      (parser-error->diagnostic condition))
    (castam-elaboration-error (condition)
      (castam-elaboration-error-diagnostic condition))
    (core-type-error (condition)
      (core-type-error->diagnostic condition))
    (core-definition-error (condition)
      (core-definition-error->diagnostic condition))
    (core-eval-error (condition)
      (core-eval-error->diagnostic condition))
    (core-syntax-error (condition)
      (core-syntax-error->diagnostic condition))))

(defun run-checked-program (checked-program module-name entry)
  (let* ((global-env (checked-program-global-env checked-program))
         (entry-id (format nil "~A:~A" module-name entry))
         (definition (lookup-core-definition global-env entry-id)))
    (unless definition
      (return-from run-checked-program
        (make-diagnostic
         :phase :driver
         :code :entry-not-found
         :message (format nil "entry definition ~S was not found" entry-id)
         :details (list :entry entry-id))))
    (let ((declared-type
            (eval-core (core-definition-signature definition)
                       nil global-env)))
      (unless (sem-pi-group-p declared-type)
        (return-from run-checked-program
          (make-diagnostic
           :phase :driver
           :code :entry-not-function
           :message (format nil "entry ~S does not have a function type"
                            entry-id)
           :details (list :entry entry-id))))
      (unless (null
               (core-pi-group-binders
                (sem-pi-group-term declared-type)))
        (return-from run-checked-program
          (make-diagnostic
           :phase :driver
           :code :entry-not-zero-arity
           :message (format nil "entry ~S must be a zero-parameter function"
                            entry-id)
           :details (list :entry entry-id)))))
    (handler-case
        (let* ((erased-program (erase-program checked-program))
               (entry-definition
                 (find entry-id
                       (erased-program-definitions erased-program)
                       :key #'erased-definition-id
                       :test #'string=)))
          (unless entry-definition
            (return-from run-checked-program
              (make-diagnostic
               :phase :erasure
               :code :entry-not-runtime
               :message (format nil "entry ~S has no runtime definition"
                                entry-id)
               :details (list :entry entry-id))))
          (eval-erased-term
           (make-erased-app
            :function (make-erased-global :id entry-id)
            :arguments nil)
           erased-program))
      (erasure-error (condition)
        (erasure-error->diagnostic condition))
      (runtime-error (condition)
        (runtime-error->diagnostic condition)))))

(defun run-source (source
                   &key
                     (module-name "main")
                     (entry "main"))
  (let ((checked (check-source source :module-name module-name)))
    (if (diagnostic-p checked)
        checked
        (run-checked-program checked module-name entry))))
