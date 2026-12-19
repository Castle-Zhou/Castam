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
            :end-column (1+ column))
     :source *diagnostic-source*)))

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
            :end-column end-column)
     :source *diagnostic-source*)))

(defun erasure-error->diagnostic (condition)
  (make-diagnostic
   :phase :erasure
   :code (erasure-error-code condition)
   :message (erasure-error-message condition)
   :span (erasure-error-span condition)
   :term (erasure-error-term condition)
   :source *diagnostic-source*))

(defun runtime-error->diagnostic (condition)
  (make-diagnostic
   :phase :runtime
   :code (runtime-error-code condition)
   :message (runtime-error-message condition)
   :span (runtime-error-span condition)
   :term (runtime-error-term condition)
   :actual (runtime-error-value condition)
   :source *diagnostic-source*))

(defun source-line-text (source line)
  (when (and (stringp source) (integerp line) (plusp line))
    (let ((start 0)
          (current 1)
          (length (length source)))
      (loop
        (let ((end start)
              (next nil))
          (loop while (< end length)
                for character = (char source end)
                do (cond
                     ((char= character #\NewLine)
                      (setf next (1+ end))
                      (return))
                     ((char= character #\Return)
                      (setf next
                            (if (and (< (1+ end) length)
                                     (char= (char source (1+ end))
                                            #\NewLine))
                                (+ end 2)
                                (1+ end)))
                      (return))
                     (t (incf end))))
          (when (= current line)
            (return-from source-line-text (subseq source start end)))
          (when (or (null next) (>= next length))
            (return-from source-line-text nil))
          (setf start next)
          (incf current))))))

(defun diagnostic-caret-prefix (line-text column)
  (let ((width (max 0 (1- (or column 1)))))
    (with-output-to-string (stream)
      (dotimes (index width)
        (if (and line-text
                 (< index (length line-text))
                 (char= (char line-text index) #\Tab))
            (write-char #\Tab stream)
            (write-char #\Space stream))))))

(defun diagnostic-header-string (diagnostic)
  (let ((span (diagnostic-span diagnostic)))
    (if span
        (format nil "~(~A~)/~(~A~) at ~D:~D: ~A"
                (diagnostic-phase diagnostic)
                (diagnostic-code diagnostic)
                (span-start-line span)
                (span-start-column span)
                (diagnostic-message diagnostic))
        (format nil "~(~A~)/~(~A~): ~A"
                (diagnostic-phase diagnostic)
                (diagnostic-code diagnostic)
                (diagnostic-message diagnostic)))))

(defun write-diagnostic-report (diagnostic stream)
  (write-line (diagnostic-header-string diagnostic) stream)
  (let ((span (diagnostic-span diagnostic))
        (source (diagnostic-source diagnostic)))
    (when (and span source)
      (let ((line-text (source-line-text source (span-start-line span))))
        (when line-text
          (format stream " |~C~A~%" #\Tab line-text)
          (format stream " |~C~A^~%" #\Tab
                  (diagnostic-caret-prefix
                   line-text (span-start-column span)))))))
  (finish-output stream))

(defun check-program (program &key (module-name "main"))
  (handler-case
      (elaborate-program program :module-name module-name)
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

(defun check-source (source &key (module-name "main"))
  (unless (stringp source)
    (return-from check-source
      (make-diagnostic
       :phase :parse
       :code :invalid-source
       :message "source must be a string")))
  (let ((*diagnostic-source* source))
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
        (core-syntax-error->diagnostic condition)))))

(defun osworld-reference-type (state)
  (make-core-app-group
   :function
   (make-core-app-group
    :function (make-core-global :id "std:World")
    :arguments (list (make-core-global :id "std:OSState")))
   :arguments
   (list (make-core-constructor
          :owner (make-core-global :id "std:OSState")
          :name state
          :unique-id (format nil "std:OSState:ctor:~A" state)
          :arguments nil))))

(defun entry-type-kind (declared-type global-env)
  (let* ((pi-term (sem-pi-group-term declared-type))
         (binders (core-pi-group-binders pi-term)))
    (cond
      ((null binders) :zero)
      ((= 1 (length binders))
       (let* ((binder (first binders))
              (domain (instantiate-pi-domain declared-type nil))
              (result (instantiate-pi-result
                       declared-type (list (make-sem-neutral-var 0))))
              (ready-reference
                (eval-core (osworld-reference-type "Ready") nil global-env))
              (done-reference
                (eval-core (osworld-reference-type "Done") nil global-env)))
         (when (and (eq (core-effective-binder-multiplicity binder)
                        :affine)
                    (eq (core-effective-pi-result-multiplicity pi-term)
                        :affine)
                    (multiple-value-bind (ok reason)
                        (convert-type domain ready-reference)
                      (declare (ignore reason))
                      ok)
                    (multiple-value-bind (ok reason)
                        (convert-type result done-reference)
                      (declare (ignore reason))
                      ok))
           :osworld)))
      (t nil))))

(defun export-record-field-slot (record-type index)
  (multiple-value-bind (slot field-type)
      (record-type-runtime-field-info record-type index)
    (declare (ignore field-type))
    slot))

(defun resolve-entry-target (checked-program module-name entry)
  (let* ((global-env (checked-program-global-env checked-program))
         (export-id (format nil "~A:$export" module-name))
         (export-definition
           (lookup-core-definition global-env export-id))
         (export-type
           (when export-definition
             (eval-core (core-definition-signature export-definition)
                        nil global-env))))
    (cond
      ((null entry)
       (if export-definition
           (values export-type
                   (make-erased-global :id export-id)
                   nil)
           (values nil nil
                   (make-diagnostic
                    :phase :driver
                    :code :entry-not-found
                    :message
                    (format nil "module ~S has no export entry" module-name)
                    :details (list :entry export-id)))))
      ((and export-definition (sem-record-type-p export-type))
       (let* ((fields (core-record-type-fields
                       (sem-record-type-term export-type)))
              (index (position entry fields
                               :key #'core-field-name
                               :test #'string=)))
         (if index
             (let ((prior-values
                     (loop for field-index from 0 below index
                           collect (make-sem-neutral-var
                                    (+ 100000000 field-index)))))
               (values
                (instantiate-record-field-type
                 export-type index prior-values)
                (make-erased-projection
                 :object (make-erased-global :id export-id)
                 :slot (export-record-field-slot export-type index)
                 :key entry)
                nil))
             (values
              nil nil
              (make-diagnostic
               :phase :driver
               :code :entry-not-found
               :message
               (format nil "entry ~S is not present in the module export"
                       entry)
               :details (list :entry entry :module module-name))))))
      (t
       (let* ((entry-id (format nil "~A:~A" module-name entry))
              (definition (lookup-core-definition global-env entry-id)))
         (if (null definition)
             (values nil nil
                     (make-diagnostic
                      :phase :driver
                      :code :entry-not-found
                      :message (format nil "entry definition ~S was not found"
                                       entry-id)
                      :details (list :entry entry-id)))
             (values
              (eval-core (core-definition-signature definition)
                         nil global-env)
              (make-erased-global :id entry-id)
              nil)))))))

(defun run-checked-program
    (checked-program module-name entry &key (args nil))
  (multiple-value-bind (declared-type function-term diagnostic)
      (resolve-entry-target checked-program module-name entry)
    (when diagnostic
      (return-from run-checked-program diagnostic))
    (let* ((global-env (checked-program-global-env checked-program))
           (entry-id (if (stringp entry)
                         (format nil "~A:~A" module-name entry)
                         (format nil "~A:$export" module-name))))
      (unless (and declared-type (sem-pi-group-p declared-type))
        (return-from run-checked-program
          (make-diagnostic
           :phase :driver
           :code :entry-not-function
           :message (format nil "entry ~S does not have a function type"
                            entry-id)
           :details (list :entry entry-id))))
      (let ((kind (entry-type-kind declared-type global-env)))
        (unless kind
          (return-from run-checked-program
            (make-diagnostic
             :phase :driver
             :code :entry-not-zero-arity
             :message
             (format nil
                     "entry ~S must be a zero-parameter function or an affine OSWorld entry"
                     entry-id)
             :details (list :entry entry-id))))
        (handler-case
            (let* ((erased-program (erase-program checked-program))
                   (entry-arguments
                     (if (eq kind :osworld)
                         (list
                          (make-erased-runtime-value
                           :value
                           (runtime-make-osworld-handle
                            :ready :token "os-world-0")))
                         nil))
                   (value
                     (let ((*program-arguments* args))
                       (eval-erased-term
                        (make-erased-app
                         :function function-term
                         :arguments entry-arguments)
                        erased-program))))
              (when (eq kind :osworld)
                (unless (and (rt-handle-p value)
                             (eq (rt-handle-state value) :done))
                  (signal-runtime-error
                   :osworld-not-done
                   "OSWorld entry must return an OSWorld(Done) token"
                   :value value)))
              value)
          (erasure-error (condition)
            (erasure-error->diagnostic condition))
          (runtime-error (condition)
            (runtime-error->diagnostic condition)))))))

(defun run-source (source
                   &key
                     (module-name "main")
                     (entry "main")
                     (args nil))
  (let ((*diagnostic-source* source))
    (let ((checked (check-source source :module-name module-name)))
      (if (diagnostic-p checked)
          checked
          (run-checked-program checked module-name entry :args args)))))
