(in-package #:castam)

(defstruct ffi-object
  entries)

(defstruct ffi-array
  items)

(defstruct ffi-manifest
  (target "native")
  (libraries nil)
  (oracles nil))

(defstruct ffi-schema
  kind
  element
  fields
  additional)

(defun ffi-schema (kind &key element fields additional)
  (make-ffi-schema :kind kind
                   :element element
                   :fields fields
                   :additional additional))

(defparameter *ffi-any-schema* (ffi-schema :any))
(defparameter *ffi-string-schema* (ffi-schema :string))
(defparameter *ffi-descriptor-schema* (ffi-schema :descriptor))
(defparameter *ffi-string-list-schema*
  (ffi-schema :array :element *ffi-string-schema*))
(defparameter *ffi-descriptor-list-schema*
  (ffi-schema :array :element *ffi-descriptor-schema*))
(defparameter *ffi-library-schema*
  (ffi-schema
   :object
   :fields (list (cons "id" *ffi-string-schema*)
                 (cons "name" *ffi-string-schema*)
                 (cons "mode" *ffi-string-schema*)
                 (cons "search" *ffi-string-list-schema*))
   :additional *ffi-any-schema*))
(defparameter *ffi-libraries-schema*
  (ffi-schema :array :element *ffi-library-schema*))
(defparameter *ffi-handle-descriptor-schema*
  (ffi-schema
   :object
   :fields (list (cons "handle" *ffi-string-schema*))
   :additional *ffi-any-schema*))
(defparameter *ffi-oracle-schema*
  (ffi-schema
   :object
   :fields (list (cons "library" *ffi-string-schema*)
                 (cons "symbol" *ffi-string-schema*)
                 (cons "abi" *ffi-string-schema*)
                 (cons "purity" *ffi-string-schema*)
                 (cons "args" *ffi-descriptor-list-schema*)
                 (cons "result" *ffi-descriptor-schema*)
                 (cons "failure" *ffi-string-schema*)
                 (cons "representation" *ffi-string-schema*)
                 (cons "table" *ffi-string-schema*)
                 (cons "cleanup" *ffi-string-schema*))
   :additional *ffi-any-schema*))

(defun ffi-schema-description (schema)
  (case (ffi-schema-kind schema)
    (:string "a string")
    (:integer "an integer")
    (:number "a number")
    (:array "an array")
    (:object "an object")
    (:descriptor "a descriptor")
    (t "a value")))

(defun ffi-schema-field (schema key)
  (when (and schema (eq (ffi-schema-kind schema) :object))
    (let ((entry (assoc key (ffi-schema-fields schema) :test #'string=)))
      (if entry
          (cdr entry)
          (ffi-schema-additional schema)))))

(defun ffi-signal-schema-error (parser schema)
  (signal-parser-error
   parser
   (format nil "expected ~A, got ~S"
           (ffi-schema-description schema)
           (token-lexeme (parser-peek parser)))))

(defun ffi-object-get (object key)
  (when (ffi-object-p object)
    (cdr (assoc key (ffi-object-entries object) :test #'string=))))

(defun ffi-object-has-p (object key)
  (and (ffi-object-p object)
       (not (null (assoc key (ffi-object-entries object) :test #'string=)))))

(defun ffi-symbol (parser)
  (let ((token (parser-peek parser)))
    (unless (eq (token-kind token) :identifier)
      (signal-parser-error
       parser
       (format nil "expected an identifier, got ~S" (token-lexeme token))))
    (parser-consume parser)
    (let ((result (token-lexeme token)))
      (loop while (and (or (parser-punctuator-p parser "-")
                           (parser-punctuator-p parser "."))
                       (eq (token-kind (parser-peek parser 1)) :identifier))
            do (let ((separator
                       (token-lexeme (parser-consume parser))))
                 (setf result
                       (concatenate
                        'string result separator
                        (token-lexeme (parser-consume parser))))))
      result)))

(defun parse-ffi-value (parser &optional schema)
  (let ((token (parser-peek parser))
        (kind (when schema (ffi-schema-kind schema))))
    (cond
      ((eq (token-kind token) :string)
       (unless (or (null schema)
                   (member kind '(:any :string :descriptor)))
         (ffi-signal-schema-error parser schema))
       (parser-consume parser)
       (token-value token))
      ((member (token-kind token) '(:integer :float))
       (unless (or (null schema)
                   (member kind '(:any :integer :number)))
         (ffi-signal-schema-error parser schema))
       (parser-consume parser)
       (parse-integer (token-lexeme token)))
      ((parser-punctuator-p parser "{")
       (unless (or (null schema)
                   (member kind '(:any :object :descriptor)))
         (ffi-signal-schema-error parser schema))
       (parse-ffi-object
        parser
        (cond
          ((null schema) nil)
          ((eq kind :object) schema)
          ((eq kind :descriptor) *ffi-handle-descriptor-schema*)
          (t nil))))
      ((parser-punctuator-p parser "[")
       (unless (or (null schema)
                   (member kind '(:any :array)))
         (ffi-signal-schema-error parser schema))
       (parse-ffi-array
        parser
        (when (and schema (eq kind :array))
          (ffi-schema-element schema))))
      (t
       (signal-parser-error
        parser
        (format nil "expected an FFI value, got ~S" (token-lexeme token)))))))

(defun parse-ffi-object (parser &optional schema)
  (parser-expect-punctuator parser "{")
  (let ((entries nil)
        (seen nil))
    (loop until (parser-punctuator-p parser "}")
          do (let* ((key (ffi-symbol parser))
                    (value (progn
                             (parser-expect-punctuator parser "=")
                             (parse-ffi-value
                              parser (ffi-schema-field schema key)))))
               (when (member key seen :test #'string=)
                 (signal-parser-error
                  parser
                  (format nil "duplicate FFI object key ~S" key)))
               (push key seen)
               (push (cons key value) entries)
               (when (parser-punctuator-p parser ",")
                 (parser-consume parser))))
    (parser-expect-punctuator parser "}")
    (make-ffi-object :entries (nreverse entries))))

(defun parse-ffi-array (parser &optional element-schema)
  (parser-expect-punctuator parser "[")
  (let ((items nil))
    (loop until (parser-punctuator-p parser "]")
          do (push (parse-ffi-value parser element-schema) items)
             (when (parser-punctuator-p parser ",")
               (parser-consume parser)))
    (parser-expect-punctuator parser "]")
    (make-ffi-array :items (nreverse items))))

(defun ffi-find-library (libraries library-id)
  (when (ffi-array-p libraries)
    (find-if (lambda (entry)
               (and (ffi-object-p entry)
                    (equal (ffi-object-get entry "id") library-id)))
             (ffi-array-items libraries))))

(defun ffi-validate-libraries-array (libraries parser)
  (let ((seen-ids nil))
    (dolist (entry (ffi-array-items libraries))
      (unless (ffi-object-p entry)
        (signal-parser-error
         parser "each FFI libraries entry must be an object"))
      (let ((lib-id (ffi-object-get entry "id")))
        (unless (and (stringp lib-id) (plusp (length lib-id)))
          (signal-parser-error
           parser "each FFI libraries entry requires a non-empty string id"))
        (when (member lib-id seen-ids :test #'string=)
          (signal-parser-error
           parser (format nil "duplicate FFI library id ~S" lib-id)))
        (push lib-id seen-ids)))))

(defun parse-ffi-manifest-source (source)
  (let ((parser (make-parser :tokens (tokenize source)))
        (target "native")
        (libraries nil)
        (oracles nil)
        (seen-oracles nil))
    (loop until (parser-eof-p parser)
          do (let ((keyword (ffi-symbol parser)))
               (cond
                 ((string= keyword "target")
                  (parser-expect-punctuator parser "=")
                  (let ((value (parse-ffi-value parser
                                                *ffi-string-schema*)))
                    (unless (stringp value)
                      (signal-parser-error parser "target must be a string"))
                    (setf target value)))
                 ((string= keyword "libraries")
                  (parser-expect-punctuator parser "=")
                  (let ((value (parse-ffi-value parser
                                                *ffi-libraries-schema*)))
                    (unless (ffi-array-p value)
                      (signal-parser-error
                       parser
                       "libraries must be an array of { id, name, mode, search } objects"))
                    (ffi-validate-libraries-array value parser)
                    (setf libraries value)))
                 ((string= keyword "oracle")
                  (signal-parser-error
                   parser
                   "FFI oracle bindings use 'Name = oracle { ... }', not 'oracle Name = { ... }'"))
                 (t
                  (parser-expect-punctuator parser "=")
                  (if (parser-keyword-p parser "oracle")
                      (progn
                        (parser-consume parser)
                        (let ((value (parse-ffi-value parser *ffi-oracle-schema*)))
                          (unless (ffi-object-p value)
                            (signal-parser-error parser "oracle binding must be an object"))
                          (when (member keyword seen-oracles :test #'string=)
                            (signal-parser-error
                             parser
                             (format nil "duplicate oracle binding ~S" keyword)))
                          (push keyword seen-oracles)
                          (push (cons keyword value) oracles)))
                      (signal-parser-error
                       parser
                       (format nil "unknown FFI manifest entry ~S (expected 'Name = oracle { ... }')"
                               keyword)))))))
    (make-ffi-manifest
     :target target
     :libraries libraries
     :oracles (nreverse oracles))))



(defun surface-oracle-annotation-ends-in-universe-p (surface)
  (cond
    ((surface-variable-p surface)
     (let ((name (surface-variable-name surface)))
       (or (string= name "Type")
           (string= name "TypeUniverse"))))
    ((and (surface-application-p surface)
          (surface-variable-p (surface-application-function surface))
          (string= (surface-variable-name
                    (surface-application-function surface))
                   "TypeUniverse"))
     t)
    ((surface-function-type-p surface)
     (surface-oracle-annotation-ends-in-universe-p
      (surface-function-type-result surface)))
    ((surface-total-p surface)
     (surface-oracle-annotation-ends-in-universe-p
      (surface-total-type surface)))
    ((surface-multiplicity-p surface)
     (surface-oracle-annotation-ends-in-universe-p
      (surface-multiplicity-type surface)))
    (t nil)))

(defun surface-type-level-expression-syntax-p (node)
  (cond
    ((or (surface-choice-p node)
         (surface-newtype-p node)
         (surface-combination-type-p node)
         (surface-function-type-p node)
         (surface-total-p node)
         (surface-multiplicity-p node)
         (surface-variable-p node)
         (surface-application-p node)
         (surface-implicit-application-p node))
     t)
    ((surface-lambda-p node)
     (surface-type-level-expression-syntax-p
      (surface-lambda-body node)))
    (t nil)))

(defun declaration-diagnostic (code message item &key details)
  (make-diagnostic
   :phase :module
   :code code
   :message message
   :span (surface-span item)
   :details details
   :source *diagnostic-source*
   :path *diagnostic-path*))

(defun validate-declaration-items (items &key (allow-exports t))
  (let ((seen-oracles nil)
        (allowed nil)
        (diagnostics nil))
    (flet ((reject (message item &key details)
             (push (declaration-diagnostic
                    :invalid-declaration message item
                    :details details)
                   diagnostics)))
      (dolist (item items)
        (cond
          ((surface-error-p item)
           nil)
          ((surface-oracle-p item)
           (let ((name (surface-oracle-name item)))
             (if (member name seen-oracles :test #'string=)
                 (push (declaration-diagnostic
                        :duplicate-oracle
                        (format nil "duplicate oracle declaration ~S" name)
                        item
                        :details (list :name name))
                       diagnostics)
                 (progn
                   (push name seen-oracles)
                   (push item allowed)))))
          ((surface-signature-p item)
           (push item allowed))
          ((or (surface-import-p item)
               (surface-import-impl-p item))
           (push item allowed))
          ((or (surface-export-p item)
               (surface-export-impl-p item))
           (if allow-exports
               (push item allowed)
               (reject
                "export declarations are not allowed in a paired declaration overlay"
                item
                :details (list :kind :export))))
          ((surface-binding-p item)
           (let ((value (surface-binding-value item))
                 (annotation (surface-binding-annotation item)))
             (cond
               ((surface-interface-p value)
                (push item allowed))
               ((surface-impl-p value)
                (reject
                 "implementation blocks are not allowed in declaration files"
                 item
                 :details (list :kind :impl
                                :name (surface-binding-name item))))
               ((and annotation
                     (not (surface-oracle-annotation-ends-in-universe-p
                           annotation)))
                (reject
                 (format nil
                         "declaration binding ~S must declare a type-level type"
                         (surface-binding-name item))
                 item
                 :details (list :name (surface-binding-name item)
                                :kind :runtime-definition)))
               ((surface-type-level-expression-syntax-p value)
                (push item allowed))
               (t
                (reject
                 (format nil
                         "declaration file does not allow runtime definition ~S"
                         (surface-binding-name item))
                 item
                 :details (list :name (surface-binding-name item)
                                :kind :runtime-definition))))))
          ((surface-instance-binding-p item)
           (reject
            "implementation blocks are not allowed in declaration files"
            item
            :details (list :kind :impl)))
          ((surface-pattern-binding-p item)
           (reject
            "pattern bindings are not allowed in declaration files"
            item
            :details (list :kind :pattern-binding)))
          ((surface-proof-block-p item)
           (reject
            "proof blocks are not allowed in declaration files"
            item
            :details (list :kind :proof-block
                           :name (surface-proof-block-target-name item))))
          ((surface-namespace-p item)
           (let* ((body (surface-namespace-body item))
                  (entries (surface-combination-entries body)))
             (multiple-value-bind (namespace-allowed namespace-diagnostics)
                 (validate-declaration-items
                  entries :allow-exports nil)
               (dolist (diagnostic namespace-diagnostics)
                 (push diagnostic diagnostics))
               (when namespace-allowed
                 (let ((new-body
                         (if (and namespace-allowed
                                  (every #'surface-signature-p
                                         namespace-allowed))
                             (make-surface-combination-type
                              :keys namespace-allowed
                              :span (surface-span body))
                             (make-surface-combination
                              :keys namespace-allowed
                              :span (surface-span body)))))
                   (push
                    (make-surface-namespace
                     :target (surface-namespace-target item)
                     :body new-body
                     :span (surface-span item)
                     :documentation
                     (surface-namespace-documentation item))
                    allowed))))))
          ((surface-mutual-p item)
           (reject
            "mutual blocks are not allowed in declaration files"
            item
            :details (list :kind :mutual)))
          (t
           (reject
            "declaration file does not allow this top-level item"
            item)))))
    (values (nreverse allowed) (nreverse diagnostics))))

(defun parse-declaration-overlay-source (source &key (allow-exports t))
  (let* ((program (parse-program-raw source))
         (items (surface-program-items program)))
    (multiple-value-bind (allowed diagnostics)
        (validate-declaration-items items :allow-exports allow-exports)
      (when diagnostics
        (error 'castam-elaboration-error
               :diagnostic (first diagnostics)))
      allowed)))

(defun surface-expression-contains-name-p (surface names)
  (labels ((walk (node)
             (cond
               ((and (consp node)
                     (eq (first node) :variable)
                     (member (second node) names :test #'string=))
                t)
               ((consp node)
                (some #'walk node))
               (t nil))))
    (walk (surface-ast->s-expression surface))))

(defun ffi-surface-unwrap-multiplicity (surface)
  (let ((erased nil))
    (loop while (surface-multiplicity-p surface)
          do (when (string-equal (string (surface-multiplicity-kind surface))
                                 "erase")
               (setf erased t))
             (setf surface (surface-multiplicity-type surface)))
    (values surface erased)))

(defun ffi-surface-erased-annotation-p (surface)
  (multiple-value-bind (inner erased)
      (ffi-surface-unwrap-multiplicity surface)
    (or erased
        (and (surface-variable-p inner)
             (string= (surface-variable-name inner) "Type")))))

(defun ffi-surface-type-head-name (surface)
  (multiple-value-bind (inner erased)
      (ffi-surface-unwrap-multiplicity surface)
    (declare (ignore erased))
    (loop while (or (surface-application-p inner)
                    (surface-total-p inner))
          do (setf inner
                   (if (surface-application-p inner)
                       (surface-application-function inner)
                       (surface-total-type inner))))
    (when (surface-variable-p inner)
      (surface-variable-name inner))))

(defun ffi-surface-token-kind (surface)
  (let ((head (ffi-surface-type-head-name surface)))
    (cond
      ((equal head "IO") "IO")
      ((equal head "World") "World")
      (t nil))))

(defun ffi-surface-result-layout (result)
  (multiple-value-bind (inner erased)
      (ffi-surface-unwrap-multiplicity result)
    (declare (ignore erased))
    (when (surface-total-p inner)
      (setf inner (surface-total-type inner)))
    (let ((token (ffi-surface-token-kind inner)))
      (cond
        (token
         (list :kind :token :token-kind token))
        ((surface-combination-type-p inner)
         (let ((fields nil))
           (dolist (field (surface-combination-type-keys inner))
             (when (surface-signature-p field)
               (let ((annotation (surface-signature-annotation field)))
                 (unless (ffi-surface-erased-annotation-p annotation)
                   (let ((field-token (ffi-surface-token-kind annotation)))
                     (push (if field-token
                               (list :token field-token)
                               (list :value))
                           fields))))))
           (list :kind :record :fields (nreverse fields))))
        (t
         (list :kind :value))))))

(defun ffi-surface-signature-layout (annotation)
  (multiple-value-bind (inner erased)
      (ffi-surface-unwrap-multiplicity annotation)
    (declare (ignore erased))
    (when (surface-total-p inner)
      (setf inner (surface-total-type inner)))
    (when (surface-function-type-p inner)
      (let ((runtime-index 0)
            (tokens nil))
        (dolist (parameter (surface-function-type-parameters inner))
          (let ((parameter-annotation
                  (surface-parameter-annotation parameter)))
            (unless (ffi-surface-erased-annotation-p parameter-annotation)
              (let ((token (ffi-surface-token-kind parameter-annotation)))
                (when token
                  (push (cons runtime-index token) tokens)))
              (incf runtime-index))))
        (list :token-args (nreverse tokens)
              :result-layout
              (ffi-surface-result-layout
               (surface-function-type-result inner)))))))

(defun ffi-effectful-declaration-names (declarations manifest)
  (when manifest
    (let ((entries (ffi-manifest-oracles manifest)))
      (loop for declaration in declarations
            when (surface-oracle-p declaration)
              append
              (let* ((name (surface-oracle-name declaration))
                     (binding
                       (cdr (assoc name entries :test #'string=))))
                (when (and binding
                           (equal (ffi-object-get binding "purity")
                                  "effect"))
                  (list name)))))))

(defun ffi-pure-scalar-p (value)
  (and (stringp value)
       (member value
               '("f64" "f32" "i8" "i16" "i32" "i64"
                 "u8" "u16" "u32" "u64"
                 "bool" "unit" "utf8-string" "utf8string" "string" "bytes")
               :test #'string=)))

(defun ffi-validate-descriptor
    (descriptor opaque-names pure-p allow-effects path)
  (cond
    ((stringp descriptor)
     (when (or (member descriptor '("ptr" "callback" "pointer" "raw-pointer")
                         :test #'string=)
               (and pure-p (not (ffi-pure-scalar-p descriptor))))
       (module-fail :invalid-ffi-marshal
                    (format nil "invalid FFI marshalling descriptor ~S"
                            descriptor)
                    :details (list :path path :descriptor descriptor)))
     descriptor)
    ((ffi-object-p descriptor)
     (let ((handle (ffi-object-get descriptor "handle")))
       (unless (and (stringp handle)
                    (member handle opaque-names :test #'string=))
         (module-fail :invalid-ffi-marshal
                      "FFI handle descriptor must reference a declared opaque oracle type"
                      :details (list :path path :descriptor descriptor)))
       (when (and pure-p (not allow-effects))
         (module-fail :pure-ffi-handle
                      "pure FFI cannot use opaque handles"
                      :details (list :path path :handle handle)))
       descriptor))
    (t
     (module-fail :invalid-ffi-marshal
                  "FFI marshalling descriptor must be a descriptor string or handle object"
                  :details (list :path path :descriptor descriptor)))))

(defun ffi-validate-argument-list (value opaque-names pure-p path)
  (unless (ffi-array-p value)
    (module-fail :invalid-ffi-binding
                 "oracle binding args must be an array"
                 :details (list :path path)))
  (mapcar (lambda (descriptor)
            (ffi-validate-descriptor
             descriptor opaque-names pure-p t path))
          (ffi-array-items value)))

(defun validate-ffi-manifest (manifest declarations path)
  (let* ((declarations
           (remove-if-not #'surface-oracle-p declarations))
         (target (ffi-manifest-target manifest)))
    (dolist (declaration declarations)
      (unless (surface-oracle-annotation declaration)
        (module-fail :missing-signature
                     (format nil "oracle declaration ~S requires a type signature"
                             (surface-oracle-name declaration))
                     :details (list :path path :name (surface-oracle-name declaration)))))
    (let* ((declaration-names
             (mapcar #'surface-oracle-name declarations))
           (opaque-names
             (mapcar #'surface-oracle-name
                     (remove-if-not
                      (lambda (declaration)
                        (surface-oracle-annotation-ends-in-universe-p
                         (surface-oracle-annotation declaration)))
                      declarations)))
           (binding-entries (ffi-manifest-oracles manifest))
           (binding-names (mapcar #'car binding-entries))
           (libraries (ffi-manifest-libraries manifest)))
    (unless (string= target "native")
      (module-fail :ffi-target-mismatch
                   (format nil "FFI manifest targets ~S, current target is native"
                           target)
                   :details (list :path path :target target)))
    (when libraries
      (unless (ffi-array-p libraries)
        (module-fail :invalid-ffi-binding
                     "FFI libraries must be an array of { id, name, mode, search } objects"
                     :details (list :path path)))
      (let ((seen-ids nil))
        (dolist (entry (ffi-array-items libraries))
          (unless (ffi-object-p entry)
            (module-fail :invalid-ffi-binding
                         "FFI libraries entry must be an object"
                         :details (list :path path)))
          (let ((lib-id (ffi-object-get entry "id")))
            (unless (and (stringp lib-id) (plusp (length lib-id)))
              (module-fail :invalid-ffi-binding
                           "FFI libraries entry requires a non-empty string id"
                           :details (list :path path)))
            (when (member lib-id seen-ids :test #'string=)
              (module-fail :invalid-ffi-binding
                           (format nil "duplicate FFI library id ~S" lib-id)
                           :details (list :path path :library lib-id)))
            (push lib-id seen-ids)))))
    (dolist (name binding-names)
      (unless (member name declaration-names :test #'string=)
        (module-fail :unknown-ffi-binding
                     (format nil "FFI binding ~S has no declaration" name)
                     :details (list :path path :name name))))
    (dolist (name declaration-names)
      (unless (member name binding-names :test #'string=)
        (module-fail :missing-ffi-binding
                     (format nil "oracle declaration ~S has no FFI binding" name)
                     :details (list :path path :name name))))
    (dolist (declaration declarations)
      (let* ((name (surface-oracle-name declaration))
             (binding (cdr (assoc name binding-entries :test #'string=)))
             (opaque-p (member name opaque-names :test #'string=)))
        (when opaque-p
          (when (or (ffi-object-has-p binding "symbol")
                    (ffi-object-has-p binding "library")
                    (ffi-object-has-p binding "purity"))
            (module-fail :invalid-ffi-binding
                         (format nil "opaque oracle type ~S cannot bind a symbol" name)
                         :details (list :path path :name name)))
          (unless (and (stringp (ffi-object-get binding "representation"))
                       (plusp (length (ffi-object-get binding "representation")))
                       (stringp (ffi-object-get binding "table")))
            (module-fail :invalid-ffi-binding
                         (format nil "opaque oracle type ~S requires representation and table"
                                 name)
                         :details (list :path path :name name)))
          (let ((cleanup (ffi-object-get binding "cleanup")))
            (when (and cleanup
                       (not (member cleanup declaration-names :test #'string=)))
              (module-fail :invalid-ffi-binding
                           (format nil "cleanup oracle ~S is not declared" cleanup)
                           :details (list :path path :name name :cleanup cleanup)))))
        (unless opaque-p
          (let* ((purity (ffi-object-get binding "purity"))
                 (has-effect
                   (surface-expression-contains-name-p
                    (surface-oracle-annotation declaration)
                    '("IO" "World")))
                 (library (ffi-object-get binding "library"))
                 (symbol (ffi-object-get binding "symbol"))
                 (abi (ffi-object-get binding "abi"))
                 (args (ffi-object-get binding "args"))
                 (result (ffi-object-get binding "result"))
                 (failure (ffi-object-get binding "failure"))
                 (libraries (ffi-manifest-libraries manifest)))
            (unless (and (stringp purity)
                         (member purity '("pure" "effect") :test #'string=))
              (module-fail :invalid-ffi-binding
                           (format nil "oracle binding ~S requires purity \"pure\" or \"effect\"" name)
                           :details (list :path path :name name)))
            (unless (and (stringp library)
                         (stringp symbol)
                         (stringp abi)
                         (ffi-array-p args)
                         result
                         failure)
              (module-fail :invalid-ffi-binding
                           (format nil "oracle binding ~S is missing required fields" name)
                           :details (list :path path :name name)))
            (unless (ffi-array-p libraries)
              (module-fail :missing-ffi-library
                           "FFI manifest has oracle functions but no libraries array"
                           :details (list :path path :name name)))
            (unless (ffi-find-library libraries library)
              (module-fail :missing-ffi-library
                           (format nil "library ~S is not declared in libraries" library)
                           :details (list :path path :name name :library library)))
            (if (string= purity "pure")
                (progn
                  (when has-effect
                    (module-fail :ffi-purity-mismatch
                                 (format nil "pure FFI ~S has an effect token in its signature" name)
                                 :details (list :path path :name name)))
                  (ffi-validate-argument-list args opaque-names t path)
                  (ffi-validate-descriptor result opaque-names t nil path)
                  (unless (and (stringp failure)
                               (plusp (length failure)))
                    (module-fail :invalid-ffi-binding
                                 (format nil "pure FFI ~S must declare failure semantics" name)
                                 :details (list :path path :name name))))
                (progn
                  (unless has-effect
                    (module-fail :ffi-purity-mismatch
                                 (format nil "effect FFI ~S lacks an effect token in its signature" name)
                                 :details (list :path path :name name)))
                  (ffi-validate-argument-list args opaque-names nil path)
                  (ffi-validate-descriptor result opaque-names nil t path)
                  (unless (and (stringp failure)
                               (plusp (length failure)))
                    (module-fail :invalid-ffi-binding
                                 (format nil "effect FFI ~S must declare failure semantics" name)
                                 :details (list :path path :name name))))))))))
    manifest))

(defun ffi-runtime-descriptor (descriptor)
  (cond
    ((stringp descriptor) descriptor)
    ((ffi-object-p descriptor)
     (let ((handle (ffi-object-get descriptor "handle")))
       (if (stringp handle)
           (list :handle handle)
           descriptor)))
    (t descriptor)))

(defun module-oracle-bindings (module-name declarations manifest)
  (when manifest
    (let ((entries (ffi-manifest-oracles manifest))
          (result nil))
      (dolist (declaration declarations)
        (when (surface-oracle-p declaration)
          (let* ((name (surface-oracle-name declaration))
                 (binding (cdr (assoc name entries :test #'string=))))
            (when (and binding
                       (not (surface-oracle-annotation-ends-in-universe-p
                             (surface-oracle-annotation declaration))))
              (let* ((args (ffi-object-get binding "args"))
                     (result-value (ffi-object-get binding "result"))
                     (layout
                       (ffi-surface-signature-layout
                        (surface-oracle-annotation declaration))))
                (push
                 (cons (format nil "~A:~A" module-name name)
                       (list :library (ffi-object-get binding "library")
                             :symbol (ffi-object-get binding "symbol")
                             :abi (ffi-object-get binding "abi")
                             :purity (ffi-object-get binding "purity")
                             :args (when (ffi-array-p args)
                                     (mapcar #'ffi-runtime-descriptor
                                             (ffi-array-items args)))
                             :result (ffi-runtime-descriptor result-value)
                             :failure (ffi-object-get binding "failure")
                             :token-args (getf layout :token-args)
                             :result-layout (getf layout :result-layout)))
                 result))))))
      (nreverse result))))
