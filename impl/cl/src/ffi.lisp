(in-package #:castam)

(defstruct ffi-object
  entries)

(defstruct ffi-array
  items)

(defstruct ffi-manifest
  (target "native")
  (libraries nil)
  (oracles nil))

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
    (let ((parts (list (token-lexeme token))))
      (loop while (and (parser-punctuator-p parser "-")
                       (eq (token-kind (parser-peek parser 1)) :identifier))
            do (parser-consume parser)
               (push (token-lexeme (parser-consume parser)) parts))
      (format nil "~{~A~^~}" (nreverse parts)))))

(defun parse-ffi-value (parser)
  (let ((token (parser-peek parser)))
    (cond
      ((eq (token-kind token) :string)
       (parser-consume parser)
       (token-value token))
      ((member (token-kind token) '(:integer :float))
       (parser-consume parser)
       (parse-integer (token-lexeme token)))
      ((parser-punctuator-p parser "{")
       (parse-ffi-object parser))
      ((parser-punctuator-p parser "[")
       (parse-ffi-array parser))
      ((eq (token-kind token) :identifier)
       (ffi-symbol parser))
      (t
       (signal-parser-error
        parser
        (format nil "expected an FFI value, got ~S" (token-lexeme token)))))))

(defun parse-ffi-object (parser)
  (parser-expect-punctuator parser "{")
  (let ((entries nil)
        (seen nil))
    (loop until (parser-punctuator-p parser "}")
          do (let* ((key (ffi-symbol parser))
                    (value (progn
                             (parser-expect-punctuator parser "=")
                             (parse-ffi-value parser))))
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

(defun parse-ffi-array (parser)
  (parser-expect-punctuator parser "[")
  (let ((items nil))
    (loop until (parser-punctuator-p parser "]")
          do (push (parse-ffi-value parser) items)
             (when (parser-punctuator-p parser ",")
               (parser-consume parser)))
    (parser-expect-punctuator parser "]")
    (make-ffi-array :items (nreverse items))))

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
                  (let ((value (parse-ffi-value parser)))
                    (unless (stringp value)
                      (signal-parser-error parser "target must be a string"))
                    (setf target value)))
                 ((string= keyword "libraries")
                  (parser-expect-punctuator parser "=")
                  (let ((value (parse-ffi-value parser)))
                    (unless (ffi-object-p value)
                      (signal-parser-error parser "libraries must be an object"))
                    (setf libraries value)))
                 ((string= keyword "oracle")
                  (let* ((name (ffi-symbol parser))
                         (value (progn
                                  (parser-expect-punctuator parser "=")
                                  (parse-ffi-value parser))))
                    (unless (ffi-object-p value)
                      (signal-parser-error parser "oracle binding must be an object"))
                    (when (member name seen-oracles :test #'string=)
                      (signal-parser-error
                       parser
                       (format nil "duplicate oracle binding ~S" name)))
                    (push name seen-oracles)
                    (push (cons name value) oracles)))
                 (t
                  (signal-parser-error
                   parser
                   (format nil "unknown FFI manifest entry ~S" keyword))))))
    (make-ffi-manifest
     :target target
     :libraries libraries
     :oracles (nreverse oracles))))

(defun parse-declaration-overlay-source (source)
  (let* ((program (parse-program-raw source))
         (items (surface-program-items program))
         (seen nil))
    (dolist (item items)
      (unless (surface-oracle-p item)
        (module-fail :invalid-declaration-overlay
                     "declaration overlay only allows oracle declarations"
                     :span (surface-span item)))
      (let ((name (surface-oracle-name item)))
        (when (member name seen :test #'string=)
          (module-fail :duplicate-oracle
                       (format nil "duplicate oracle declaration ~S" name)
                       :span (surface-oracle-span item)
                       :details (list :name name)))
        (push name seen)))
    items))

(defun surface-oracle-annotation-ends-in-universe-p (surface)
  (cond
    ((surface-variable-p surface)
     (string= (surface-variable-name surface) "Type"))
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

(defun ffi-pure-scalar-p (value)
  (and (stringp value)
       (member value
               '("f64" "f32" "i64" "i32" "u64" "u32"
                 "bool" "unit" "utf8-string" "string" "bytes")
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
  (let* ((target (ffi-manifest-target manifest))
         (declaration-names
           (mapcar #'surface-oracle-name declarations))
         (opaque-names
           (mapcar #'surface-oracle-name
                   (remove-if-not
                    (lambda (declaration)
                      (surface-oracle-annotation-ends-in-universe-p
                       (surface-oracle-annotation declaration)))
                    declarations)))
         (binding-entries (ffi-manifest-oracles manifest))
         (binding-names (mapcar #'car binding-entries)))
    (unless (string= target "native")
      (module-fail :ffi-target-mismatch
                   (format nil "FFI manifest targets ~S, current target is native"
                           target)
                   :details (list :path path :target target)))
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
            (unless (ffi-object-p libraries)
              (module-fail :missing-ffi-library
                           "FFI manifest has oracle functions but no libraries table"
                           :details (list :path path :name name)))
            (unless (ffi-object-get libraries library)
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
                  (when (or (null failure) (and (stringp failure) (zerop (length failure))))
                    (module-fail :invalid-ffi-binding
                                 (format nil "pure FFI ~S must declare failure semantics" name)
                                 :details (list :path path :name name))))
                (progn
                  (unless has-effect
                    (module-fail :ffi-purity-mismatch
                                 (format nil "effect FFI ~S lacks an effect token in its signature" name)
                                 :details (list :path path :name name)))
                  (ffi-validate-argument-list args opaque-names nil path)
                  (ffi-validate-descriptor result opaque-names nil t path)))))))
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
        (let* ((name (surface-oracle-name declaration))
               (binding (cdr (assoc name entries :test #'string=))))
          (when (and binding
                     (not (surface-oracle-annotation-ends-in-universe-p
                           (surface-oracle-annotation declaration))))
            (let ((args (ffi-object-get binding "args"))
                  (result-value (ffi-object-get binding "result")))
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
                           :failure (ffi-object-get binding "failure")))
               result)))))
      (nreverse result))))
