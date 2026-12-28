(in-package #:castam)

(declaim (ftype (function (t) t) constraint-status-code)
         (ftype (function (t t t t) (values t t))
                lookup-lexical-dictionary)
         (ftype (function (t t t) t) match-instance-head)
         (ftype (function (t &optional t) t) semantic-has-unsolved-meta-p)
         (ftype (function (t t t) t) substitute-semantic-pattern)
         (ftype (function (t) t) type-arguments-size)
         (ftype (function (t t t t t) (values t t))
                resolve-constraint-goal)
         (ftype (function (t t t t t &key (:stack t)) (values t t))
                resolve-interface-goal))

(defstruct interface-param
  name
  type-core
  binder)

(defstruct interface-constraint-spec
  interface-id
  interface-name
  field-name
  arg-cores
  span)

(defstruct interface-method
  name
  type-core
  span)

(defstruct interface-info
  id
  name
  parameters
  superconstraints
  methods
  signature-core
  span)

(defstruct instance-info
  id
  interface-id
  interface-name
  head-args
  var-level-map
  type-param-count
  subgoals
  binder-count
  span
  path
  method-spans)

(defparameter *unrestricted-interface-id* "std:Unrestricted")
(defparameter *unrestricted-interface-name* "Unrestricted")

(defun lookup-interface-by-name (state name)
  (find name (elaboration-state-interfaces state)
        :key #'interface-info-name
        :test #'string=))

(defun lookup-interface-by-id (state id)
  (find id (elaboration-state-interfaces state)
        :key #'interface-info-id
        :test #'string=))

(defun parse-interface-application-surface (surface)
  (cond
    ((surface-variable-p surface)
     (values (surface-variable-name surface) nil t))
    ((and (surface-application-p surface)
          (surface-variable-p (surface-application-function surface)))
     (values (surface-variable-name
              (surface-application-function surface))
             (surface-application-arguments surface)
             t))
    (t
     (values nil nil nil))))

(defun evaluate-context-value (state context core)
  (eval-core core
             (kernel-env-for-depth (kernel-context-depth context))
             (elaboration-state-global-env state)))

(defun elaborate-interface-argument-list
    (state context interface arg-surfaces node)
  (let* ((params (interface-info-parameters interface))
         (expected (length params)))
    (unless (= expected (length arg-surfaces))
      (elaborate-fail
       :invalid-instance-head
       (format nil "interface ~A expects ~D argument~:P, got ~D"
               (interface-info-name interface)
               expected
               (length arg-surfaces))
       node))
    (let* ((global-env (elaboration-state-global-env state))
           (signature-pi
             (eval-core (interface-info-signature-core interface)
                        nil global-env))
           (prior-values nil)
           (arg-cores nil)
           (arg-values nil))
      (loop for arg-surface in arg-surfaces
            do (let ((domain (instantiate-pi-domain signature-pi prior-values)))
                 (multiple-value-bind (core type)
                     (elaborate-infer state context arg-surface)
                   (ensure-elaborate-type-compatible
                    state type domain context
                    (kernel-context-depth context)
                    (surface-span arg-surface) arg-surface)
                   (let ((value (evaluate-context-value state context core)))
                     (push core arg-cores)
                     (push value arg-values)
                     (setf prior-values (append prior-values (list value)))))))
      (values (nreverse arg-cores)
              (nreverse arg-values)))))

(defun constraints-equivalent-p (interface-id left-args right-args)
  (and (= (length left-args) (length right-args))
       (every (lambda (left right)
                (multiple-value-bind (ok reason)
                    (convert-canonical left right)
                  (declare (ignore reason))
                  ok))
              left-args right-args)))

(defun elaborate-implicit-constraint-binders
    (state context constraints node)
  (let ((cur context)
        (binders nil)
        (seen nil)
        (global-env (elaboration-state-global-env state))
        (counter 0))
    (dolist (constraint-surface constraints)
      (multiple-value-bind (interface-name arg-surfaces parsed)
          (parse-interface-application-surface constraint-surface)
        (unless parsed
          (elaborate-fail :invalid-constraint
                          "constraint must be an interface application"
                          constraint-surface))
        (cond
          ((string= interface-name *unrestricted-interface-name*)
           (unless (= 1 (length arg-surfaces))
             (elaborate-fail :invalid-constraint
                             "Unrestricted expects exactly one type argument"
                             constraint-surface))
           (multiple-value-bind (arg-core arg-semantic)
               (elaborate-surface-type
                state cur (first arg-surfaces))
             (unless (some (lambda (existing)
                             (constraints-equivalent-p
                              *unrestricted-interface-id*
                              (list arg-semantic) (list existing)))
                           seen)
               (push arg-semantic seen)
               (incf counter)
               (let ((binder
                       (make-core-binder
                        :name (format nil "$pUnrestricted~D" counter)
                        :type (make-core-record-type :fields nil
                                                     :span (surface-span constraint-surface))
                        :multiplicity :default
                        :visibility :implicit
                        :relevance :erased
                        :role :proof
                        :role-data (list :interface-id
                                         *unrestricted-interface-id*
                                         :arg-cores (list arg-core))
                        :span (surface-span constraint-surface))))
                 (push binder binders)
                 (setf cur
                       (kernel-context-extend
                        cur
                        (core-binder-name binder)
                        (evaluate-context-value state cur
                                                (core-binder-type binder))
                        :multiplicity :default
                        :visibility :implicit
                        :relevance :erased
                        :dictionary-interface-id
                        *unrestricted-interface-id*
                        :dictionary-arguments (list arg-semantic)
                        :span (surface-span constraint-surface)))))))
          (t
           (let ((interface (lookup-interface-by-name state interface-name)))
             (unless interface
               (elaborate-fail
                :unknown-interface
                (format nil "unknown interface ~S" interface-name)
                constraint-surface))
             (multiple-value-bind (arg-cores arg-values)
                 (elaborate-interface-argument-list
                  state cur interface arg-surfaces constraint-surface)
               (unless (some (lambda (existing)
                               (and (equal (first existing)
                                           (interface-info-id interface))
                                    (constraints-equivalent-p
                                     (interface-info-id interface)
                                     (second existing) arg-values)))
                             seen)
                 (push (list (interface-info-id interface)
                             arg-values)
                       seen)
                 (incf counter)
                 (let* ((constraint-core
                          (make-core-app-group
                           :function
                           (make-core-global
                            :id (interface-info-id interface)
                            :span (surface-span constraint-surface))
                           :arguments arg-cores
                           :span (surface-span constraint-surface)))
                        (constraint-type
                          (kernel-evaluate-type global-env cur
                                                constraint-core))
                        (binder
                          (make-core-binder
                           :name (format nil "$d~A~D"
                                         (interface-info-name interface)
                                         counter)
                           :type constraint-core
                           :multiplicity :default
                           :visibility :implicit
                           :relevance :runtime
                           :role :dictionary
                           :role-data (list
                                       :interface-id
                                       (interface-info-id interface)
                                       :arg-cores arg-cores)
                           :span (surface-span constraint-surface))))
                   (push binder binders)
                   (setf cur
                         (kernel-context-extend
                          cur
                          (core-binder-name binder)
                          constraint-type
                          :multiplicity :default
                          :visibility :implicit
                          :relevance :runtime
                          :dictionary-interface-id
                          (interface-info-id interface)
                          :dictionary-arguments arg-values
                          :span (surface-span constraint-surface)))))))))))
    (values (nreverse binders) cur)))

;;; Interfaces

(defun surface-interface-method-signatures (surface-interface)
  (let ((body (surface-interface-body surface-interface)))
    (cond
      ((surface-combination-type-p body)
       (surface-combination-type-keys body))
      ((and (surface-combination-p body)
            (null (surface-combination-keys body)))
       nil)
      (t
       (elaborate-fail :invalid-interface
                       "interface body must be a combination type of methods"
                       body)))))

(defun interface-method-display-signature (param-binders type-core span)
  (make-core-pi-group
   :binders
   (mapcar (lambda (binder)
             (let ((copy (copy-core-binder binder)))
               (setf (core-binder-visibility copy) :implicit)
               copy))
           param-binders)
   :result type-core
   :total-p nil
   :span span))

(defun elaborate-interface-definition (state item name surface-interface span)
  (let* ((id (format nil "~A:~A"
                     (elaboration-state-module-name state)
                     name))
         (global-env (elaboration-state-global-env state))
         (cur (empty-kernel-context))
         (param-binders nil)
         (seen-params nil))
    (dolist (parameter (surface-interface-parameters surface-interface))
      (let ((pname (surface-parameter-name parameter))
            (annotation (surface-parameter-annotation parameter)))
        (unless pname
          (elaborate-fail :missing-parameter-name
                          "interface parameter requires a name"
                          parameter))
        (when (member pname seen-params :test #'string=)
          (elaborate-fail :duplicate-binding
                          (format nil "duplicate interface parameter ~S" pname)
                          parameter))
        (push pname seen-params)
        (when (member pname '("Int" "Float" "String" "Bool" "Unit" "Type"
                              "TypeUniverse")
                      :test #'string=)
          (elaborate-fail :duplicate-binding
                          (format nil "interface parameter ~S conflicts with a built-in name"
                                  pname)
                          parameter))
        (multiple-value-bind (type-core type-semantic multiplicity erased)
            (elaborate-binder-annotation state cur annotation parameter)
          (let* ((relevance (if erased :erased :runtime))
                 (binder
                   (make-core-binder
                    :name pname
                    :type type-core
                    :multiplicity (stored-multiplicity multiplicity)
                    :visibility :explicit
                    :relevance relevance
                    :span (surface-parameter-span parameter))))
            (record-parameter-occurrence
             state pname
             (prefix-span (surface-parameter-span parameter)
                          (length pname))
             type-semantic
             (surface-parameter-span parameter)
             :multiplicity (stored-multiplicity multiplicity)
             :context cur)
            (push binder param-binders)
            (setf cur
                  (kernel-context-extend
                   cur pname type-semantic
                   :multiplicity (stored-multiplicity multiplicity)
                   :visibility :explicit
                   :relevance relevance
                   :span (surface-parameter-span parameter)))))))
    (let ((param-binders (nreverse param-binders))
          (superconstraints nil)
          (super-fields nil)
          (seen-supers nil)
          (super-counter 0))
      (dolist (constraint-surface
               (surface-interface-constraints surface-interface))
        (multiple-value-bind (interface-name arg-surfaces parsed)
            (parse-interface-application-surface constraint-surface)
          (unless parsed
            (elaborate-fail :invalid-constraint
                            "interface constraint must be an interface application"
                            constraint-surface))
          (let ((super (lookup-interface-by-name state interface-name)))
            (unless super
              (elaborate-fail
               :unknown-interface
               (format nil "unknown interface ~S" interface-name)
               constraint-surface))
            (multiple-value-bind (arg-cores arg-values)
                (elaborate-interface-argument-list
                 state cur super arg-surfaces constraint-surface)
              (unless (some (lambda (existing)
                              (and (equal (first existing)
                                          (interface-info-id super))
                                   (constraints-equivalent-p
                                    (interface-info-id super)
                                    (second existing) arg-values)))
                            seen-supers)
                (push (list (interface-info-id super) arg-values)
                      seen-supers)
                (incf super-counter)
                (let* ((field-name
                         (format nil "$d~D:~A" super-counter
                                 (interface-info-name super)))
                       (constraint-core
                         (make-core-app-group
                          :function
                          (make-core-global
                           :id (interface-info-id super)
                           :span (surface-span constraint-surface))
                          :arguments arg-cores
                          :span (surface-span constraint-surface))))
                  (push (make-interface-constraint-spec
                         :interface-id (interface-info-id super)
                         :interface-name (interface-info-name super)
                         :field-name field-name
                         :arg-cores arg-cores
                         :span (surface-span constraint-surface))
                        superconstraints)
                  (push (make-core-field
                         :name field-name
                         :type constraint-core
                         :multiplicity :default
                         :relevance :runtime
                         :span (surface-span constraint-surface))
                        super-fields)))))))
      (setf superconstraints (nreverse superconstraints)
            super-fields (nreverse super-fields))
      (let ((methods nil)
            (method-signatures nil)
            (method-fields nil)
            (seen-methods nil))
        (dolist (signature (surface-interface-method-signatures surface-interface))
          (let ((method-name (surface-signature-name signature))
                (annotation (surface-signature-annotation signature)))
            (when (member method-name seen-methods :test #'string=)
              (elaborate-fail :duplicate-method
                              (format nil "duplicate interface method ~S" method-name)
                              signature))
            (push method-name seen-methods)
            (unless annotation
              (elaborate-fail :missing-annotation
                              "interface method requires a type annotation"
                              signature))
            (multiple-value-bind (type-core type-semantic)
                (elaborate-surface-type state cur annotation)
              (declare (ignore type-semantic))
              (push (make-interface-method
                     :name method-name
                     :type-core type-core
                     :span (surface-span signature))
                    methods)
              (push signature method-signatures)
              (push (make-core-field
                     :name method-name
                     :type type-core
                     :multiplicity :default
                     :relevance :runtime
                     :span (surface-span signature))
                    method-fields))))
        (setf methods (nreverse methods)
              method-signatures (nreverse method-signatures)
              method-fields (nreverse method-fields))
        (let* ((fields
                 (loop for field in (append super-fields method-fields)
                       for index from 0
                       collect (let ((copy (copy-core-field field)))
                                 (setf (core-field-type copy)
                                       (core-shift (core-field-type copy)
                                                   index 0))
                                 copy)))
               (record-core
                 (make-core-record-type
                  :fields fields
                  :span span))
               (signature-core
                 (make-core-pi-group
                  :binders param-binders
                  :result (make-core-universe
                           :level (make-core-app-group
                                   :function (make-core-global :id "std:S")
                                   :arguments (list (make-core-global :id "std:Z"))
                                   :span span)
                           :span span)
                  :total-p nil
                  :span span))
               (body-core
                 (make-core-lam-group
                  :binders param-binders
                  :body record-core
                  :span span))
               (definition
                 (make-core-definition
                  :id id
                  :kind :function
                  :signature signature-core
                  :body body-core
                  :total-p t
                  :pure-p t
                  :span span)))
          (let ((checked (finalize-core-definition state definition global-env)))
            (setf (elaboration-state-global-env state)
                  (register-core-definition global-env checked)
                  (elaboration-state-names state)
                  (cons (cons name id) (elaboration-state-names state))
                  (elaboration-state-definitions state)
                  (cons checked (elaboration-state-definitions state)))
            (let* ((checked-signature (core-definition-signature checked))
                   (checked-param-binders
                     (core-pi-group-binders checked-signature))
                   (param-count (length checked-param-binders))
                   (zonked-params
                     (mapcar (lambda (binder)
                               (make-interface-param
                                :name (core-binder-name binder)
                                :type-core (core-binder-type binder)
                                :binder binder))
                             checked-param-binders))
                   (zonked-supers
                     (mapcar
                      (lambda (spec)
                        (let ((copy (copy-interface-constraint-spec spec)))
                          (setf (interface-constraint-spec-arg-cores copy)
                                (mapcar (lambda (arg-core)
                                          (zonk-core-term arg-core state param-count))
                                        (interface-constraint-spec-arg-cores spec)))
                          copy))
                      superconstraints))
                   (zonked-methods
                     (mapcar
                      (lambda (method)
                        (let ((copy (copy-interface-method method)))
                          (setf (interface-method-type-core copy)
                                (zonk-core-term
                                 (interface-method-type-core method)
                                 state param-count))
                          copy))
                      methods)))
              (mapc
               (lambda (method signature)
                 (record-semantic-definition
                  state
                  :name (interface-method-name method)
                  :id nil
                  :kind :method
                  :signature
                  (interface-method-display-signature
                   checked-param-binders
                   (interface-method-type-core method)
                   (surface-span signature))
                  :span (prefix-span (surface-span signature)
                                     (length (interface-method-name method)))
                  :path *diagnostic-path*
                  :documentation
                  (surface-signature-documentation signature)))
               zonked-methods method-signatures)
              (let ((info
                      (make-interface-info
                       :id id
                       :name name
                       :parameters zonked-params
                       :superconstraints zonked-supers
                       :methods zonked-methods
                       :signature-core checked-signature
                       :span span)))
                (setf (elaboration-state-interfaces state)
                      (append (elaboration-state-interfaces state)
                              (list info)))
                checked))))))))

(defun interface-info-field-names (interface)
  (append (mapcar #'interface-constraint-spec-field-name
                  (interface-info-superconstraints interface))
          (mapcar #'interface-method-name
                  (interface-info-methods interface))))

(defun find-interface-method (state name)
  (let ((matches nil))
    (dolist (interface (elaboration-state-interfaces state))
      (dolist (method (interface-info-methods interface))
        (when (string= (interface-method-name method) name)
          (push (cons interface method) matches))))
    (setf matches (nreverse matches))
    (cond
      ((null matches)
       (values nil nil nil))
      ((= 1 (length matches))
       (values (first matches) t nil))
      (t
       (elaborate-fail
        :ambiguous-method
        (format nil "method ~S is provided by multiple interfaces; use a qualified name"
                name)
        nil
        :details (list :method name
                       :interfaces
                       (mapcar (lambda (entry)
                                 (interface-info-name (car entry)))
                               matches)))))))

(defun build-interface-method-reference
    (state context interface method span)
  (let* ((param-count (length (interface-info-parameters interface)))
         (param-binders
           (mapcar (lambda (param-binder)
                     (let ((copy (copy-core-binder param-binder)))
                       (setf (core-binder-visibility copy) :implicit)
                       copy))
                   (mapcar #'interface-param-binder
                           (interface-info-parameters interface))))
         (arg-var-cores
           (loop for index from 0 below param-count
                 collect (make-core-var
                          :index (- param-count 1 index)
                          :span span)))
         (dict-type-core
           (make-core-app-group
            :function (make-core-global
                       :id (interface-info-id interface)
                       :span span)
            :arguments arg-var-cores
            :span span))
         (dict-binder
           (make-core-binder
            :name (format nil "$d~A" (interface-info-name interface))
            :type dict-type-core
            :multiplicity :default
            :visibility :implicit
            :relevance :runtime
            :role :dictionary
            :role-data (list :interface-id (interface-info-id interface)
                             :arg-cores arg-var-cores)
            :span span))
         (binders (append param-binders (list dict-binder)))
         (result-core (core-shift (interface-method-type-core method) 1 0))
         (pi-core
           (make-core-pi-group
            :binders binders
            :result result-core
            :total-p nil
            :span span))
         (lambda-core
           (make-core-lam-group
            :binders binders
            :body (make-core-projection
                   :object (make-core-var :index 0 :span span)
                   :key (interface-method-name method)
                   :span span)
            :span span))
         (type-semantic
           (eval-core pi-core
                      (kernel-env-for-depth (kernel-context-depth context))
                      (elaboration-state-global-env state))))
    (values lambda-core type-semantic)))

(defun elaborate-method-reference
    (state context name &optional interface-name)
  (if interface-name
      (let* ((interface (lookup-interface-by-name state interface-name))
             (method (when interface
                       (find name (interface-info-methods interface)
                             :key #'interface-method-name
                             :test #'string=))))
        (if method
            (multiple-value-bind (core type)
                (build-interface-method-reference
                 state context interface method (or (interface-method-span method) nil))
              (values core type t))
            (values nil nil nil)))
      (multiple-value-bind (entry found ambiguous)
          (find-interface-method state name)
        (declare (ignore ambiguous))
        (if found
            (multiple-value-bind (core type)
                (build-interface-method-reference
                 state context (car entry) (cdr entry)
                 (or (interface-method-span (cdr entry)) nil))
              (values core type t))
            (values nil nil nil)))))

(defun dictionary-solution-instance-id (meta-value)
  (when (sem-meta-p meta-value)
    (let ((cell (sem-meta-cell meta-value)))
      (when (meta-cell-solved-p cell)
        (let ((core (meta-cell-solution-core cell)))
          (cond
            ((core-global-p core) (core-global-id core))
            ((and (core-app-group-p core)
                  (core-global-p (core-app-group-function core)))
             (core-global-id (core-app-group-function core)))
            (t nil)))))))

(defun resolved-instance-method-location (state dictionary-metas method-name)
  (dolist (entry dictionary-metas)
    (let* ((binder (car entry))
           (meta-value (cdr entry))
           (role-data (core-binder-role-data binder))
           (interface-id (getf role-data :interface-id))
           (instance-id (dictionary-solution-instance-id meta-value))
           (instance
             (and instance-id
                  (find instance-id
                        (elaboration-state-instances state)
                        :key #'instance-info-id
                        :test #'string=))))
      (when (and instance
                 (or (null interface-id)
                     (string= interface-id
                              (instance-info-interface-id instance))))
        (let ((span (cdr (assoc method-name
                                (instance-info-method-spans instance)
                                :test #'string=))))
          (when span
            (return-from resolved-instance-method-location
              (values (instance-info-path instance) span)))))))
  (values nil nil))

;;; Instance registration

(defun surface-referenced-variable-names (surface)
  (cond
    ((null surface) nil)
    ((surface-variable-p surface)
     (list (surface-variable-name surface)))
    ((surface-application-p surface)
     (append (surface-referenced-variable-names
              (surface-application-function surface))
             (mapcan #'surface-referenced-variable-names
                     (surface-application-arguments surface))))
    ((surface-implicit-application-p surface)
     (append (surface-referenced-variable-names
              (surface-implicit-application-function surface))
             (mapcan #'surface-referenced-variable-names
                     (surface-implicit-application-arguments surface))))
    ((surface-projection-p surface)
     (surface-referenced-variable-names (surface-projection-object surface)))
    ((surface-prefix-p surface)
     (surface-referenced-variable-names (surface-prefix-operand surface)))
    ((surface-infix-p surface)
     (append (surface-referenced-variable-names (surface-infix-left surface))
             (surface-referenced-variable-names (surface-infix-right surface))))
    ((surface-as-p surface)
     (append (surface-referenced-variable-names (surface-as-expression surface))
             (surface-referenced-variable-names (surface-as-type surface))))
    ((surface-lambda-p surface)
     (let* ((parameters (surface-lambda-parameters surface))
            (implicit-parameters
              (surface-lambda-implicit-parameters surface))
            (bound
              (append
               (mapcan (lambda (parameter)
                         (surface-pattern-bound-names
                          (surface-pattern-parameter-pattern parameter)))
                       implicit-parameters)
               (mapcan (lambda (parameter)
                         (surface-pattern-bound-names
                          (surface-pattern-parameter-pattern parameter)))
                       parameters)))
            (referenced
              (append
               (mapcan (lambda (parameter)
                         (surface-referenced-variable-names
                          (surface-pattern-parameter-annotation parameter)))
                       implicit-parameters)
               (mapcan #'surface-referenced-variable-names
                       (surface-lambda-implicit-constraints surface))
               (mapcan (lambda (parameter)
                         (surface-referenced-variable-names
                          (surface-pattern-parameter-annotation parameter)))
                       parameters)
               (surface-referenced-variable-names
                (surface-lambda-result-annotation surface))
               (surface-referenced-variable-names
                (surface-lambda-body surface)))))
       (remove-if (lambda (name)
                    (member name bound :test #'string=))
                  referenced)))
    ((surface-function-type-p surface)
     (append
      (loop for parameter in (surface-function-type-implicit-parameters surface)
            append (surface-referenced-variable-names
                    (surface-pattern-parameter-annotation parameter)))
      (loop for constraint in (surface-function-type-implicit-constraints surface)
            append (surface-referenced-variable-names constraint))
      (loop for parameter in (surface-function-type-parameters surface)
            append (surface-referenced-variable-names
                    (surface-parameter-annotation parameter)))
      (surface-referenced-variable-names (surface-function-type-result surface))))
    ((surface-combination-type-p surface)
     (mapcan (lambda (key)
               (surface-referenced-variable-names
                (surface-signature-annotation key)))
             (surface-combination-type-keys surface)))
    ((surface-combination-p surface)
     (mapcan (lambda (key)
               (cond
                 ((surface-signature-p key)
                  (surface-referenced-variable-names
                   (surface-signature-annotation key)))
                 ((surface-binding-p key)
                  (append
                   (surface-referenced-variable-names
                    (surface-binding-value key))
                   (surface-referenced-variable-names
                    (surface-binding-annotation key))))
                 (t (surface-referenced-variable-names key))))
             (surface-combination-keys surface)))
    ((surface-total-p surface)
     (surface-referenced-variable-names (surface-total-type surface)))
    ((surface-multiplicity-p surface)
     (surface-referenced-variable-names (surface-multiplicity-type surface)))
    ((surface-newtype-p surface)
     (surface-referenced-variable-names (surface-newtype-type surface)))
    ((surface-choice-p surface)
     (mapcan (lambda (ctor)
               (append
                (mapcan #'surface-referenced-variable-names
                        (surface-constructor-payload-types ctor))
                (mapcan #'surface-referenced-variable-names
                        (surface-constructor-proof-types ctor))))
             (surface-choice-constructors surface)))
    ((surface-sequence-p surface)
     (mapcan #'surface-referenced-variable-names
             (surface-sequence-elements surface)))
    ((surface-record-update-p surface)
     (append
      (surface-referenced-variable-names (surface-record-update-base surface))
      (mapcan (lambda (key)
                (if (surface-binding-p key)
                    (append
                     (surface-referenced-variable-names (surface-binding-value key))
                     (surface-referenced-variable-names (surface-binding-annotation key)))
                    (surface-referenced-variable-names key)))
              (surface-record-update-updates surface))))
    ((surface-if-p surface)
     (append
      (surface-referenced-variable-names (surface-if-condition surface))
      (surface-referenced-variable-names (surface-if-then-branch surface))
      (surface-referenced-variable-names (surface-if-else-branch surface))))
    ((surface-let-p surface)
     (let* ((bound (surface-pattern-bound-names (surface-let-pattern surface)))
            (body-refs
              (remove-if (lambda (n) (member n bound :test #'string=))
                         (surface-referenced-variable-names
                          (surface-let-body surface)))))
       (append
        (surface-referenced-variable-names (surface-let-value surface))
        (surface-referenced-variable-names (surface-let-else-branch surface))
        body-refs)))
    ((surface-where-p surface)
     (append
      (surface-referenced-variable-names (surface-where-target surface))
      (surface-referenced-variable-names (surface-where-body surface))))
    ((surface-match-p surface)
     (append
      (mapcan #'surface-referenced-variable-names
              (surface-match-scrutinees surface))
      (mapcan #'surface-referenced-variable-names
              (surface-match-branches surface))))
    ((surface-branches-p surface)
     (mapcan #'surface-referenced-variable-names
             (surface-branches-branches surface)))
    ((surface-section-p surface)
     (surface-referenced-variable-names (surface-section-body surface)))
    ((surface-do-p surface)
     (surface-referenced-variable-names (surface-do-body surface)))
    ((surface-rewrite-block-p surface)
     (mapcan #'surface-referenced-variable-names
             (surface-rewrite-block-items surface)))
    ((surface-interface-p surface)
     (append
      (mapcan (lambda (p)
                (surface-referenced-variable-names
                 (surface-pattern-parameter-annotation p)))
              (surface-interface-parameters surface))
      (mapcan #'surface-referenced-variable-names
              (surface-interface-constraints surface))
      (surface-referenced-variable-names (surface-interface-body surface))))
    ((surface-impl-p surface)
     (append
      (mapcan (lambda (p)
                (surface-referenced-variable-names
                 (surface-pattern-parameter-annotation p)))
              (surface-impl-implicit-parameters surface))
      (mapcan #'surface-referenced-variable-names
              (surface-impl-implicit-constraints surface))
      (surface-referenced-variable-names (surface-impl-body surface))))
    ((surface-mutual-p surface)
     (mapcan (lambda (it)
               (cond
                 ((surface-signature-p it)
                  (surface-referenced-variable-names (surface-signature-annotation it)))
                 ((surface-binding-p it)
                  (append
                   (surface-referenced-variable-names (surface-binding-annotation it))
                   (surface-referenced-variable-names (surface-binding-value it))))
                 ((surface-instance-binding-p it)
                  (append
                   (surface-referenced-variable-names (surface-instance-binding-head it))
                   (surface-referenced-variable-names (surface-instance-binding-implementation it))))
                 (t nil)))
             (surface-mutual-items surface)))
    (t nil)))

(defun pattern-parameter-name (parameter)
  (let ((pattern (surface-pattern-parameter-pattern parameter)))
    (when (surface-variable-pattern-p pattern)
      (surface-variable-pattern-name pattern))))

(defun record-pattern-bindings (node)
  (let ((bindings (record-value-bindings node))
        (result nil))
    (dolist (binding bindings)
      (setf result (cons (cons (surface-binding-name binding) binding)
                         result)))
    (nreverse result)))

(defun instance-method-spans (implementation)
  (let ((body (surface-impl-body implementation)))
    (when (and body (surface-combination-p body))
      (loop for entry in (record-pattern-bindings body)
            for name = (car entry)
            for binding = (cdr entry)
            collect (cons name
                          (prefix-span (surface-span binding)
                                       (length name)))))))

(defun elaborate-instance-head-core
    (state implicit-context interface head-surface type-param-count implicit-binders)
  (multiple-value-bind (head-core head-type)
      (elaborate-infer state implicit-context head-surface)
    (declare (ignore head-type))
    (unless (and (core-app-group-p head-core)
                 (core-global-p (core-app-group-function head-core))
                 (string= (interface-info-id interface)
                          (core-global-id (core-app-group-function head-core)))
                 (= type-param-count
                    (count-if (lambda (binder)
                                (null (core-binder-role binder)))
                              implicit-binders)))
      (elaborate-fail
       :invalid-instance-head
       "instance head must be the specified interface application"
       head-surface))
    (let ((expected-record-type
            (kernel-evaluate-type
             (elaboration-state-global-env state)
             implicit-context head-core)))
      (unless (sem-record-type-p expected-record-type)
        (elaborate-fail
         :invalid-instance-head
         "instance head must evaluate to an interface combination type"
         head-surface
         :actual expected-record-type))
      (values head-core expected-record-type
              (core-app-group-arguments head-core)))))

(defun instance-binder-subgoals
    (state implicit-binders global-env)
  (let ((subgoals nil)
        (prefix-depth 0))
    (dolist (binder implicit-binders)
      (when (member (core-binder-role binder) '(:dictionary :proof))
        (let* ((role-data (core-binder-role-data binder))
               (interface-id (getf role-data :interface-id))
               (arg-cores (getf role-data :arg-cores))
               (prefix-env (kernel-env-for-depth prefix-depth))
               (arg-values
                 (mapcar (lambda (arg-core)
                           (eval-core (zonk-core-term-maybe arg-core state
                                                          prefix-depth)
                                      prefix-env global-env))
                         arg-cores)))
          (push (list interface-id arg-values) subgoals)))
      (incf prefix-depth))
    (nreverse subgoals)))

(defun instance-record-value
    (state interface implicit-context expected-record-type head-arg-cores
     implementation span)
  (let* ((context-depth (kernel-context-depth implicit-context))
         (global-env (elaboration-state-global-env state))
         (expected-fields
           (core-record-type-fields
            (sem-record-type-term expected-record-type)))
         (method-bindings (record-pattern-bindings
                           (surface-impl-body implementation)))
         (method-names (mapcar #'car method-bindings))
         (declared-method-names
           (mapcar #'interface-method-name
                   (interface-info-methods interface)))
         (missing-methods
           (remove-if
            (lambda (name)
              (member name method-names :test #'string=))
            declared-method-names)))
    (when missing-methods
      (elaborate-fail
       :missing-method
       (format nil "instance does not implement method ~S"
               (first missing-methods))
       implementation
       :details (list :interface (interface-info-name interface)
                      :methods missing-methods)))
    (dolist (name method-names)
      (unless (member name declared-method-names :test #'string=)
        (elaborate-fail
         :unknown-method
         (format nil "interface has no method ~S" name)
         implementation)))
    (let ((entries nil)
          (prior-values nil)
          (field-index 0)
          (head-values
            (mapcar (lambda (core)
                      (eval-core core
                                 (kernel-env-for-depth context-depth)
                                 global-env))
                    head-arg-cores)))
      (dolist (field expected-fields)
        (let* ((field-name (core-field-name field))
               (field-type
                 (instantiate-record-field-type
                  expected-record-type field-index prior-values))
               (super-spec
                 (find field-name
                       (interface-info-superconstraints interface)
                       :key #'interface-constraint-spec-field-name
                       :test #'equal))
               (core-value
                 (if super-spec
                     (let ((super-args
                             (mapcar
                              (lambda (arg-core)
                                (eval-core arg-core
                                           (reverse head-values)
                                           global-env))
                              (interface-constraint-spec-arg-cores
                               super-spec))))
                       (multiple-value-bind (dict-core status)
                           (resolve-constraint-goal
                            state
                            (interface-constraint-spec-interface-id
                             super-spec)
                            super-args
                            implicit-context
                            context-depth)
                         (unless (null status)
                           (elaborate-fail
                            (constraint-status-code status)
                            (format nil
                                    "cannot resolve superconstraint ~A for instance"
                                    (interface-constraint-spec-interface-name
                                     super-spec))
                            implementation
                            :details (list :status status)))
                         dict-core))
                     (let ((binding
                             (cdr (assoc field-name method-bindings
                                         :test #'string=))))
                       (unless binding
                         (elaborate-fail
                          :missing-method
                          (format nil "missing method ~S" field-name)
                          implementation))
                       (elaborate-check
                        state implicit-context
                        (surface-binding-value binding)
                        field-type)))))
          (let ((value
                  (safe-elaborate-evaluate-core
                   state core-value implicit-context global-env)))
            (push (make-core-record-entry
                   :name field-name
                   :value core-value
                   :span span)
                  entries)
            (setf prior-values
                  (append prior-values (list value)))))
        (incf field-index))
      (make-core-record-value :entries (nreverse entries) :span span))))

(defun elaborate-instance-binding-header (state item)
  (let* ((head-surface (surface-instance-binding-head item))
         (implementation (surface-instance-binding-implementation item))
         (span (surface-span item))
         (global-env (elaboration-state-global-env state)))
    (multiple-value-bind (interface-name arg-surfaces parsed)
        (parse-interface-application-surface head-surface)
      (unless (and parsed arg-surfaces)
        (elaborate-fail
         :invalid-instance-head
         "instance head must be an interface applied to type arguments"
         head-surface))
      (when (string= interface-name *unrestricted-interface-name*)
        (elaborate-fail
         :sealed-constraint
         "Unrestricted is a sealed constraint and cannot be implemented"
         head-surface))
      (let ((interface (lookup-interface-by-name state interface-name)))
        (unless interface
          (elaborate-fail
           :unknown-interface
           (format nil "unknown interface ~S" interface-name)
           head-surface))
        (unless (= (length (interface-info-parameters interface))
                   (length arg-surfaces))
          (elaborate-fail
           :invalid-instance-head
           (format nil "interface ~A expects ~D argument~:P, got ~D"
                   interface-name
                   (length (interface-info-parameters interface))
                   (length arg-surfaces))
           head-surface))
        (multiple-value-bind (implicit-binders implicit-context)
            (elaborate-surface-implicit-binders
             state (empty-kernel-context)
             (surface-impl-implicit-parameters implementation)
             (surface-impl-implicit-constraints implementation)
             item)
          (let* ((type-param-decls
                   (surface-impl-implicit-parameters implementation))
                 (type-param-names
                   (mapcar #'pattern-parameter-name type-param-decls))
                 (type-param-count (length type-param-decls))
                 (context-depth (kernel-context-depth implicit-context))
                 (head-referenced
                   (loop for arg in arg-surfaces
                         append (surface-referenced-variable-names arg))))
            (dolist (name type-param-names)
              (unless (member name head-referenced :test #'string=)
                (elaborate-fail
                 :invalid-instance-head
                 (format nil "instance parameter ~S does not appear in the head"
                         name)
                 item)))
            (dolist (name head-referenced)
              (unless (or (member name type-param-names :test #'string=)
                          (lookup-surface-global
                           (elaboration-state-names state) name)
                          (assoc name *builtin-type-names* :test #'string=)
                          (string= name "Type"))
                (elaborate-fail
                 :invalid-instance-head
                 (format nil "head variable ~S is not bound by impl parameters"
                         name)
                 item)))
            (multiple-value-bind (head-core expected-record-type head-arg-cores)
                (elaborate-instance-head-core
                 state implicit-context interface head-surface
                 type-param-count implicit-binders)
              (declare (ignore head-core))
              (let* ((pattern-env (kernel-env-for-depth context-depth))
                     (head-arg-patterns
                       (mapcar (lambda (core)
                                 (eval-core
                                  (zonk-core-term-maybe core state context-depth)
                                  pattern-env global-env))
                               head-arg-cores))
                     (var-level-map
                       (loop for index from 0 below type-param-count
                             collect (cons index index)))
                     (subgoals
                       (instance-binder-subgoals
                        state implicit-binders global-env))
                     (id (format nil "~A:$instance~D"
                                 (elaboration-state-module-name state)
                                 (incf (elaboration-state-instance-counter
                                        state))))
                     (instance
                       (make-instance-info
                        :id id
                        :interface-id (interface-info-id interface)
                        :interface-name (interface-info-name interface)
                        :head-args head-arg-patterns
                        :var-level-map var-level-map
                        :type-param-count type-param-count
                        :subgoals subgoals
                        :binder-count (length implicit-binders)
                        :span span
                        :path *diagnostic-path*
                        :method-spans
                        (instance-method-spans implementation))))
                (unless (instance-head-local-p
                         (elaboration-state-module-name state)
                         (interface-info-id interface)
                         head-arg-cores
                         head-arg-patterns)
                  (elaborate-fail
                   :orphan-instance
                   (format nil
                           "orphan impl for ~A: neither the interface nor any head type constructor is defined in the current package"
                           (interface-info-name interface))
                   item
                   :details (list :interface interface-name)))
                (dolist (existing (elaboration-state-instances state))
                  (when (and (string= (instance-info-interface-id existing)
                                      (instance-info-interface-id instance))
                             (instance-heads-overlap-p instance existing))
                    (elaborate-fail
                     :overlapping-instance
                     (format nil
                             "instance for ~A overlaps an existing instance"
                             (interface-info-name interface))
                     item
                     :details (list :interface interface-name))))
                (let* ((record-type-core
                         (readback-value expected-record-type context-depth))
                       (signature-core
                         (if (null implicit-binders)
                             record-type-core
                             (make-core-pi-group
                              :binders implicit-binders
                              :result record-type-core
                              :total-p nil
                              :span span)))
                       (kind (if (null implicit-binders) :alias :function)))
                  (list :id id
                        :signature-core signature-core
                        :kind kind
                        :instance-info instance
                        :interface interface
                        :implicit-binders implicit-binders
                        :implicit-context implicit-context
                        :context-depth context-depth
                        :expected-record-type expected-record-type
                        :head-arg-cores head-arg-cores
                        :implementation implementation
                        :span span))))))))))

(defun elaborate-instance-binding-body (state header)
  (let* ((id (getf header :id))
         (kind (getf header :kind))
         (signature-core (getf header :signature-core))
         (interface (getf header :interface))
         (implicit-binders (getf header :implicit-binders))
         (implicit-context (getf header :implicit-context))
         (expected-record-type (getf header :expected-record-type))
         (head-arg-cores (getf header :head-arg-cores))
         (implementation (getf header :implementation))
         (span (getf header :span))
         (record-value
           (instance-record-value
            state interface implicit-context
            expected-record-type head-arg-cores
            implementation span))
         (body-core
           (if (null implicit-binders)
               record-value
               (make-core-lam-group
                :binders implicit-binders
                :body record-value
                :span span))))
    (make-core-definition
     :id id
     :kind kind
     :signature signature-core
     :body body-core
     :total-p t
     :pure-p t
     :coverage-complete-p
     (elaboration-state-definition-coverage-complete-p state)
     :span span)))

(defun finalize-instance-info-for-env (state header env)
  (let* ((instance (getf header :instance-info))
         (id (getf header :id))
         (context-depth (getf header :context-depth))
         (head-arg-cores (getf header :head-arg-cores))
         (implicit-binders (getf header :implicit-binders))
         (info (copy-instance-info instance)))
    (setf (instance-info-id info) id
          (instance-info-head-args info)
          (mapcar
           (lambda (core)
             (eval-core
              (zonk-core-term-maybe core state context-depth)
              (kernel-env-for-depth context-depth)
              env))
           head-arg-cores)
          (instance-info-subgoals info)
          (instance-binder-subgoals state implicit-binders env))
    info))

(defun elaborate-toplevel-instance-binding (state item)
  (let* ((global-env (elaboration-state-global-env state))
         (header (elaborate-instance-binding-header state item))
         (definition (elaborate-instance-binding-body state header))
         (checked (finalize-core-definition state definition global-env))
         (checked (funcall 'finalize-definition-totality
                           state checked global-env))
         (new-env (register-core-definition global-env checked))
         (info (finalize-instance-info-for-env state header global-env)))
    (setf (elaboration-state-global-env state) new-env
          (elaboration-state-definitions state)
          (cons checked (elaboration-state-definitions state))
          (elaboration-state-instances state)
          (append (elaboration-state-instances state) (list info)))
    checked))

(defun module-package-name (module-name)
  "Return the owning package name for MODULE-NAME, or NIL for the unnamed root project."
  (cond
    ((null module-name) nil)
    ((string= module-name "std") "std")
    (t (let ((colon (position #\: module-name)))
         (when colon
           (subseq module-name 0 colon))))))

(defun definition-package-name (id)
  "Return the owning package name for a global definition ID."
  (if (and (stringp id) (position #\: id :from-end t))
      (let* ((last-colon (position #\: id :from-end t))
             (module-name (subseq id 0 last-colon)))
        (module-package-name module-name))
      "std"))

(defun core-head-global-id (term)
  "Extract the head global definition ID of a type-level core term, or NIL."
  (cond
    ((core-global-p term) (core-global-id term))
    ((core-app-group-p term) (core-head-global-id (core-app-group-function term)))
    ((core-lam-group-p term) (core-head-global-id (core-lam-group-body term)))
    (t nil)))

(defun instance-arg-owner-id (arg-core arg-pattern)
  "Return the defining global ID for an instance head argument, or NIL."
  (let ((pattern (force-semantic-value arg-pattern)))
    (multiple-value-bind (source args source-p)
        (source-type-info pattern)
      (declare (ignore args))
      (cond
        (source-p source)
        ((and (sem-newtype-type-p pattern)
              (stringp (sem-newtype-type-nominal-id pattern)))
         (sem-newtype-type-nominal-id pattern))
        ((and (sem-choice-type-p pattern)
              (stringp (sem-choice-type-nominal-id pattern)))
         (sem-choice-type-nominal-id pattern))
        ((and (sem-neutral-p pattern)
              (eq (sem-neutral-head-kind (sem-neutral-head pattern)) :global))
         (sem-neutral-head-value (sem-neutral-head pattern)))
        ((or (sem-record-type-p pattern)
             (sem-lam-group-p pattern))
         (core-head-global-id arg-core))
        (t nil)))))

(defun instance-head-local-p (module-name interface-id head-arg-cores head-arg-patterns)
  "Return true when INTERFACE-ID or at least one head type constructor in
HEAD-ARG-CORES/HEAD-ARG-PATTERNS belongs to MODULE-NAME's package."
  (let ((current-pkg (module-package-name module-name)))
    (or (equal current-pkg (definition-package-name interface-id))
        (some (lambda (arg-core arg-pattern)
                (let ((owner-id (instance-arg-owner-id arg-core arg-pattern)))
                  (and owner-id
                       (equal current-pkg (definition-package-name owner-id)))))
              head-arg-cores
              head-arg-patterns))))

(defun module-prefix-p (id module-name)
  (and (stringp id)
       (let ((prefix (concatenate 'string module-name ":")))
         (and (>= (length id) (length prefix))
              (string= prefix id :end2 (length prefix))
              (let* ((rest (subseq id (length prefix)))
                     (next-colon (position #\: rest)))
                (or (null next-colon)
                    (and (> (length rest) (+ next-colon 5))
                         (string= ":ctor:" rest
                                  :start2 next-colon
                                  :end2 (+ next-colon 6)))))))))

(defun merge-module-ensures-contracts (state interface)
  (dolist (entry (module-interface-ensures-contracts interface))
    (unless (find (ensures-contract-companion-id entry)
                  (elaboration-state-ensures-contracts state)
                  :key #'ensures-contract-companion-id :test #'string=)
      (setf (elaboration-state-ensures-contracts state)
            (append (elaboration-state-ensures-contracts state)
                    (list entry)))))
  state)

(defun core-record-field-global-id (global-env body key)
  "extract the global ID for KEY from a (possibly let-wrapped) core-record-value"
  (let ((cur body)
        (let-values nil))
    (loop while (core-let-p cur)
          do (push (core-let-value cur) let-values)
             (setf cur (core-let-body cur)))
    (when (core-record-value-p cur)
      (let ((entry (find key (core-record-value-entries cur)
                         :key #'core-record-entry-name
                         :test #'string=)))
        (when entry
          (let* ((val (core-record-entry-value entry))
                 (resolved
                   (if (and (core-var-p val)
                            (< (core-var-index val) (length let-values)))
                       (nth (core-var-index val) let-values)
                       val)))
            (when (core-global-p resolved)
              (resolve-canonical-global-id
               global-env (core-global-id resolved)))))))))

(defun resolve-canonical-global-id (global-env id &optional (fuel 8))
  "follow pure alias/projection definitions to find the canonical target global ID"
  (let ((cur id))
    (dotimes (_ fuel cur)
      (let* ((def (and cur (lookup-core-definition global-env cur)))
             (body (and def (core-definition-body def))))
        (cond
          ((null body) (return cur))
          ((core-global-p body)
           (setf cur (core-global-id body)))
          ((core-projection-p body)
           (let* ((obj (core-projection-object body))
                  (key (core-projection-key body))
                  (obj-id (and (core-global-p obj)
                               (resolve-canonical-global-id
                                global-env (core-global-id obj) (1- fuel))))
                  (obj-def (and obj-id (lookup-core-definition global-env obj-id)))
                  (obj-body (and obj-def (core-definition-body obj-def)))
                  (field-id (and obj-body
                                 (core-record-field-global-id
                                  global-env obj-body key))))
             (if field-id
                 (setf cur field-id)
                 (return cur))))
          (t (return cur)))))))

(defun module-interface-ensures-contracts-for (state exported-ids)
  (let* ((global-env (elaboration-state-global-env state))
         (canonical-ids
           (remove-duplicates
            (append exported-ids
                    (mapcar (lambda (id)
                              (resolve-canonical-global-id global-env id))
                            exported-ids))
            :test #'string=)))
    (remove-if-not
     (lambda (contract)
       (member (ensures-contract-target-id contract)
               canonical-ids
               :test #'string=))
     (elaboration-state-ensures-contracts state))))

(defun merge-module-interface-into-state
    (state interface node &key names-p instances-p)
  (when names-p
    (merge-module-ensures-contracts state interface)
    (dolist (entry (module-interface-exports interface))
      (let* ((name (car entry))
             (id (cdr entry))
             (existing
               (lookup-surface-global (elaboration-state-names state) name)))
        (when id
          (when (and existing (not (string= existing id)))
            (elaborate-fail
             :import-conflict
             (format nil "imported name ~S conflicts with an existing definition"
                     name)
             node
             :details (list :name name :existing existing :imported id)))
          (unless existing
            (push (cons name id) (elaboration-state-names state))))))
    (dolist (entry (module-interface-interfaces interface))
      (unless (find (interface-info-id entry)
                    (elaboration-state-interfaces state)
                    :key #'interface-info-id :test #'string=)
        (push entry (elaboration-state-interfaces state))))
    (dolist (entry (module-interface-unique-constructors interface))
      (unless (find (unique-constructor-entry-name entry)
                    (elaboration-state-unique-constructors state)
                    :key #'unique-constructor-entry-name :test #'string=)
        (push entry (elaboration-state-unique-constructors state)))))
  (when instances-p
    (dolist (entry (module-interface-instances interface))
      (unless (find (instance-info-id entry)
                    (elaboration-state-instances state)
                    :key #'instance-info-id :test #'string=)
        (dolist (existing (elaboration-state-instances state))
          (when (and (string= (instance-info-interface-id existing)
                              (instance-info-interface-id entry))
                     (instance-heads-overlap-p entry existing))
            (elaborate-fail
             :overlapping-instance
             (format nil
                     "imported instance for ~A overlaps an existing instance"
                     (instance-info-interface-name entry))
             node
             :details (list :interface
                            (instance-info-interface-name entry)
                            :existing (instance-info-id existing)
                            :imported (instance-info-id entry)))))
        (setf (elaboration-state-instances state)
              (append (elaboration-state-instances state) (list entry)))))
    (let* ((path (module-interface-path interface))
           (existing (assoc path (elaboration-state-impl-imports state)
                            :test #'string=))
           (imported (copy-list (module-interface-instances interface))))
      (if existing
          (setf (cdr existing) imported)
          (setf (elaboration-state-impl-imports state)
                (cons (cons path imported)
                      (elaboration-state-impl-imports state))))))
  state)

(defun module-interface-interfaces-for (state module-name exported-ids)
  (remove-if-not
   (lambda (interface)
     (let ((id (interface-info-id interface)))
       (and (module-prefix-p id module-name)
            (member id exported-ids :test #'string=))))
   (elaboration-state-interfaces state)))

(defun elaborate-export-instance-pattern (state node)
  (let* ((head-surface (surface-export-instance-head node))
         (implicit-parameters
           (surface-export-instance-implicit-parameters node))
         (implicit-constraints
           (surface-export-instance-implicit-constraints node))
         (global-env (elaboration-state-global-env state)))
    (multiple-value-bind (interface-name arg-surfaces parsed)
        (parse-interface-application-surface head-surface)
      (unless (and parsed arg-surfaces)
        (elaborate-fail
         :invalid-instance-head
         "exported instance head must be an interface application"
         head-surface))
      (let ((interface (lookup-interface-by-name state interface-name)))
        (unless interface
          (elaborate-fail
           :unknown-interface
           (format nil "unknown interface ~S" interface-name)
           head-surface))
        (unless (= (length (interface-info-parameters interface))
                   (length arg-surfaces))
          (elaborate-fail
           :invalid-instance-head
           (format nil "interface ~A expects ~D argument~:P, got ~D"
                   interface-name
                   (length (interface-info-parameters interface))
                   (length arg-surfaces))
           head-surface))
        (multiple-value-bind (implicit-binders implicit-context)
            (elaborate-surface-implicit-binders
             state (empty-kernel-context)
             implicit-parameters implicit-constraints node)
          (let* ((type-param-names
                   (mapcar #'pattern-parameter-name implicit-parameters))
                 (type-param-count (length implicit-parameters))
                 (context-depth (kernel-context-depth implicit-context))
                 (head-referenced
                   (loop for arg in arg-surfaces
                         append (surface-referenced-variable-names arg))))
            (dolist (name type-param-names)
              (unless (member name head-referenced :test #'string=)
                (elaborate-fail
                 :invalid-instance-head
                 (format nil "instance parameter ~S does not appear in the head"
                         name)
                 node)))
            (dolist (name head-referenced)
              (unless (or (member name type-param-names :test #'string=)
                          (lookup-surface-global
                           (elaboration-state-names state) name)
                          (assoc name *builtin-type-names* :test #'string=)
                          (string= name "Type"))
                (elaborate-fail
                 :invalid-instance-head
                 (format nil "head variable ~S is not bound by impl parameters"
                         name)
                 node)))
            (multiple-value-bind
                (head-core expected-record-type head-arg-cores)
                (elaborate-instance-head-core
                 state implicit-context interface head-surface
                 type-param-count implicit-binders)
              (declare (ignore head-core expected-record-type))
              (let* ((pattern-env (kernel-env-for-depth context-depth))
                     (head-arg-patterns
                       (mapcar (lambda (core)
                                 (eval-core
                                  (zonk-core-term-maybe core state context-depth)
                                  pattern-env global-env))
                               head-arg-cores))
                     (var-level-map
                       (loop for index from 0 below type-param-count
                             collect (cons index index)))
                     (subgoals
                       (instance-binder-subgoals
                        state implicit-binders global-env)))
                (make-instance-info
                 :id nil
                 :interface-id (interface-info-id interface)
                 :interface-name (interface-info-name interface)
                 :head-args head-arg-patterns
                 :var-level-map var-level-map
                 :type-param-count type-param-count
                 :subgoals subgoals
                 :binder-count (length implicit-binders)
                 :span (surface-span node)
                 :path *diagnostic-path*)))))))))

(defun canonical-pattern-bindings (var-level-map base)
  (let ((table (make-hash-table :test #'eql)))
    (dolist (pair var-level-map table)
      (setf (gethash (cdr pair) table)
            (make-sem-neutral-var (+ base (cdr pair)))))))

(defun canonical-instance-pattern (value var-level-map)
  (substitute-semantic-pattern
   value var-level-map
   (canonical-pattern-bindings var-level-map 500000000)))

(defun canonical-instance-subgoal (subgoal var-level-map)
  (list (first subgoal)
        (mapcar (lambda (value)
                  (canonical-instance-pattern value var-level-map))
                (second subgoal))))

(defun canonical-semantic-equal-p (left right)
  (multiple-value-bind (ok reason)
      (convert-canonical left right)
    (declare (ignore reason))
    ok))

(defun canonical-subgoal-matches-p (left right
                                    left-map right-map)
  (and (string= (first left) (first right))
       (= (length (second left)) (length (second right)))
       (every (lambda (left-value right-value)
                (canonical-semantic-equal-p
                 (canonical-instance-pattern left-value left-map)
                 (canonical-instance-pattern right-value right-map)))
              (second left) (second right))))

(defun instance-subgoals-equivalent-p (left right)
  (let ((right-remaining (copy-list (instance-info-subgoals right)))
        (left-map (instance-info-var-level-map left))
        (right-map (instance-info-var-level-map right)))
    (dolist (left-subgoal (instance-info-subgoals left) t)
      (let ((match
              (find-if
               (lambda (right-subgoal)
                 (canonical-subgoal-matches-p
                  left-subgoal right-subgoal left-map right-map))
               right-remaining)))
        (unless match
          (return-from instance-subgoals-equivalent-p nil))
        (setf right-remaining (remove match right-remaining :test #'eq))))))

(defun instance-pattern-equivalent-p (left right)
  (and (string= (instance-info-interface-id left)
                (instance-info-interface-id right))
       (= (instance-info-type-param-count left)
          (instance-info-type-param-count right))
       (= (length (instance-info-head-args left))
          (length (instance-info-head-args right)))
       (every (lambda (left-pattern right-pattern)
                (canonical-semantic-equal-p
                 (canonical-instance-pattern
                  left-pattern (instance-info-var-level-map left))
                 (canonical-instance-pattern
                  right-pattern (instance-info-var-level-map right))))
              (instance-info-head-args left)
              (instance-info-head-args right))
       (instance-subgoals-equivalent-p left right)))

(defun module-exportable-instances (state module-name)
  (remove-if-not
   (lambda (instance)
     (or (module-prefix-p (instance-info-id instance) module-name)
         (some (lambda (entry)
                 (find (instance-info-id instance) (cdr entry)
                       :key #'instance-info-id :test #'string=))
               (elaboration-state-impl-imports state))))
   (elaboration-state-instances state)))

(defun collect-exported-instances (state module-name export-items)
  (let ((exported nil))
    (flet ((add-instance (instance)
             (unless (find (instance-info-id instance) exported
                           :key #'instance-info-id :test #'string=)
               (setf exported (append exported (list instance))))))
      (dolist (item export-items exported)
        (if (surface-export-impl-path item)
            (let* ((raw-path (surface-export-impl-path item))
                   (path (resolve-module-spec-id state raw-path))
                   (entry (assoc path (elaboration-state-impl-imports state)
                                 :test #'string=)))
              (unless entry
                (elaborate-fail
                 :impl-not-imported
                 (format nil
                         "export impl path ~S has not been imported with import impl"
                         raw-path)
                 item
                 :details (list :path raw-path)))
              (dolist (instance (cdr entry))
                (add-instance instance)))
            (dolist (export-node (surface-export-impl-items item))
              (let* ((query
                       (elaborate-export-instance-pattern state export-node))
                     (candidates
                       (remove-if-not
                        (lambda (existing)
                          (instance-pattern-equivalent-p query existing))
                        (module-exportable-instances state module-name)))
                     (match (first candidates)))
                (unless match
                  (elaborate-fail
                   :missing-exported-instance
                   (format nil
                           "no matching instance found for exported ~A"
                           (instance-info-interface-name query))
                   export-node
                   :details (list :interface
                                  (instance-info-interface-name query))))
                (add-instance match))))))))

(defun module-interface-unique-constructors-for
    (state module-name exported-ids)
  (remove-if-not
   (lambda (entry)
     (let ((choice-id (unique-constructor-entry-choice-id entry)))
       (and (module-prefix-p choice-id module-name)
            (member choice-id exported-ids :test #'string=))))
   (elaboration-state-unique-constructors state)))

;;; Instance solver

(defun constraint-status-code (status)
  (case status
    (:no-instance :no-instance)
    (:instance-cycle :instance-cycle)
    (:non-terminating-instance :non-terminating-instance)
    (:overlapping-instance :overlapping-instance)
    (otherwise :unresolved-constraint)))

(defun semantic-has-unsolved-meta-p (value &optional (visited (make-hash-table :test #'eq)))
  (let ((value (force-semantic-value value)))
    (cond
      ((or (null value) (numberp value) (stringp value)
           (symbolp value) (keywordp value))
       nil)
      ((gethash value visited) nil)
      ((sem-meta-p value)
       (let ((cell (sem-meta-cell value)))
         (if (eq (meta-cell-status cell) :solved)
             (or (semantic-has-unsolved-meta-p
                  (meta-cell-solution-value cell) visited)
                 (some (lambda (arg)
                         (semantic-has-unsolved-meta-p arg visited))
                       (sem-meta-arguments value)))
             t)))
      (t
       (setf (gethash value visited) t)
       (or (some (lambda (arg)
                   (semantic-has-unsolved-meta-p arg visited))
                 (semantic-type-source-arguments value))
           (cond
             ((sem-neutral-p value)
              (some (lambda (frame)
                      (and (sem-neutral-app-p frame)
                           (some (lambda (arg)
                                   (semantic-has-unsolved-meta-p arg visited))
                                 (sem-neutral-app-arguments frame))))
                    (sem-neutral-spine value)))
             ((sem-pi-group-p value)
              (or (some (lambda (binder)
                          (core-term-has-unsolved-meta-p
                           (core-binder-type binder)))
                        (core-pi-group-binders (sem-pi-group-term value)))
                  (some (lambda (entry)
                          (semantic-has-unsolved-meta-p entry visited))
                        (sem-pi-group-env value))))
             ((sem-record-type-p value)
              (or (some (lambda (field)
                          (core-term-has-unsolved-meta-p
                           (core-field-type field)))
                        (core-record-type-fields (sem-record-type-term value)))
                  (some (lambda (entry)
                          (semantic-has-unsolved-meta-p entry visited))
                        (sem-record-type-env value))))
             ((sem-choice-type-p value)
              (or (some (lambda (entry)
                          (semantic-has-unsolved-meta-p entry visited))
                        (sem-choice-type-env value))
                  (unless (sem-choice-type-source-global-id value)
                    (some (lambda (spec)
                            (some (lambda (payload)
                                    (semantic-has-unsolved-meta-p payload visited))
                                  (eval-choice-payload-types value spec)))
                          (sem-choice-constructor-specs value)))))
             ((sem-multiplicity-type-p value)
              (semantic-has-unsolved-meta-p
               (sem-multiplicity-type-type value) visited))
             ((sem-newtype-type-p value)
              (or (semantic-has-unsolved-meta-p
                   (sem-newtype-type-underlying value) visited)
                  (some (lambda (entry)
                          (semantic-has-unsolved-meta-p entry visited))
                        (sem-newtype-type-env value))))
             ((sem-lam-group-p value)
              (some (lambda (entry)
                      (semantic-has-unsolved-meta-p entry visited))
                    (sem-lam-group-env value)))
             ((sem-constructor-p value)
              (or (semantic-has-unsolved-meta-p
                   (sem-constructor-owner value) visited)
                  (some (lambda (arg)
                          (semantic-has-unsolved-meta-p arg visited))
                        (sem-constructor-arguments value))))
             ((sem-record-value-p value)
              (some (lambda (entry)
                      (semantic-has-unsolved-meta-p
                       (sem-record-entry-value entry) visited))
                    (sem-record-value-entries value)))
             (t nil)))))))

(defun substitute-semantic-pattern (value var-level-map bindings)
  (labels ((rec (value)
             (let* ((value (force-semantic-value value))
                    (result
                      (cond
                        ((sem-meta-p value)
                         value)
                        ((sem-neutral-p value)
                         (let* ((head (sem-neutral-head value))
                                (spine (sem-neutral-spine value)))
                           (if (and (eq (sem-neutral-head-kind head) :var)
                                    (integerp (sem-neutral-head-value head))
                                    (null spine))
                               (let* ((pair
                                        (assoc (sem-neutral-head-value head)
                                               var-level-map
                                               :test #'eql)))
                                 (if pair
                                     (let ((replacement
                                             (gethash (cdr pair) bindings)))
                                       (if replacement
                                           replacement
                                           value))
                                     value))
                               (make-sem-neutral
                                :head head
                                :spine (mapcar
                                        (lambda (frame)
                                          (if (sem-neutral-app-p frame)
                                              (make-sem-neutral-app
                                               :arguments
                                               (mapcar
                                                #'rec
                                                (sem-neutral-app-arguments
                                                 frame)))
                                              frame))
                                        spine)
                                :global-env (sem-neutral-global-env value)))))
                        ((sem-pi-group-p value)
                         (let ((copy (copy-sem-pi-group value)))
                           (setf (sem-pi-group-env copy)
                                 (mapcar #'rec (sem-pi-group-env value)))
                           copy))
                        ((sem-record-type-p value)
                         (let ((copy (copy-sem-record-type value)))
                           (setf (sem-record-type-env copy)
                                 (mapcar #'rec (sem-record-type-env value)))
                           copy))
                        ((sem-choice-type-p value)
                         (let ((copy (copy-sem-choice-type value)))
                           (setf (sem-choice-type-env copy)
                                 (mapcar #'rec (sem-choice-type-env value)))
                           copy))
                        ((sem-multiplicity-type-p value)
                         (let ((copy (copy-sem-multiplicity-type value)))
                           (setf (sem-multiplicity-type-type copy)
                                 (rec (sem-multiplicity-type-type value)))
                           copy))
                        ((sem-newtype-type-p value)
                         (let ((copy (copy-sem-newtype-type value)))
                           (setf (sem-newtype-type-env copy)
                                 (mapcar #'rec (sem-newtype-type-env value))
                                 (sem-newtype-type-underlying copy)
                                 (rec (sem-newtype-type-underlying value)))
                           copy))
                        ((sem-lam-group-p value)
                         (let ((copy (copy-sem-lam-group value)))
                           (setf (sem-lam-group-env copy)
                                 (mapcar #'rec (sem-lam-group-env value)))
                           copy))
                        ((sem-constructor-p value)
                         (make-sem-constructor
                          :owner (rec (sem-constructor-owner value))
                          :owner-term (sem-constructor-owner-term value)
                          :name (sem-constructor-name value)
                          :unique-id (sem-constructor-unique-id value)
                          :arguments (mapcar #'rec
                                             (sem-constructor-arguments value))
                          :term (sem-constructor-term value)
                          :span (sem-constructor-span value)))
                        ((sem-record-value-p value)
                         (make-sem-record-value
                          :entries
                          (mapcar (lambda (entry)
                                    (make-sem-record-entry
                                     :name (sem-record-entry-name entry)
                                     :value (rec (sem-record-entry-value entry))
                                     :span (sem-record-entry-span entry)))
                                  (sem-record-value-entries value))
                          :term (sem-record-value-term value)
                          :span (sem-record-value-span value)))
                        (t value))))
               (if (semantic-type-source value)
                   (semantic-type-map-source-arguments result #'rec)
                   result))))
    (rec value)))

(defun semantic-type-size (value &optional (visited (make-hash-table :test #'eq)))
  (let ((value (force-semantic-value value)))
    (cond
      ((or (null value) (numberp value) (stringp value)
           (symbolp value) (keywordp value))
       1)
      ((gethash value visited)
       0)
      (t
       (setf (gethash value visited) t)
       (unwind-protect
           (cond
             ((sem-universe-p value) 1)
             ((sem-meta-p value) 1)
             ((sem-choice-type-p value)
              (let ((args (or (sem-choice-type-source-args value)
                              (sem-choice-type-env value))))
                (if args
                    (+ 1 (reduce #'+ (mapcar (lambda (arg)
                                               (semantic-type-size arg visited))
                                             args)
                                 :initial-value 0))
                    1)))
             ((sem-multiplicity-type-p value)
              (+ 1 (semantic-type-size
                    (sem-multiplicity-type-type value) visited)))
             ((sem-newtype-type-p value)
              (+ 1 (semantic-type-size
                    (sem-newtype-type-underlying value) visited)))
             ((sem-pi-group-p value)
              (+ 1 (length (core-pi-group-binders
                            (sem-pi-group-term value)))))
             ((sem-record-type-p value)
              (+ 1 (length (core-record-type-fields
                            (sem-record-type-term value)))))
             ((sem-neutral-p value)
              (+ 1
                 (reduce #'+
                         (loop for frame in (sem-neutral-spine value)
                               when (sem-neutral-app-p frame)
                                 append (mapcar (lambda (arg)
                                                  (semantic-type-size arg visited))
                                                (sem-neutral-app-arguments frame)))
                         :initial-value 0)))
             (t 1))
         (remhash value visited))))))

(defun type-arguments-size (args)
  (reduce #'+ (mapcar (lambda (arg) (semantic-type-size arg))
                      args)
          :initial-value 0))

(defun pattern-var-index (value var-level-map)
  (let ((value (force-semantic-value value)))
    (when (and (sem-neutral-p value)
               (null (sem-neutral-spine value))
               (eq (sem-neutral-head-kind (sem-neutral-head value)) :var))
      (let ((pair (assoc (sem-neutral-head-value (sem-neutral-head value))
                         var-level-map
                         :test #'eql)))
        (when pair
          (values (cdr pair) t))))))

(defun source-type-info (value)
  (let ((origin (semantic-type-origin value)))
    (cond
      ((sem-choice-type-p value)
       (let ((source (and origin (sem-type-source-global-id origin))))
         (if source
             (values source
                     (sem-choice-type-source-args value)
                     t
                     (sem-type-source-projections origin))
             (values nil nil nil nil))))
      ((sem-newtype-type-p value)
       (let ((source (and origin (sem-type-source-global-id origin))))
         (if source
             (values source
                     (sem-newtype-type-source-args value)
                     t
                     (sem-type-source-projections origin))
             (values nil nil nil nil))))
      (t (values nil nil nil nil)))))

(defun match-instance-pattern (state pattern goal var-level-map bindings
                               &key (depth 24))
  (let ((pattern (force-semantic-value pattern))
        (goal (force-semantic-value goal)))
    (when (semantic-has-unsolved-meta-p goal)
      (return-from match-instance-pattern :defer))
    (multiple-value-bind (index found)
        (pattern-var-index pattern var-level-map)
      (when found
        (let ((existing (gethash index bindings)))
          (if existing
              (multiple-value-bind (ok reason)
                  (convert-canonical existing goal)
                (declare (ignore reason))
                (return-from match-instance-pattern
                  (if ok :match :no-match)))
              (progn
                (setf (gethash index bindings) goal)
                (return-from match-instance-pattern :match))))))
    (multiple-value-bind (pattern-source pattern-args pattern-source-p pattern-projs)
        (source-type-info pattern)
      (multiple-value-bind (goal-source goal-args goal-source-p goal-projs)
          (source-type-info goal)
        (when (and pattern-source-p goal-source-p)
          (if (and pattern-source goal-source
                   (string= pattern-source goal-source)
                   (equal pattern-projs goal-projs)
                   (= (length pattern-args) (length goal-args)))
              (loop for parg in pattern-args
                    for garg in goal-args
                    do (let ((status
                               (match-instance-pattern
                                state parg garg var-level-map bindings
                                :depth (1- depth))))
                         (unless (eq status :match)
                           (return-from match-instance-pattern status))))
              (return-from match-instance-pattern :no-match)))))
    (when (and (sem-neutral-p pattern)
               (or (sem-choice-type-p goal)
                   (sem-newtype-type-p goal)))
      (multiple-value-bind (pattern-id pattern-args pattern-ok)
          (neutral-global-application-arguments pattern)
        (multiple-value-bind (goal-source goal-args goal-source-p goal-projs)
            (source-type-info goal)
          (when (and pattern-ok goal-source-p
                     (null goal-projs)
                     pattern-id goal-source
                     (string= pattern-id goal-source))
            (unless (= (length pattern-args) (length goal-args))
              (return-from match-instance-pattern :no-match))
            (loop for parg in pattern-args
                  for garg in goal-args
                  do (let ((status
                             (match-instance-pattern
                              state parg garg var-level-map bindings
                              :depth (1- depth))))
                       (unless (eq status :match)
                         (return-from match-instance-pattern status))))
            (return-from match-instance-pattern :match)))))
    (cond
      ((and (sem-newtype-type-p pattern) (sem-newtype-type-p goal))
       (let ((pid (sem-newtype-type-nominal-id pattern))
             (gid (sem-newtype-type-nominal-id goal)))
         (unless (and pid gid (equal pid gid))
           (return-from match-instance-pattern :no-match))
         (return-from match-instance-pattern
           (match-instance-pattern
            state
            (sem-newtype-type-underlying pattern)
            (sem-newtype-type-underlying goal)
            var-level-map bindings :depth depth))))
      ((or (sem-newtype-type-p pattern) (sem-newtype-type-p goal))
       (return-from match-instance-pattern :no-match))
      ((and (sem-choice-type-p pattern) (sem-choice-type-p goal))
       (let ((pid (sem-choice-type-nominal-id pattern))
             (gid (sem-choice-type-nominal-id goal)))
         (when (or pid gid)
           (unless (and pid gid (equal pid gid))
             (return-from match-instance-pattern :no-match))
           (let ((psrc (sem-choice-type-source-global-id pattern))
                 (gsrc (sem-choice-type-source-global-id goal)))
             (when (and psrc gsrc
                        (string= psrc gsrc)
                        (string= psrc pid))
               ;; source-type-info block above already matched all source args.
               (return-from match-instance-pattern :match)))))
       (when (<= depth 0)
         (return-from match-instance-pattern :match))
       (let ((pspecs (sem-choice-constructor-specs pattern))
             (gspecs (sem-choice-constructor-specs goal)))
         (unless (= (length pspecs) (length gspecs))
           (return-from match-instance-pattern :no-match))
         (dolist (pspec pspecs)
           (let ((gspec
                   (find-choice-constructor-spec-by-key
                    goal
                    (core-constructor-spec-name pspec)
                    (core-constructor-spec-unique-id pspec))))
             (unless gspec
               (return-from match-instance-pattern :no-match))
             (let ((ppayloads (eval-choice-payload-types pattern pspec))
                   (gpayloads (eval-choice-payload-types goal gspec)))
               (unless (= (length ppayloads) (length gpayloads))
                 (return-from match-instance-pattern :no-match))
               (loop for parg in ppayloads
                     for garg in gpayloads
                     do (let ((status
                                (match-instance-pattern
                                 state parg garg var-level-map bindings
                                 :depth (1- depth))))
                          (unless (eq status :match)
                            (return-from match-instance-pattern status))))))))
       :match)
      ((or (sem-choice-type-p pattern) (sem-choice-type-p goal))
       (return-from match-instance-pattern :no-match))
      ((and (sem-record-type-p pattern) (sem-record-type-p goal))
       (let ((pfields (core-record-type-fields
                       (sem-record-type-term pattern)))
             (gfields (core-record-type-fields
                       (sem-record-type-term goal))))
         (unless (= (length pfields) (length gfields))
           (return-from match-instance-pattern :no-match))
         (let ((prior nil))
           (loop for pfield in pfields
                 for gfield in gfields
                 for index from 0
                 do (unless (equal (core-field-name pfield)
                                   (core-field-name gfield))
                      (return-from match-instance-pattern :no-match))
                    (when pfields
                      (let ((ptype (if pfields
                                       (instantiate-record-field-type
                                        pattern index prior)
                                       nil))
                            (gtype (if gfields
                                       (instantiate-record-field-type
                                        goal index prior)
                                       nil)))
                        (when (and ptype gtype)
                          (let ((status
                                  (match-instance-pattern
                                   state ptype gtype var-level-map bindings
                                   :depth (1- depth))))
                            (unless (eq status :match)
                              (return-from match-instance-pattern status))))))
                    (setf prior
                          (append prior
                                  (list (make-sem-neutral-var
                                         (+ 100000000 depth index)))))))
         :match))
      ((or (sem-record-type-p pattern) (sem-record-type-p goal))
       (return-from match-instance-pattern :no-match))
      ((and (sem-pi-group-p pattern) (sem-pi-group-p goal))
       (let ((pbinders (core-pi-group-binders
                        (sem-pi-group-term pattern)))
             (gbinders (core-pi-group-binders
                        (sem-pi-group-term goal))))
         (unless (= (length pbinders) (length gbinders))
           (return-from match-instance-pattern :no-match))
         (let ((prior nil))
           (loop for index from 0 below (length pbinders)
                 do (let ((pdom (instantiate-pi-domain pattern prior))
                          (gdom (instantiate-pi-domain goal prior)))
                      (let ((status
                              (match-instance-pattern
                               state pdom gdom var-level-map bindings
                               :depth (1- depth))))
                        (unless (eq status :match)
                          (return-from match-instance-pattern status))))
                    (setf prior
                          (append prior
                                  (list (make-sem-neutral-var
                                         (+ 100000010 depth index))))))
           (match-instance-pattern
            state
            (instantiate-pi-result pattern prior)
            (instantiate-pi-result goal prior)
            var-level-map bindings :depth (1- depth)))))
      ((and (sem-lam-group-p pattern) (sem-lam-group-p goal))
       (unless (= (length (sem-lam-group-binders pattern))
                  (length (sem-lam-group-binders goal)))
         (return-from match-instance-pattern :no-match))
       (let ((fresh (loop for index from 0 below
                            (length (sem-lam-group-binders pattern))
                          collect (make-sem-neutral-var
                                   (+ 100000020 depth index)))))
         (match-instance-pattern
          state
          (apply-semantic-function pattern fresh)
          (apply-semantic-function goal fresh)
          var-level-map bindings :depth (1- depth))))
      ((or (sem-lam-group-p pattern) (sem-lam-group-p goal))
       (return-from match-instance-pattern :no-match))
      ((and (sem-neutral-p pattern) (sem-neutral-p goal))
       (let ((phead (sem-neutral-head pattern))
             (ghead (sem-neutral-head goal)))
         (unless (and (eq (sem-neutral-head-kind phead)
                          (sem-neutral-head-kind ghead))
                      (equal (sem-neutral-head-value phead)
                             (sem-neutral-head-value ghead)))
           (return-from match-instance-pattern :no-match))
         (let ((pspine (sem-neutral-spine pattern))
               (gspine (sem-neutral-spine goal)))
           (unless (= (length pspine) (length gspine))
             (return-from match-instance-pattern :no-match))
           (loop for pframe in pspine
                 for gframe in gspine
                 do (cond
                      ((and (sem-neutral-app-p pframe)
                            (sem-neutral-app-p gframe))
                       (let ((pargs (sem-neutral-app-arguments pframe))
                             (gargs (sem-neutral-app-arguments gframe)))
                         (unless (= (length pargs) (length gargs))
                           (return-from match-instance-pattern :no-match))
                         (loop for parg in pargs
                               for garg in gargs
                               do (let ((status
                                          (match-instance-pattern
                                           state parg garg var-level-map
                                           bindings :depth (1- depth))))
                                    (unless (eq status :match)
                                      (return-from match-instance-pattern
                                        status))))))
                      ((and (sem-neutral-projection-p pframe)
                            (sem-neutral-projection-p gframe))
                       (unless (equal (sem-neutral-projection-key pframe)
                                      (sem-neutral-projection-key gframe))
                         (return-from match-instance-pattern :no-match)))
                      (t (return-from match-instance-pattern :no-match))))))
       :match)
      ((and (sem-universe-p pattern) (sem-universe-p goal))
       (if (level-equal-p (sem-universe-level pattern)
                          (sem-universe-level goal)
                          (make-compare-context))
           :match
           :no-match))
      (t
       (multiple-value-bind (ok reason)
           (convert-canonical pattern goal)
         (declare (ignore reason))
         (if ok :match :no-match))))))

(defun match-instance-head (instance goal-args bindings)
  (let ((patterns (instance-info-head-args instance))
        (level-map (instance-info-var-level-map instance)))
    (unless (= (length patterns) (length goal-args))
      (return-from match-instance-head :no-match))
    (loop for pattern in patterns
          for goal in goal-args
          do (let ((status
                     (match-instance-pattern
                      nil pattern goal level-map bindings :depth 24)))
               (unless (eq status :match)
                 (return-from match-instance-head status))))
    (loop for index from 0 below (instance-info-type-param-count instance)
          do (unless (nth-value 1 (gethash index bindings))
               (return-from match-instance-head :no-match)))
    :match))

(defun patterns-overlap-p (left right left-map right-map &key (depth 16))
  (let ((left (force-semantic-value left))
        (right (force-semantic-value right)))
    (when (or (nth-value 1 (pattern-var-index left left-map))
              (nth-value 1 (pattern-var-index right right-map)))
      (return-from patterns-overlap-p t))
    (multiple-value-bind (lsource largs lsource-p lprojs)
        (source-type-info left)
      (multiple-value-bind (rsource rargs rsource-p rprojs)
          (source-type-info right)
        (when (and lsource-p rsource-p)
          (if (and lsource rsource
                   (string= lsource rsource)
                   (equal lprojs rprojs)
                   (= (length largs) (length rargs)))
              (return-from patterns-overlap-p
                (every (lambda (larg rarg)
                         (patterns-overlap-p
                          larg rarg left-map right-map
                          :depth (1- depth)))
                       largs rargs))
              (return-from patterns-overlap-p nil)))))
    (cond
      ((and (sem-newtype-type-p left) (sem-newtype-type-p right))
       (let ((lid (sem-newtype-type-nominal-id left))
             (rid (sem-newtype-type-nominal-id right)))
         (if (and lid rid (equal lid rid))
             (patterns-overlap-p (sem-newtype-type-underlying left)
                                 (sem-newtype-type-underlying right)
                                 left-map right-map :depth (1- depth))
             nil)))
      ((or (sem-newtype-type-p left) (sem-newtype-type-p right)) nil)
      ((and (sem-choice-type-p left) (sem-choice-type-p right))
       (let ((lid (sem-choice-type-nominal-id left))
             (rid (sem-choice-type-nominal-id right)))
         (cond
           ((and (or lid rid)
                 (not (and lid rid (equal lid rid))))
            nil)
           ((<= depth 0) t)
           (t
            (let ((lspecs (sem-choice-constructor-specs left))
                  (rspecs (sem-choice-constructor-specs right)))
              (and (= (length lspecs) (length rspecs))
                   (every
                    (lambda (lspec)
                      (let ((rspec
                              (find-choice-constructor-spec-by-key
                               right
                               (core-constructor-spec-name lspec)
                               (core-constructor-spec-unique-id lspec))))
                        (and rspec
                             (let ((lp (eval-choice-payload-types left lspec))
                                   (rp (eval-choice-payload-types right rspec)))
                               (and (= (length lp) (length rp))
                                    (every (lambda (a b)
                                             (patterns-overlap-p
                                              a b left-map right-map
                                              :depth (1- depth)))
                                           lp rp))))))
                    lspecs)))))))
      ((or (sem-choice-type-p left) (sem-choice-type-p right)) nil)
      ((and (sem-record-type-p left) (sem-record-type-p right))
       (let ((lf (core-record-type-fields (sem-record-type-term left)))
             (rf (core-record-type-fields (sem-record-type-term right))))
         (and (= (length lf) (length rf))
              (let ((prior-values nil))
                (loop for lfield in lf
                      for rfield in rf
                      for index from 0
                      always
                      (and (equal (core-field-name lfield)
                                  (core-field-name rfield))
                           (let ((ltype (instantiate-record-field-type
                                         left index prior-values))
                                 (rtype (instantiate-record-field-type
                                         right index prior-values)))
                             (push (make-sem-neutral-var (+ 100000030 index))
                                   prior-values)
                             (patterns-overlap-p
                              ltype rtype
                              left-map right-map :depth (1- depth)))))))))
      ((or (sem-record-type-p left) (sem-record-type-p right)) nil)
      ((and (sem-neutral-p left) (sem-neutral-p right))
       (let ((lhead (sem-neutral-head left))
             (rhead (sem-neutral-head right)))
         (and (eq (sem-neutral-head-kind lhead)
                  (sem-neutral-head-kind rhead))
              (equal (sem-neutral-head-value lhead)
                     (sem-neutral-head-value rhead))
              (= (length (sem-neutral-spine left))
                 (length (sem-neutral-spine right)))
              (every (lambda (lf rf)
                       (cond
                         ((and (sem-neutral-app-p lf)
                               (sem-neutral-app-p rf))
                          (and (= (length (sem-neutral-app-arguments lf))
                                  (length (sem-neutral-app-arguments rf)))
                               (every (lambda (la ra)
                                        (patterns-overlap-p
                                         la ra left-map right-map
                                         :depth (1- depth)))
                                      (sem-neutral-app-arguments lf)
                                      (sem-neutral-app-arguments rf))))
                         ((and (sem-neutral-projection-p lf)
                               (sem-neutral-projection-p rf))
                          (equal (sem-neutral-projection-key lf)
                                 (sem-neutral-projection-key rf)))
                         (t nil)))
                     (sem-neutral-spine left)
                     (sem-neutral-spine right)))))
      ((or (sem-neutral-p left) (sem-neutral-p right)) nil)
      ((and (sem-universe-p left) (sem-universe-p right))
       (level-equal-p (sem-universe-level left)
                      (sem-universe-level right)
                      (make-compare-context)))
      (t
       (multiple-value-bind (ok reason)
           (convert-canonical left right)
         (declare (ignore reason))
         ok)))))

(defun instance-heads-overlap-p (left right)
  (let ((lpatterns (instance-info-head-args left))
        (rpatterns (instance-info-head-args right)))
    (and (= (length lpatterns) (length rpatterns))
         (every (lambda (lpattern rpattern)
                  (patterns-overlap-p
                   lpattern rpattern
                   (instance-info-var-level-map left)
                   (instance-info-var-level-map right)))
                lpatterns rpatterns))))

(defun dictionary-args-match-p (goal-args binding-args)
  (and (= (length goal-args) (length binding-args))
       (every (lambda (goal binding)
                (multiple-value-bind (ok reason)
                    (convert-canonical goal binding)
                  (declare (ignore reason))
                  ok))
              goal-args binding-args)))

(defun superconstraint-argument-values (state spec actual-args)
  (let ((global-env (elaboration-state-global-env state))
        (env (reverse actual-args)))
    (mapcar (lambda (arg-core)
              (eval-core arg-core env global-env))
            (interface-constraint-spec-arg-cores spec))))

(defun super-evidence-for
    (state base-core interface actual-args target-id goal-args visited)
  (let ((superconstraints (interface-info-superconstraints interface)))
    (dolist (spec superconstraints)
      (let* ((super-id (interface-constraint-spec-interface-id spec))
             (super-args (superconstraint-argument-values
                          state spec actual-args))
             (projected
               (make-core-projection
                :object base-core
                :key (interface-constraint-spec-field-name spec))))
        (unless (member super-id visited :test #'equal)
          (when (and (equal super-id target-id)
                     (dictionary-args-match-p goal-args super-args))
            (return-from super-evidence-for (values projected t)))
          (let ((super-info (lookup-interface-by-id state super-id)))
            (when super-info
              (multiple-value-bind (evidence found)
                  (super-evidence-for
                   state projected super-info super-args
                   target-id goal-args (cons super-id visited))
                (when found
                  (return-from super-evidence-for
                    (values evidence t)))))))))
    (values nil nil)))

(defun lookup-lexical-dictionary (state interface-id args context)
  (let ((bindings (kernel-context-bindings context)))
    (loop for binding in bindings
          for index from 0
          do (when (and (equal (kernel-binding-dictionary-interface-id binding)
                               interface-id)
                        (dictionary-args-match-p
                         args (kernel-binding-dictionary-arguments binding)))
               (return-from lookup-lexical-dictionary
                 (values (make-core-var :index index) t)))
             (when (and (kernel-binding-dictionary-interface-id binding)
                        (not (equal (kernel-binding-dictionary-interface-id binding)
                                    *unrestricted-interface-id*)))
               (let ((interface
                       (lookup-interface-by-id
                        state (kernel-binding-dictionary-interface-id binding))))
                 (when interface
                   (multiple-value-bind (evidence found)
                       (super-evidence-for
                        state
                        (make-core-var :index index)
                        interface
                        (kernel-binding-dictionary-arguments binding)
                        interface-id args nil)
                     (when found
                       (return-from lookup-lexical-dictionary
                         (values evidence t)))))))))
    (values nil nil))

(defun unrestricted-value-key (value &optional (depth 0))
  (if (> depth 16)
      :depth-limit
      (let ((value (handler-case (force-semantic-value value)
                     (core-eval-error () nil))))
        (cond
          ((null value) :nil)
          ((sem-universe-p value) :universe)
          ((sem-choice-type-p value)
           (list :choice
                 (sem-choice-type-source-global-id value)
                 (sem-choice-type-nominal-id value)
                 (loop for arg in (sem-choice-type-source-args value)
                       collect (unrestricted-value-key arg (1+ depth)))))
          ((sem-newtype-type-p value)
           (unrestricted-value-key
            (sem-newtype-type-underlying value) (1+ depth)))
          ((sem-multiplicity-type-p value)
           (list :multiplicity
                 (sem-multiplicity-type-multiplicity value)
                 (unrestricted-value-key
                  (sem-multiplicity-type-type value) (1+ depth))))
          ((sem-neutral-p value)
           (let ((head (sem-neutral-head value))
                 (spine (sem-neutral-spine value)))
             (list :neutral
                   (sem-neutral-head-kind head)
                   (sem-neutral-head-value head)
                   (loop for frame in spine
                         collect (cond
                                   ((sem-neutral-app-p frame)
                                    (loop for arg
                                          in (sem-neutral-app-arguments frame)
                                          collect (unrestricted-value-key
                                                   arg (1+ depth))))
                                   ((sem-neutral-projection-p frame)
                                    (sem-neutral-projection-key frame))
                                   (t :frame))))))
          ((sem-record-type-p value)
           (list :record (sem-record-type-term value)))
          (t (list :other (type-of value)))))))

(defun unrestricted-concrete-p
    (value &optional state context
           (visited (make-hash-table :test #'equal)) (depth 0))
  (when (> depth 32)
    (return-from unrestricted-concrete-p nil))
  (let* ((raw (handler-case (force-semantic-value value)
                (core-eval-error () nil)))
         (value (handler-case (unwrap-semantic-newtype raw)
                  (core-eval-error () nil)))
         (key (unrestricted-value-key value)))
    (cond
      ((null value) nil)
      ((sem-universe-p value) t)
      ((sem-multiplicity-type-p value)
       (and (eq (sem-multiplicity-type-multiplicity value) :default)
            (unrestricted-concrete-p
             (sem-multiplicity-type-type value)
             state context visited (1+ depth))))
      ((sem-newtype-type-p value)
       (unrestricted-concrete-p
        (sem-newtype-type-underlying value)
        state context visited (1+ depth)))
      ((gethash key visited) t)
      ((sem-neutral-p value)
       (let ((head (sem-neutral-head value))
             (spine (sem-neutral-spine value)))
         (cond
           ((eq (sem-neutral-head-kind head) :global)
            (let* ((id (sem-neutral-head-value head))
                   (definition
                     (and state
                          (lookup-core-definition
                           (elaboration-state-global-env state) id))))
              (cond
                ((null spine)
                 (and definition
                      (eq (core-definition-unrestricted-p definition) t)))
                ((and definition
                      (core-definition-unrestricted-p definition))
                 t)
                (t
                 ;; Try normalization of reducible type-level applications.
                 (let* ((global-env (sem-neutral-global-env value))
                        (reduced
                          (when global-env
                            (handler-case
                                (kernel-try-reduce-neutral-application
                                 (make-sem-neutral
                                  :head head
                                  :spine spine
                                  :global-env global-env))
                              (core-eval-error () nil)))))
                   (if (and reduced (not (eq reduced value)))
                       (unrestricted-concrete-p
                        reduced state context visited (1+ depth))
                       nil))))))
           ((eq (sem-neutral-head-kind head) :var)
            (if (and state context)
                (multiple-value-bind (evidence found)
                    (lookup-lexical-dictionary
                     state *unrestricted-interface-id*
                     (list value) context)
                  (declare (ignore evidence))
                  found)
                nil))
           (t nil))))
      ((sem-record-type-p value)
       (setf (gethash key visited) t)
       (unwind-protect
           (progn
             (let* ((term (sem-record-type-term value))
                    (fields (core-record-type-fields term)))
               (loop for field in fields
                     for index from 0
                     do (let* ((field-mult
                                 (core-effective-field-multiplicity field))
                               (field-type
                                 (handler-case
                                     (let ((prior
                                             (loop for i from 0 below index
                                                   collect (make-sem-neutral-var i))))
                                       (instantiate-record-field-type
                                        value index prior))
                                   (core-eval-error () nil)))
                               (universe-p
                                 (and field-type
                                      (handler-case
                                          (sem-universe-p
                                           (force-semantic-value field-type))
                                        (core-eval-error () nil)))))
                          (unless (or (eq (core-field-relevance field) :erased)
                                      (eq field-mult :erased)
                                      universe-p)
                            (when (not (eq field-mult :default))
                              (return-from unrestricted-concrete-p nil))
                            (unless field-type
                              (return-from unrestricted-concrete-p nil))
                            (unless (unrestricted-concrete-p
                                     field-type state context visited (1+ depth))
                              (return-from unrestricted-concrete-p nil))))))
             t)
         (remhash key visited)))
      ((sem-choice-type-p value)
       (setf (gethash key visited) t)
       (unwind-protect
           (progn
             (let* ((source-id (sem-choice-type-source-global-id value))
                    (definition
                      (and state source-id
                           (lookup-core-definition
                            (elaboration-state-global-env state) source-id)))
                    (signature
                      (and definition
                           (core-definition-signature definition)))
                    (signature-value
                      (when signature
                        (handler-case
                            (eval-core signature nil
                                       (elaboration-state-global-env state))
                          (core-eval-error () nil)))))
               (loop for arg in (sem-choice-type-source-args value)
                     for index from 0
                     do (if (and signature-value
                                 (sem-pi-group-p signature-value))
                            (let* ((prior
                                     (subseq (sem-choice-type-source-args value)
                                             0 index))
                                   (domain
                                     (handler-case
                                         (instantiate-pi-domain
                                          signature-value prior)
                                       (core-eval-error () nil))))
                              (if (and domain (sem-universe-p domain))
                                  (unless (unrestricted-concrete-p
                                           arg state context visited (1+ depth))
                                    (return-from unrestricted-concrete-p nil))
                                  (unless (and domain
                                               (unrestricted-concrete-p
                                                domain state context visited
                                                (1+ depth)))
                                    (return-from unrestricted-concrete-p nil))))
                            (unless (unrestricted-concrete-p
                                     arg state context visited (1+ depth))
                              (return-from unrestricted-concrete-p nil)))))
             (dolist (spec (sem-choice-constructor-specs value))
               (let ((payload-types (eval-choice-payload-types value spec))
                     (index 0))
                 (dolist (payload-type payload-types)
                   (let* ((payload-mult
                            (core-constructor-payload-multiplicity spec index))
                          (universe-p
                            (handler-case
                                (sem-universe-p
                                 (force-semantic-value payload-type))
                              (core-eval-error () nil))))
                     (unless (or (eq payload-mult :erased) universe-p)
                       (when (not (eq payload-mult :default))
                         (return-from unrestricted-concrete-p nil))
                       (unless (unrestricted-concrete-p
                                payload-type state context visited (1+ depth))
                         (return-from unrestricted-concrete-p nil))))
                   (incf index))))
             t)
         (remhash key visited)))
      ((sem-pi-group-p value)
       (eq (core-pi-group-outer-multiplicity
            (sem-pi-group-term value))
           :default))
      ((or (sem-equal-type-p value)
           (sem-acc-type-p value))
       nil)
      (t nil))))

(defun resolve-unrestricted-goal (state args context)
  (let ((arg (first args)))
    (when (semantic-has-unsolved-meta-p arg)
      (return-from resolve-unrestricted-goal (values nil :defer)))
    (multiple-value-bind (evidence found)
        (lookup-lexical-dictionary state *unrestricted-interface-id* args context)
      (when found
        (return-from resolve-unrestricted-goal
          (values evidence nil))))
    (if (unrestricted-concrete-p
         arg state context (make-hash-table :test #'equal))
        (values (make-core-record-value :entries nil) nil)
        (values nil :no-instance))))

(defun try-resolve-interface-instance
    (state instance args stack goal-key context depth)
  (let ((bindings (make-hash-table :test #'eql)))
    (let ((status (match-instance-head instance args bindings)))
      (cond
        ((eq status :no-match)
         (values nil :no-match))
        ((eq status :defer)
         (values nil :defer))
        ((eq status :match)
         (let* ((parent-size (type-arguments-size args))
                (subgoals
                  (loop for subgoal in (instance-info-subgoals instance)
                        collect
                        (list (first subgoal)
                              (mapcar (lambda (template)
                                        (substitute-semantic-pattern
                                         template
                                         (instance-info-var-level-map
                                          instance)
                                         bindings))
                                      (second subgoal))))))
           (dolist (subgoal subgoals)
             (when (>= (type-arguments-size (second subgoal))
                       parent-size)
               (return-from try-resolve-interface-instance
                 (values nil :non-terminating-instance))))
           (let ((dictionary-args nil)
                 (subgoal-status nil))
             (loop for index from 0 below
                   (instance-info-type-param-count instance)
                   do (let ((value (gethash index bindings)))
                        (unless value
                          (return-from try-resolve-interface-instance
                            (values nil :no-instance)))
                        (push (readback-value value depth)
                              dictionary-args)))
             (let ((new-stack (cons goal-key stack)))
               (dolist (subgoal subgoals)
                 (multiple-value-bind (dict-core status)
                     (resolve-interface-goal
                      state (first subgoal) (second subgoal)
                      context depth :stack new-stack)
                   (when status
                     (setf subgoal-status status)
                     (return))
                   (push dict-core dictionary-args))))
             (when subgoal-status
               (return-from try-resolve-interface-instance
                 (values nil subgoal-status)))
             (let ((dictionary-args (nreverse dictionary-args))
                   (id (instance-info-id instance)))
               (values
                (if (null dictionary-args)
                    (make-core-global :id id)
                    (make-core-app-group
                     :function (make-core-global :id id)
                     :arguments dictionary-args))
                nil)))))
        (t
         (values nil status))))))

(defun resolve-interface-goal
    (state interface-id args context depth &key (stack nil))
  (when (string= interface-id *unrestricted-interface-id*)
    (return-from resolve-interface-goal
      (resolve-unrestricted-goal state args context)))
  (setf args (mapcar #'force-semantic-value args))
  (when (some #'semantic-has-unsolved-meta-p args)
    (return-from resolve-interface-goal (values nil :defer)))
  (multiple-value-bind (evidence found)
      (lookup-lexical-dictionary state interface-id args context)
    (when found
      (return-from resolve-interface-goal (values evidence nil))))
  (let ((goal-key (list interface-id
                        (mapcar (lambda (arg)
                                  (core-term->s-expression
                                   (readback-value arg depth)))
                                args))))
    (when (member goal-key stack :test #'equal)
      (return-from resolve-interface-goal (values nil :instance-cycle)))
    (dolist (instance (elaboration-state-instances state))
      (when (equal (instance-info-interface-id instance) interface-id)
        (multiple-value-bind (core status)
            (try-resolve-interface-instance
             state instance args stack goal-key context depth)
          (unless (eq status :no-match)
            (return-from resolve-interface-goal
              (values core status))))))
    (values nil :no-instance)))

(defun resolve-constraint-goal (state interface-id args context depth)
  (resolve-interface-goal state interface-id args context depth))
