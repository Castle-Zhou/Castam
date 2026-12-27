(in-package #:castam)

(defun integer-literal-core (value span)
  (make-core-literal :kind :integer :value value :span span))

(defun nat-choice-type-p (type)
  (let ((type (force-semantic-value type)))
    (and (sem-choice-type-p type)
         (or (equal "std:Nat" (sem-choice-type-nominal-id type))
             (equal "std:Nat" (sem-choice-type-source-global-id type))))))

(defun fin-choice-type-p (type)
  (let ((type (force-semantic-value type)))
    (and (sem-choice-type-p type)
         (or (equal "std:Fin" (sem-choice-type-nominal-id type))
             (equal "std:Fin" (sem-choice-type-source-global-id type))
             (let ((specs (sem-choice-constructor-specs type)))
               (or (find "std:Fin:ctor:FZ" specs
                         :key #'core-constructor-spec-unique-id
                         :test #'equal)
                   (find "std:Fin:ctor:FS" specs
                         :key #'core-constructor-spec-unique-id
                         :test #'equal)))))))

(defun build-nat-literal-core (value type-value depth span node)
  (when (minusp value)
    (elaborate-fail :negative-nat-literal
                    "negative integer literal cannot have type Nat"
                    node))
  (let ((owner (readback-value type-value depth)))
    (labels ((build (n)
               (if (zerop n)
                   (make-core-constructor
                    :owner owner
                    :name "Z"
                    :unique-id "std:Nat:ctor:Z"
                    :arguments nil
                    :span span)
                   (make-core-constructor
                    :owner owner
                    :name "S"
                    :unique-id "std:Nat:ctor:S"
                    :arguments (list (build (1- n)))
                    :span span))))
      (build value))))

(defun build-fin-literal-core (value type-value depth span node)
  (when (minusp value)
    (elaborate-fail :negative-nat-literal
                    "negative integer literal cannot have type Fin"
                    node))
  (labels ((build (remaining current-type)
             (let* ((choice (force-semantic-value current-type))
                    (specs (when (sem-choice-type-p choice)
                             (sem-choice-constructor-specs choice))))
               (unless (sem-choice-type-p choice)
                 (elaborate-fail :fin-literal-out-of-bounds
                                 "integer literal is outside Fin bounds"
                                 node))
               (let ((owner (readback-value choice depth)))
                 (if (zerop remaining)
                     (let ((spec (find "FZ" specs
                                       :key #'core-constructor-spec-name
                                       :test #'string=)))
                       (unless spec
                         (elaborate-fail :fin-literal-out-of-bounds
                                         "integer literal is outside Fin bounds"
                                         node))
                       (make-core-constructor
                        :owner owner
                        :name "FZ"
                        :unique-id (core-constructor-spec-unique-id spec)
                        :arguments nil
                        :span span))
                     (let ((spec (find "FS" specs
                                       :key #'core-constructor-spec-name
                                       :test #'string=)))
                       (unless spec
                         (elaborate-fail :fin-literal-out-of-bounds
                                         "integer literal is outside Fin bounds"
                                         node))
                       (let ((payloads (eval-choice-payload-types choice spec)))
                         (unless (= 1 (length payloads))
                           (elaborate-fail :fin-literal-out-of-bounds
                                           "Fin successor payload is malformed"
                                           node))
                         (make-core-constructor
                          :owner owner
                          :name "FS"
                          :unique-id (core-constructor-spec-unique-id spec)
                          :arguments (list (build (1- remaining)
                                                  (first payloads)))
                          :span span))))))))
    (build value type-value)))

(defun resolve-num-literal-core
    (state context value expected depth span)
  (let* ((interface (lookup-interface-by-name state "Num"))
         (interface-id (and interface (interface-info-id interface)))
         (method (and interface
                      (find "fromInt" (interface-info-methods interface)
                            :key #'interface-method-name
                            :test #'string=))))
    (when (and interface-id method)
      (multiple-value-bind (dict-core status)
          (resolve-constraint-goal state interface-id
                                   (list expected) context depth)
        (when (null status)
          (make-core-app-group
           :function (make-core-projection
                      :object dict-core
                      :key (interface-method-name method)
                      :span span)
           :arguments (list (integer-literal-core value span))
           :span span))))))

(defun resolve-integer-literal-core
    (state context value expected-type depth span node)
  (let* ((expected (force-semantic-value expected-type))
         (global-env (elaboration-state-global-env state))
         (int-type (kernel-primitive-type global-env "std:Int"))
         (type-id (semantic-primitive-type-id expected))
         (descriptor (and type-id
                          (builtin-numeric-type-descriptor-by-id type-id))))
    (cond
      ((nat-choice-type-p expected)
       (build-nat-literal-core value expected depth span node))
      ((fin-choice-type-p expected)
       (build-fin-literal-core value expected depth span node))
      ((and descriptor (eq (getf descriptor :kind) :integer))
       (let ((bits (getf descriptor :bits)))
         (when bits
           (multiple-value-bind (minimum maximum)
               (builtin-fixed-integer-range bits (getf descriptor :signed))
             (unless (<= minimum value maximum)
               (elaborate-fail
                :integer-literal-out-of-range
                (format nil "integer literal ~D is outside the range of ~A"
                        value type-id)
                node
                :expected expected-type
                :actual int-type
                :details (list :value value
                               :minimum minimum
                               :maximum maximum)))))
         (integer-literal-core value span)))
      ((and descriptor (eq (getf descriptor :kind) :float))
       (let ((op-id (getf descriptor :from-int-op)))
         (unless op-id
           (elaborate-fail
            :type-mismatch
            "integer literal cannot be converted to this float type"
            node
            :expected expected-type
            :actual int-type))
         (make-core-app-group
          :function (make-core-global :id op-id :span span)
          :arguments (list (integer-literal-core value span))
          :span span)))
      (t
       (multiple-value-bind (same reason)
           (convert-canonical expected int-type)
         (if same
             (integer-literal-core value span)
             (or (resolve-num-literal-core
                  state context value expected depth span)
                 (elaborate-fail
                  :type-mismatch
                  "integer literal requires a concrete numeric type or a Num(A) constraint/instance"
                  node
                  :expected expected-type
                  :actual int-type
                  :details (list :reason reason)))))))))

(defun fixed-integer-type-descriptor (expected-type)
  (let* ((type (force-semantic-value expected-type))
         (id (semantic-primitive-type-id type))
         (descriptor (and id
                          (builtin-numeric-type-descriptor-by-id id))))
    (and descriptor
         (eq (getf descriptor :kind) :integer)
         (getf descriptor :bits)
         descriptor)))

(defun fixed-float-type-descriptor (expected-type)
  (let* ((type (force-semantic-value expected-type))
         (id (semantic-primitive-type-id type))
         (descriptor (and id
                          (builtin-numeric-type-descriptor-by-id id))))
    (and descriptor
         (eq (getf descriptor :kind) :float)
         (eql (getf descriptor :bits) 32)
         descriptor)))

(defun elaborate-negative-integer-literal-check
    (state context node expected-type)
  (let* ((operand (surface-prefix-operand node))
         (value (- (parse-integer (surface-literal-lexeme operand))))
         (span (surface-span node))
         (depth (kernel-context-depth context)))
    (resolve-integer-literal-core
     state context value (force-semantic-value expected-type)
     depth span node)))

(defun wrap-float32-literal-core (value span)
  (make-core-app-group
   :function (make-core-global :id "std:floatToFloat32" :span span)
   :arguments (list (make-core-literal
                     :kind :float
                     :value (coerce value 'double-float)
                     :span span))
   :span span))

(defun elaborate-float-literal-check (node)
  (wrap-float32-literal-core
   (elaborate-parse-literal-value node)
   (surface-span node)))

(defun elaborate-negative-float-literal-check (node)
  (let ((operand (surface-prefix-operand node)))
    (wrap-float32-literal-core
     (- (elaborate-parse-literal-value operand))
     (surface-span node))))

(defun elaborate-integer-literal-check (state context node expected-type)
  (let* ((value (parse-integer (surface-literal-lexeme node)))
         (span (surface-span node))
         (expected (force-semantic-value expected-type))
         (depth (kernel-context-depth context)))
    (cond
      ((semantic-has-unsolved-meta-p expected-type)
       (let* ((meta-core
                (fresh-elab-meta
                 state expected-type context span :integer-literal))
              (cell (core-meta-cell meta-core)))
         (add-elab-constraint
          state :integer-literal
          (list :type-value expected-type
                :value value
                :meta-cell cell
                :context context
                :depth depth
                :span span)
          :span span
          :origin :integer-literal)
         meta-core))
      (t
       (resolve-integer-literal-core
        state context value expected depth span node)))))

(defun list-global-id (state)
  (or (lookup-surface-global (elaboration-state-names state) "List")
      "std:List"))

(defun list-choice-type-p (state type)
  (let* ((type (unwrap-semantic-newtype (force-semantic-value type)))
         (list-id (list-global-id state)))
    (when (sem-choice-type-p type)
      (when (or (equal (sem-choice-type-source-global-id type) list-id)
                (equal (sem-choice-type-nominal-id type) list-id))
        type))))

(defun build-list-constructor-core (owner elements span)
  (let ((tail (make-core-constructor
               :owner owner
               :name "Nil"
               :unique-id nil
               :arguments nil
               :span span)))
    (dolist (element (reverse elements) tail)
      (setf tail
            (make-core-constructor
             :owner owner
             :name "Cons"
             :unique-id nil
             :arguments (list element tail)
             :span span)))))

(defun sequence-choice-type-p (type)
  (let ((forced (force-semantic-value type)))
    (and (sem-choice-type-p forced)
         (let ((specs (sem-choice-constructor-specs forced)))
           (or (find "Nil" specs
                     :key #'core-constructor-spec-name
                     :test #'string=)
               (find "Cons" specs
                     :key #'core-constructor-spec-name
                     :test #'string=))))))

(defun elaborate-sequence-check-into
    (state context elements expected-type depth span node)
  (let* ((forced (force-semantic-value expected-type))
         (specs (when (sem-choice-type-p forced)
                  (sem-choice-constructor-specs forced))))
    (unless (sem-choice-type-p forced)
      (elaborate-fail :type-mismatch
                      "sequence literal requires a List or Vect expected type"
                      node
                      :expected expected-type))
    (let* ((cons-spec (find "Cons" specs
                            :key #'core-constructor-spec-name
                            :test #'string=))
           (nil-spec (find "Nil" specs
                           :key #'core-constructor-spec-name
                           :test #'string=))
           (owner-term (readback-value forced depth)))
      (if (null elements)
          (progn
            (unless nil-spec
              (elaborate-fail :type-mismatch
                              "sequence literal length does not match expected type"
                              node
                              :expected expected-type))
            (make-core-constructor
             :owner owner-term
             :name "Nil"
             :unique-id (core-constructor-spec-unique-id nil-spec)
             :arguments nil
             :span span))
          (progn
            (unless cons-spec
              (elaborate-fail :type-mismatch
                              "sequence literal length does not match expected type"
                              node
                              :expected expected-type))
            (let ((payloads (eval-choice-payload-types forced cons-spec)))
              (unless (= 2 (length payloads))
                (elaborate-fail :type-mismatch
                                "sequence choice constructor Cons has invalid payload"
                                node
                                :expected expected-type))
              (let* ((element-type (first payloads))
                     (tail-type (second payloads))
                     (element-core
                       (elaborate-check state context
                                        (first elements) element-type))
                     (tail-core
                       (elaborate-sequence-check-into
                        state context (rest elements) tail-type
                        depth span node)))
                (make-core-constructor
                 :owner owner-term
                 :name "Cons"
                 :unique-id (core-constructor-spec-unique-id cons-spec)
                 :arguments (list element-core tail-core)
                 :span span))))))))

(defun semantic-global-application-arguments (value global-id)
  (let ((forced (force-semantic-value value)))
    (when (and (sem-neutral-p forced)
               (eq (sem-neutral-head-kind (sem-neutral-head forced)) :global)
               (string= (sem-neutral-head-value (sem-neutral-head forced))
                        global-id))
      (let ((arguments nil)
            (ok t))
        (dolist (frame (sem-neutral-spine forced))
          (if (sem-neutral-app-p frame)
              (setf arguments
                    (append arguments (sem-neutral-app-arguments frame)))
              (setf ok nil)))
        (when ok
          (values arguments t))))))

(defun elaborate-array-literal-check
    (state context node expected-type n-value element-type)
  (declare (ignore expected-type))
  (let* ((span (surface-span node))
         (depth (kernel-context-depth context))
         (global-env (elaboration-state-global-env state))
         (n-core (readback-value n-value depth))
         (element-core (readback-value element-type depth))
         (vect-id (or (lookup-surface-global
                       (elaboration-state-names state) "Vect")
                      "std:Vect"))
         (from-vect-id
           (or (lookup-surface-global
                (elaboration-state-names state) "arrayFromVect")
               "std:arrayFromVect"))
         (vect-type-term
           (make-core-app-group
            :function (make-core-global :id vect-id :span span)
            :arguments (list n-core element-core)
            :span span))
         (vect-type
           (kernel-evaluate-type global-env context vect-type-term))
         (vect-core
           (elaborate-sequence-check-into
            state context (surface-sequence-elements node)
            vect-type depth span node))
         (implicit-application
           (make-core-app-group
            :function (make-core-global :id from-vect-id :span span)
            :arguments (list element-core n-core)
            :span span)))
    (make-core-app-group
     :function implicit-application
     :arguments (list vect-core)
     :span span)))

(defun elaborate-sequence-check (state context node expected-type)
  (let* ((span (surface-span node))
         (forced-expected (force-semantic-value expected-type))
         (elements (surface-sequence-elements node)))
    (when (and (sem-meta-p forced-expected) elements)
      (multiple-value-bind (core type)
          (elaborate-sequence-infer state context node)
        (multiple-value-bind (ok reason)
            (unify-elab-types state type forced-expected
                              context (kernel-context-depth context) span)
          (unless ok
            (elaborate-fail
             :type-mismatch
             "sequence literal cannot match the expected type"
             node
             :expected expected-type
             :actual type
             :details (list :reason reason)))
          (return-from elaborate-sequence-check core))))
    (multiple-value-bind (array-arguments array-p)
        (semantic-global-application-arguments forced-expected "std:Array")
      (when (and array-p (= 2 (length array-arguments)))
        (return-from elaborate-sequence-check
          (elaborate-array-literal-check
           state context node expected-type
           (first array-arguments) (second array-arguments)))))
    (elaborate-sequence-check-into
     state context elements forced-expected
     (kernel-context-depth context) span node)))

(defun elaborate-sequence-infer (state context node)
  (let* ((span (surface-span node))
         (elements (surface-sequence-elements node)))
    (when (null elements)
      (elaborate-fail :cannot-infer-empty-sequence
                      "empty sequence literal requires an expected List type"
                      node))
    (let* ((global-env (elaboration-state-global-env state))
           (depth (kernel-context-depth context))
           (first-element (first elements))
           (first-core nil)
           (element-type nil))
      (multiple-value-bind (core type)
          (elaborate-infer state context first-element)
        (setf first-core core
              element-type type))
      (let ((rest-cores nil))
        (dolist (element (rest elements))
          (multiple-value-bind (core type)
              (elaborate-infer state context element)
            (multiple-value-bind (ok reason)
                (unify-elab-types state type element-type context depth span)
              (unless ok
                (elaborate-fail
                 :type-mismatch
                 "sequence elements have different types"
                 element
                 :expected element-type
                 :actual type
                 :details (list :reason reason))))
            (push core rest-cores)))
        (let* ((all-cores (cons first-core (nreverse rest-cores)))
               (list-id (list-global-id state))
               (element-term (readback-value element-type depth))
               (list-type-term
                 (make-core-app-group
                  :function (make-core-global :id list-id :span span)
                  :arguments (list element-term)
                  :span span))
               (list-type
                 (kernel-evaluate-type global-env context list-type-term))
               (owner-term (readback-value list-type depth)))
          (values (build-list-constructor-core owner-term all-cores span)
                  list-type))))))

(defun core-term-has-free-var-p (term)
  (let ((found nil))
    (core-walk
     term
     (lambda (var depth)
       (when (>= (core-var-index var) depth)
         (setf found t))
       var)
     0)
    found))

(defun try-solve-proof-goal-from-context (state target context depth span)
  (let* ((global-env (elaboration-state-global-env state))
         (var-types (kernel-context-variable-types context))
         (unwrapped-target (unwrap-semantic-multiplicity target)))
    (loop for binding in (kernel-context-bindings context)
          for index from 0 below depth
          for btype = (kernel-binding-type binding)
          when btype
            do (let ((unwrapped-btype
                       (unwrap-semantic-multiplicity
                        (force-semantic-value btype))))
                 (when (nth-value 0 (convert-type unwrapped-btype
                                                  unwrapped-target
                                                  :variable-types var-types))
                   (let ((candidate (make-core-var :index index :span span)))
                     (when (handler-case
                               (progn
                                 (check-core-term global-env context
                                                  candidate target)
                                 t)
                             (core-type-error () nil)
                             (core-eval-error () nil))
                       (return-from try-solve-proof-goal-from-context
                         candidate))))))
    nil))

(defun try-solve-proof-goal-refl (state target context depth span)
  (let* ((global-env (elaboration-state-global-env state))
         (unwrapped (unwrap-semantic-multiplicity target)))
    (when (sem-equal-type-p unwrapped)
      (let ((eq-type (sem-equal-type-type unwrapped))
            (left (sem-equal-type-left unwrapped))
            (right (sem-equal-type-right unwrapped))
            (var-types (kernel-context-variable-types context)))
        (when (nth-value 0 (convert-value eq-type left right
                                          :variable-types var-types))
          (let ((refl (make-core-refl
                       :type (readback-value eq-type depth)
                       :value (readback-value left depth)
                       :span span)))
            (when (handler-case
                      (progn
                        (check-core-term global-env context refl target)
                        t)
                    (core-type-error () nil)
                    (core-eval-error () nil))
              refl)))))))

(defun try-solve-proof-goal-closed-decide (state target context depth span)
  (let* ((global-env (elaboration-state-global-env state))
         (unwrapped (unwrap-semantic-multiplicity target)))
    (when (sem-equal-type-p unwrapped)
      (let* ((eq-type (sem-equal-type-type unwrapped))
             (left (sem-equal-type-left unwrapped))
             (right (sem-equal-type-right unwrapped))
             (target-core (handler-case (readback-value unwrapped depth)
                            (error () nil))))
        (when (and target-core (not (core-term-has-free-var-p target-core)))
          (handler-case
              (multiple-value-bind (dict-core status)
                  (resolve-constraint-goal
                   state "std:DecEq" (list eq-type) context depth)
                (when (and (null status) dict-core)
                  (let* ((dec-call
                           (make-core-app-group
                            :function (make-core-projection
                                       :object dict-core
                                       :key "decEq"
                                       :span span)
                            :arguments (list (readback-value left depth)
                                             (readback-value right depth))
                            :span span))
                         (dec-val
                           (force-semantic-value
                            (kernel-evaluate-type global-env context dec-call))))
                    (when (and (sem-constructor-p dec-val)
                               (string= (sem-constructor-name dec-val) "Yes")
                               (= 1 (length (sem-constructor-arguments dec-val))))
                      (let ((proof-core
                              (readback-value
                               (first (sem-constructor-arguments dec-val))
                               depth)))
                        (check-core-term global-env context proof-core target)
                        proof-core)))))
            (error () nil)))))))

(defun collect-ensures-candidates-from-core (state term span)
  "collect companion proof applications for pure+total calls appearing at depth 0 of TERM"
  (let ((contracts (elaboration-state-ensures-contracts state))
        (global-env (elaboration-state-global-env state))
        (candidates nil))
    (when (and contracts term)
      (labels ((emit-call (head arg-groups)
                 (let ((canonical-id (core-call-head-canonical-id global-env head))
                       (arities (mapcar #'length arg-groups)))
                   (when canonical-id
                     (dolist (contract contracts)
                       (when (and (string= (ensures-contract-target-id contract)
                                           canonical-id)
                                  (equal (ensures-contract-group-arities contract)
                                         arities))
                         (push (build-core-app-spine
                                (make-core-global
                                 :id (ensures-contract-companion-id contract)
                                 :span span)
                                arg-groups
                                span)
                               candidates))))))
               (walk (node)
                 (cond
                   ((null node) nil)
                   ((core-app-group-p node)
                    (multiple-value-bind (head arg-groups)
                        (core-app-spine-parts node)
                      (emit-call head arg-groups)
                      (unless (core-global-p head)
                        (walk head))
                      (dolist (group arg-groups)
                        (dolist (arg group)
                          (walk arg)))))
                   ((core-global-p node)
                    (emit-call node nil))
                   ((core-constructor-p node)
                    (walk (core-constructor-owner node))
                    (dolist (arg (core-constructor-arguments node))
                      (walk arg)))
                   ((core-record-value-p node)
                    (dolist (entry (core-record-value-entries node))
                      (walk (core-record-entry-value entry))))
                   ((core-projection-p node)
                    (walk (core-projection-object node)))
                   ((core-multiplicity-p node)
                    (walk (core-multiplicity-type node)))
                   ((core-case-p node)
                    (walk (core-case-scrutinee node)))
                   ((core-acc-p node)
                    (walk (core-acc-relation node))
                    (dolist (idx (core-acc-indices node))
                      (walk idx)))
                   (t nil))))
        (walk term)))
    (nreverse candidates)))

(defun try-solve-proof-goal-from-evidence
    (state target context depth span evidence)
  (let* ((global-env (elaboration-state-global-env state))
         (var-types (kernel-context-variable-types context))
         (unwrapped-target (unwrap-semantic-multiplicity target))
         (contracts (elaboration-state-ensures-contracts state)))
    (when (or evidence contracts)
      (let ((candidates nil))
        (dolist (term evidence)
          (let ((zonked (zonk-core-term-maybe term state depth)))
            (unless (core-term-has-unsolved-meta-p zonked)
              (push zonked candidates))))
        (when contracts
          (let ((target-core (handler-case (readback-value unwrapped-target depth)
                               (error () nil))))
            (when target-core
              (dolist (cand (collect-ensures-candidates-from-core
                             state target-core span))
                (push cand candidates))))
          (dolist (binding (kernel-context-bindings context))
            (let ((def-val (kernel-binding-definition binding)))
              (when def-val
                (let ((def-core (handler-case (readback-value def-val depth)
                                  (error () nil))))
                  (when def-core
                    (dolist (cand (collect-ensures-candidates-from-core
                                   state def-core span))
                      (push cand candidates))))))))
        (dolist (candidate (nreverse candidates))
          (unless (core-term-has-unsolved-meta-p candidate)
            (when (handler-case
                      (let* ((cand-type (infer-core-term global-env context candidate))
                             (unwrapped-cand
                               (unwrap-semantic-multiplicity
                                (force-semantic-value cand-type))))
                        (when (nth-value 0 (convert-type unwrapped-cand
                                                         unwrapped-target
                                                         :variable-types var-types))
                          (check-core-term global-env context candidate target)
                          t))
                    (core-type-error () nil)
                    (core-eval-error () nil)
                    (core-syntax-error () nil))
              (return-from try-solve-proof-goal-from-evidence candidate))))
        nil))))

(defun try-solve-proof-goal (state target context depth span &optional evidence)
  (let ((forced (force-semantic-value target)))
    (cond
      ((semantic-has-unsolved-meta-p forced)
       (values nil :defer))
      (t
       (let ((proof-core
               (or (try-solve-proof-goal-from-context
                    state forced context depth span)
                   (try-solve-proof-goal-from-evidence
                    state forced context depth span evidence)
                   (try-solve-proof-goal-refl
                    state forced context depth span)
                   (try-solve-proof-goal-closed-decide
                    state forced context depth span))))
         (if proof-core
             (values proof-core :solved)
             (values nil :unsolved)))))))

(defun report-unsolved-proof-goal (state constraint)
  (let* ((payload (elab-constraint-payload constraint))
         (cell (getf payload :meta-cell))
         (target (force-semantic-value (getf payload :target)))
         (context (getf payload :context))
         (depth (getf payload :depth))
         (span (or (getf payload :span)
                   (elab-constraint-span constraint)))
         (ctor-name (getf payload :constructor-name))
         (ensures-target (getf payload :ensures-target))
         (decreases-target (getf payload :decreases-target))
         (target-str
           (handler-case
               (let ((*repl-binder-scope* (context-binder-names context)))
                 (repl-format-doc-string
                  (repl-core-term-doc (readback-value target depth))))
             (error () "proof obligation"))))
    (elaborate-fail
     :unsolved-proof-goal
     (cond
       (decreases-target
        (format nil
                "could not prove termination relation ~A for recursive call to ~A; supply a proof in scope with `let _ = <proof> in ...`"
                target-str decreases-target))
       (ensures-target
        (format nil
                "could not prove ~A for ensures clause of ~A; supply an explicit proof term with '= <proof>'"
                target-str ensures-target))
       (t
        (format nil
                "could not prove ~A~@[ for constructor ~A~]; supply a proof in scope with `let _ = <proof> in ...`"
                target-str ctor-name)))
     nil
     :span span
     :expected target
     :details (append (list :meta-id (meta-cell-id cell)
                            :proof-goal-p t)
                      (when ctor-name
                        (list :constructor ctor-name))
                      (when ensures-target
                        (list :ensures-target ensures-target))
                      (when decreases-target
                        (list :decreases-target decreases-target))
                      (typed-hole-context-details context target)))))

(defun solve-elab-constraint (state constraint)
  (case (elab-constraint-kind constraint)
    (:proof-goal
     (let* ((payload (elab-constraint-payload constraint))
            (cell (getf payload :meta-cell))
            (target (getf payload :target))
            (context (getf payload :context))
            (depth (getf payload :depth))
            (evidence (getf payload :evidence))
            (span (or (getf payload :span)
                      (elab-constraint-span constraint)))
            (global-env (elaboration-state-global-env state)))
       (cond
         ((meta-cell-solved-p cell) :drop)
         (t
          (multiple-value-bind (proof-core status)
              (try-solve-proof-goal state target context depth span evidence)
            (case status
              (:solved
               (let ((value (eval-core proof-core
                                       (kernel-env-for-context context)
                                       global-env)))
                 (multiple-value-bind (ok reason)
                     (solve-meta-cell state cell value context depth span
                                      :value-core proof-core)
                   (if ok
                       :solved
                       (elaborate-fail
                        :meta-solution-failed
                        (format nil "proof goal solution failed type check (~A)"
                                reason)
                        nil
                        :span span
                        :details (list :reason reason))))))
              (:defer :defer)
              (otherwise :defer)))))))
    (:interface
     (let* ((payload (elab-constraint-payload constraint))
            (interface-id (getf payload :interface-id))
            (args (getf payload :arguments))
            (context (getf payload :context))
            (depth (getf payload :depth))
            (cell (getf payload :meta-cell))
            (span (or (getf payload :span)
                      (elab-constraint-span constraint))))
       (cond
         ((meta-cell-solved-p cell) :drop)
         (t
          (multiple-value-bind (dict-core status)
              (resolve-constraint-goal state interface-id args context depth)
            (cond
              ((null status)
               (let* ((global-env (elaboration-state-global-env state))
                      (value (eval-core dict-core
                                        (kernel-env-for-depth depth)
                                        global-env)))
                 (multiple-value-bind (ok reason)
                     (solve-meta-cell state cell value context depth span
                                      :value-core dict-core)
                   (if ok
                       :solved
                       (elaborate-fail
                        :meta-solution-failed
                        (format nil "dictionary solution failed type check (~A)"
                                reason)
                        nil
                        :span span
                        :details (list :reason reason))))))
              ((eq status :defer) :defer)
              (t
               (elaborate-fail
                (constraint-status-code status)
                (format nil "could not resolve constraint ~A"
                        interface-id)
                nil
                :span span
                :details (list :interface interface-id
                               :status status)))))))))
    (:integer-literal
     (let* ((payload (elab-constraint-payload constraint))
            (type-value (getf payload :type-value))
            (literal-value (getf payload :value))
            (cell (getf payload :meta-cell))
            (context (getf payload :context))
            (depth (getf payload :depth))
            (span (or (getf payload :span)
                      (elab-constraint-span constraint)))
            (global-env (elaboration-state-global-env state)))
       (cond
         ((meta-cell-solved-p cell) :drop)
         ((semantic-has-unsolved-meta-p type-value) :defer)
         (t
          (let* ((raw-forced (force-semantic-value type-value))
                 (forced (or (and (sem-neutral-p raw-forced)
                                  (kernel-try-reduce-neutral-application
                                   raw-forced))
                             raw-forced))
                 (core (resolve-integer-literal-core
                        state context literal-value forced depth span nil))
                 (value (eval-core core
                                   (kernel-env-for-depth depth)
                                   global-env)))
            (multiple-value-bind (ok reason)
                (solve-meta-cell state cell value context depth span
                                 :value-core core)
              (if ok
                  :solved
                  (elaborate-fail
                   :meta-solution-failed
                   (format nil "integer literal type check failed (~A)"
                           reason)
                   nil
                   :span span
                   :details (list :reason reason)))))))))
    (otherwise :defer)))

(defun default-pending-constraint (state constraint)
  (when (eq (elab-constraint-kind constraint) :integer-literal)
    (let* ((payload (elab-constraint-payload constraint))
           (type-value (force-semantic-value (getf payload :type-value))))
      (when (and (sem-meta-p type-value)
                 (not (meta-cell-solved-p (sem-meta-cell type-value))))
        (let* ((cell (sem-meta-cell type-value))
               (global-env (elaboration-state-global-env state))
               (int-type (kernel-primitive-type global-env "std:Int")))
          (multiple-value-bind (ok reason)
              (solve-meta-cell
               state cell int-type
               (getf payload :context)
               (meta-cell-depth cell)
               (or (getf payload :span)
                   (elab-constraint-span constraint)))
            (declare (ignore reason))
            ok))))))
