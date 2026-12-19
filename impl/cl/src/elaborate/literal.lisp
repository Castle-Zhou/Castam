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
         (let ((specs (sem-choice-constructor-specs type)))
           (or (find "FZ" specs
                     :key #'core-constructor-spec-name
                     :test #'string=)
               (find "FS" specs
                     :key #'core-constructor-spec-name
                     :test #'string=))))))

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

(defun elaborate-integer-literal-check (state context node expected-type)
  (let* ((value (parse-integer (surface-literal-lexeme node)))
         (span (surface-span node))
         (int-type (elaborate-primitive-type state "std:Int"))
         (expected (force-semantic-value expected-type))
         (depth (kernel-context-depth context)))
    (cond
      ((nat-choice-type-p expected)
       (build-nat-literal-core value expected depth span node))
      ((fin-choice-type-p expected)
       (build-fin-literal-core value expected depth span node))
      (t
       (multiple-value-bind (same reason)
           (convert-canonical expected int-type)
         (declare (ignore reason))
         (if same
             (integer-literal-core value span)
             (multiple-value-bind (dict-core status)
                 (resolve-constraint-goal
                  state "std:Num" (list expected)
                  context depth)
               (cond
                 ((null status)
                  (make-core-app-group
                   :function
                   (make-core-projection
                    :object dict-core
                    :key "fromInt"
                    :span span)
                   :arguments (list (integer-literal-core value span))
                   :span span))
                 ((eq status :defer)
                  (let* ((meta-core
                           (fresh-elab-meta
                            state expected-type context span :numeric-literal))
                         (cell (core-meta-cell meta-core)))
                    (add-elab-constraint
                     state :numeric-literal
                     (list :type-value expected-type
                           :value value
                           :meta-cell cell
                           :context context
                           :depth depth
                           :span span)
                     :span span
                     :origin :numeric-literal)
                    meta-core))
                 (t
                  (elaborate-fail
                   :type-mismatch
                   "integer literal cannot be checked against this non-numeric type"
                   node
                   :expected expected-type
                   :actual int-type
                   :details (list :reason status)))))))))))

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
                (elaboration-state-names state) "Array.fromVect")
               "std:Array.fromVect"))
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

(defun solve-elab-constraint (state constraint)
  (case (elab-constraint-kind constraint)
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
    (:numeric-literal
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
                 (int-type (kernel-primitive-type global-env "std:Int")))
            (cond
              ((nat-choice-type-p forced)
               (let* ((core (build-nat-literal-core
                             literal-value forced depth span nil))
                      (value (eval-core core
                                        (kernel-env-for-depth depth)
                                        global-env)))
                 (multiple-value-bind (ok reason)
                     (solve-meta-cell state cell value context depth span)
                   (if ok
                       :solved
                       (elaborate-fail
                        :meta-solution-failed
                        (format nil "integer literal type check failed (~A)"
                                reason)
                        nil
                        :span span
                        :details (list :reason reason))))))
              ((fin-choice-type-p forced)
               (let* ((core (build-fin-literal-core
                             literal-value forced depth span nil))
                      (value (eval-core core
                                        (kernel-env-for-depth depth)
                                        global-env)))
                 (multiple-value-bind (ok reason)
                     (solve-meta-cell state cell value context depth span)
                   (if ok
                       :solved
                       (elaborate-fail
                        :meta-solution-failed
                        (format nil "integer literal type check failed (~A)"
                                reason)
                        nil
                        :span span
                        :details (list :reason reason))))))
              (t
               (multiple-value-bind (same reason)
                   (convert-canonical forced int-type)
                 (declare (ignore reason))
                 (if same
                     (let ((value (make-sem-literal
                                   :kind :integer
                                   :value literal-value
                                   :span span)))
                       (multiple-value-bind (ok reason)
                           (solve-meta-cell state cell value context depth span)
                         (if ok
                             :solved
                             (elaborate-fail
                              :meta-solution-failed
                              (format nil "integer literal type check failed (~A)"
                                      reason)
                              nil
                              :span span
                              :details (list :reason reason)))))
                     (multiple-value-bind (dict-core status)
                         (resolve-constraint-goal
                          state "std:Num" (list forced) context depth)
                       (cond
                         ((null status)
                          (let* ((literal (make-core-literal
                                           :kind :integer
                                           :value literal-value
                                           :span span))
                                 (core
                                   (make-core-app-group
                                    :function
                                    (make-core-projection
                                     :object dict-core
                                     :key "fromInt"
                                     :span span)
                                    :arguments (list literal)
                                    :span span))
                                 (value (eval-core core
                                                   (kernel-env-for-depth depth)
                                                   global-env)))
                            (multiple-value-bind (ok reason)
                                (solve-meta-cell state cell value
                                                 context depth span)
                              (if ok
                                  :solved
                                  (elaborate-fail
                                   :meta-solution-failed
                                   (format nil "numeric literal solution failed type check (~A)"
                                           reason)
                                   nil
                                   :span span
                                   :details (list :reason reason))))))
                         ((eq status :defer) :defer)
                         (t
                          (elaborate-fail
                           :type-mismatch
                           "integer literal cannot be checked against this type"
                           nil
                           :span span
                           :expected forced
                           :actual int-type
                           :details (list :reason status))))))))))))))
    (otherwise :defer)))

(defun default-pending-constraint (state constraint)
  (when (eq (elab-constraint-kind constraint) :numeric-literal)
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
