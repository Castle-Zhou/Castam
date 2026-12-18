(in-package #:castam)

(defun integer-literal-core (value span)
  (make-core-literal :kind :integer :value value :span span))

(defun elaborate-integer-literal-check (state context node expected-type)
  (let* ((value (parse-integer (surface-literal-lexeme node)))
         (span (surface-span node))
         (int-type (elaborate-primitive-type state "std:Int"))
         (expected (force-semantic-value expected-type)))
    (multiple-value-bind (same reason)
        (convert-canonical expected int-type)
      (declare (ignore reason))
      (if same
          (integer-literal-core value span)
          (multiple-value-bind (dict-core status)
              (resolve-constraint-goal
               state "std:Num" (list expected)
               context (kernel-context-depth context))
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
                        :depth (kernel-context-depth context)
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
                :details (list :reason status)))))))))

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

(defun elaborate-sequence-check (state context node expected-type)
  (let* ((span (surface-span node))
         (forced-expected (force-semantic-value expected-type))
         (choice (list-choice-type-p state forced-expected))
         (elements (surface-sequence-elements node)))
    (unless choice
      (if (and (sem-meta-p forced-expected) elements)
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
              (return-from elaborate-sequence-check core)))
          (elaborate-fail :type-mismatch
                          "sequence literal requires a List expected type"
                          node
                          :expected expected-type)))
    (let* ((specs (sem-choice-constructor-specs choice))
           (cons-spec (find "Cons" specs
                            :key #'core-constructor-spec-name
                            :test #'string=))
           (nil-spec (find "Nil" specs
                           :key #'core-constructor-spec-name
                           :test #'string=)))
      (unless (and cons-spec nil-spec)
        (elaborate-fail :type-mismatch
                        "expected choice is not the List type"
                        node
                        :expected expected-type))
      (let* ((payloads (eval-choice-payload-types choice cons-spec))
             (element-type (first payloads))
             (owner-term (readback-value choice (kernel-context-depth context)))
             (core-elements
               (mapcar (lambda (element)
                         (elaborate-check state context element element-type))
                       elements)))
        (build-list-constructor-core owner-term core-elements span)))))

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
                     (solve-meta-cell state cell value context depth span)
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
          (let ((forced (force-semantic-value type-value))
                (int-type (kernel-primitive-type global-env "std:Int")))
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
                             (solve-meta-cell state cell value context depth span)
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
                        :details (list :reason status))))))))))))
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
