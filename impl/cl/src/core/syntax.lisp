(in-package #:castam)

(defstruct core-var
  index
  span)

(defstruct core-global
  id
  span)

(defstruct core-universe
  level
  span)

(defstruct core-binder
  name
  type
  (multiplicity :default)
  (visibility :explicit)
  (role nil)
  role-data
  span)

(defstruct core-field
  name
  type
  (multiplicity :default)
  span)

(defstruct core-pi-group
  binders
  result
  total-p
  (result-multiplicity :default)
  (multiplicity :default)
  span)

(defstruct core-lam-group
  binders
  body
  span)

(defstruct core-app-group
  function
  arguments
  span)

(defstruct core-record-type
  fields
  span)

(defstruct core-record-entry
  name
  value
  span)

(defstruct core-record-value
  entries
  span)

(defstruct core-projection
  object
  key
  span)

(defstruct core-let
  binder
  value
  body
  span)

(defstruct core-literal
  kind
  value
  span)

(defstruct core-constructor-spec
  name
  payload-types
  (payload-multiplicities nil)
  (payload-names nil)
  (proof-binders nil)
  unique-id
  span)

(defun core-constructor-spec-runtime-arity (spec)
  (length (core-constructor-spec-payload-types spec)))

(defun core-constructor-spec-proof-arity (spec)
  (length (core-constructor-spec-proof-binders spec)))

(defstruct core-choice
  constructors
  nominal-id
  span)

(defstruct core-constructor
  owner
  name
  unique-id
  arguments
  span)

(defstruct core-case-alternative
  constructor-name
  constructor-unique-id
  binders
  (index-binders nil)
  (impossible-p nil)
  body
  span)

(defstruct core-case
  scrutinee
  scrutinee-type
  result-type
  motive
  alternatives
  span)

(defstruct core-rec-entry
  name
  type
  body
  span)

(defstruct core-rec-group
  entries
  span)

(defstruct core-meta
  cell
  span)

(defun make-equal-type-application (type-core left-core right-core &optional span)
  (make-core-app-group
   :function (make-core-app-group
              :function (make-core-global :id *equal-type-id* :span span)
              :arguments (list type-core)
              :span span)
   :arguments (list left-core right-core)
   :span span))

(defun core-equal-application-p (term)
  (and (core-app-group-p term)
       (= (length (core-app-group-arguments term)) 2)
       (let ((outer (core-app-group-function term)))
         (and (core-app-group-p outer)
              (= (length (core-app-group-arguments outer)) 1)
              (let ((head (core-app-group-function outer)))
                (and (core-global-p head)
                     (string= (core-global-id head) *equal-type-id*)))))))

(defstruct core-refl
  type
  value
  span)

(defstruct core-rewrite
  motive
  proof
  value
  span)

(defstruct core-acc
  types
  relation
  indices
  span)

(defstruct core-acc-intro
  types
  relation
  indices
  below
  span)

(defstruct core-wf-rec
  evidence
  step
  indices
  span)

(defstruct core-newtype
  nominal-id
  underlying
  span)

(defstruct core-coerce
  term
  type
  span)

(defstruct core-multiplicity
  (kind :default)
  type
  span)

(defun core-constructor-payload-multiplicity (spec index)
  (let ((multiplicities (core-constructor-spec-payload-multiplicities spec)))
    (or (nth index multiplicities) :default)))

(defun multiplicity-compatible-p (actual required)
  (case actual
    (:default t)
    (:affine (member required '(:affine :linear :erased) :test #'eq))
    (:linear (eq required :linear))
    (:erased (eq required :erased))
    (otherwise nil)))

(define-condition core-syntax-error (error)
  ((message :initarg :message :reader core-syntax-error-message))
  (:report (lambda (condition stream)
             (write-string (core-syntax-error-message condition) stream))))

(defun core-walk-role-data (role-data on-var depth on-meta)
  (when role-data
    (loop for (key value) on role-data by #'cddr
          append (list key
                       (if (eq key :arg-cores)
                           (mapcar (lambda (arg)
                                     (core-walk arg on-var depth on-meta))
                                   value)
                           value)))))

(defun core-walk-binders (binders on-var depth &optional on-meta)
  (if (null binders)
      (values nil depth)
      (let* ((binder (first binders))
             (type (core-walk (core-binder-type binder) on-var depth on-meta))
             (role-data (core-walk-role-data
                         (core-binder-role-data binder) on-var depth on-meta))
             (copy (copy-core-binder binder)))
        (setf (core-binder-type copy) type
              (core-binder-role-data copy) role-data)
        (multiple-value-bind (rest-binders inner-depth)
            (core-walk-binders (rest binders) on-var (1+ depth) on-meta)
          (values (cons copy rest-binders) inner-depth)))))

(defun core-walk-fields (fields on-var depth &optional on-meta)
  (if (null fields)
      (values nil depth)
      (let* ((field (first fields))
             (type (core-walk (core-field-type field) on-var depth on-meta))
             (copy (copy-core-field field)))
        (setf (core-field-type copy) type)
        (multiple-value-bind (rest-fields inner-depth)
            (core-walk-fields (rest fields) on-var (1+ depth) on-meta)
          (values (cons copy rest-fields) inner-depth)))))

(defun core-walk (term on-var depth &optional on-meta)
  (etypecase term
    (core-var
     (funcall on-var term depth))
    (core-global
     term)
    (core-universe
     (make-core-universe
      :level (core-walk (core-universe-level term) on-var depth on-meta)
      :span (core-universe-span term)))
    (core-pi-group
     (multiple-value-bind (binders inner-depth)
         (core-walk-binders (core-pi-group-binders term) on-var depth on-meta)
       (make-core-pi-group
        :binders binders
        :result (core-walk (core-pi-group-result term) on-var inner-depth on-meta)
        :total-p (core-pi-group-total-p term)
        :result-multiplicity (core-pi-group-result-multiplicity term)
        :multiplicity (core-pi-group-multiplicity term)
        :span (core-pi-group-span term))))
    (core-lam-group
     (multiple-value-bind (binders inner-depth)
         (core-walk-binders (core-lam-group-binders term) on-var depth on-meta)
       (make-core-lam-group
        :binders binders
        :body (core-walk (core-lam-group-body term) on-var inner-depth on-meta)
        :span (core-lam-group-span term))))
    (core-app-group
     (make-core-app-group
      :function (core-walk (core-app-group-function term) on-var depth on-meta)
      :arguments (mapcar (lambda (argument)
                           (core-walk argument on-var depth on-meta))
                         (core-app-group-arguments term))
      :span (core-app-group-span term)))
    (core-record-type
     (multiple-value-bind (fields inner-depth)
         (core-walk-fields (core-record-type-fields term) on-var depth on-meta)
       (declare (ignore inner-depth))
       (make-core-record-type
        :fields fields
        :span (core-record-type-span term))))
    (core-record-value
     (make-core-record-value
      :entries (mapcar
                (lambda (entry)
                  (make-core-record-entry
                   :name (core-record-entry-name entry)
                   :value (core-walk (core-record-entry-value entry)
                                     on-var depth on-meta)
                   :span (core-record-entry-span entry)))
                (core-record-value-entries term))
      :span (core-record-value-span term)))
    (core-projection
     (make-core-projection
      :object (core-walk (core-projection-object term) on-var depth on-meta)
      :key (core-projection-key term)
      :span (core-projection-span term)))
    (core-let
     (let ((binder (copy-core-binder (core-let-binder term))))
       (setf (core-binder-type binder)
             (core-walk (core-binder-type (core-let-binder term))
                        on-var depth on-meta)
             (core-binder-role-data binder)
             (core-walk-role-data
              (core-binder-role-data (core-let-binder term))
              on-var depth on-meta))
       (make-core-let
        :binder binder
        :value (core-walk (core-let-value term) on-var depth on-meta)
        :body (core-walk (core-let-body term) on-var (1+ depth) on-meta)
        :span (core-let-span term))))
    (core-literal
     term)
    (core-constructor-spec
     (let* ((payload-types
              (mapcar (lambda (payload)
                        (core-walk payload on-var depth on-meta))
                      (core-constructor-spec-payload-types term)))
            (proof-binders
              (when (core-constructor-spec-proof-binders term)
                (nth-value
                 0
                 (core-walk-binders
                  (core-constructor-spec-proof-binders term)
                  on-var
                  (+ depth (length payload-types))
                  on-meta)))))
       (make-core-constructor-spec
        :name (core-constructor-spec-name term)
        :payload-types payload-types
        :payload-multiplicities
        (copy-list (core-constructor-spec-payload-multiplicities term))
        :payload-names (copy-list (core-constructor-spec-payload-names term))
        :proof-binders proof-binders
        :unique-id (core-constructor-spec-unique-id term)
        :span (core-constructor-spec-span term))))
    (core-choice
     (make-core-choice
      :constructors (mapcar (lambda (constructor)
                              (core-walk constructor on-var depth on-meta))
                            (core-choice-constructors term))
      :nominal-id (core-choice-nominal-id term)
      :span (core-choice-span term)))
    (core-constructor
     (make-core-constructor
      :owner (core-walk (core-constructor-owner term) on-var depth on-meta)
      :name (core-constructor-name term)
      :unique-id (core-constructor-unique-id term)
      :arguments (mapcar (lambda (argument)
                           (core-walk argument on-var depth on-meta))
                         (core-constructor-arguments term))
      :span (core-constructor-span term)))
    (core-case-alternative
     (multiple-value-bind (index-binders index-depth)
         (core-walk-binders (core-case-alternative-index-binders term)
                            on-var depth on-meta)
       (multiple-value-bind (binders inner-depth)
           (core-walk-binders (core-case-alternative-binders term)
                              on-var index-depth on-meta)
         (make-core-case-alternative
          :constructor-name (core-case-alternative-constructor-name term)
          :constructor-unique-id (core-case-alternative-constructor-unique-id term)
          :binders binders
          :index-binders index-binders
          :impossible-p (core-case-alternative-impossible-p term)
          :body (core-walk (core-case-alternative-body term)
                           on-var inner-depth on-meta)
          :span (core-case-alternative-span term)))))
    (core-case
     (make-core-case
      :scrutinee (core-walk (core-case-scrutinee term) on-var depth on-meta)
      :scrutinee-type (core-walk (core-case-scrutinee-type term)
                                 on-var depth on-meta)
      :result-type (core-walk (core-case-result-type term)
                              on-var depth on-meta)
      :motive (when (core-case-motive term)
                (core-walk (core-case-motive term) on-var depth on-meta))
      :alternatives (mapcar (lambda (alternative)
                              (core-walk alternative on-var depth on-meta))
                            (core-case-alternatives term))
      :span (core-case-span term)))
    (core-rec-entry
     (make-core-rec-entry
      :name (core-rec-entry-name term)
      :type (core-walk (core-rec-entry-type term) on-var depth on-meta)
      :body (core-walk (core-rec-entry-body term) on-var depth on-meta)
      :span (core-rec-entry-span term)))
    (core-rec-group
     (let* ((entries (core-rec-group-entries term))
            (inner-depth (+ depth (length entries))))
       (make-core-rec-group
        :entries (mapcar
                  (lambda (entry)
                    (make-core-rec-entry
                     :name (core-rec-entry-name entry)
                     :type (core-walk (core-rec-entry-type entry)
                                      on-var depth on-meta)
                     :body (core-walk (core-rec-entry-body entry)
                                      on-var inner-depth on-meta)
                     :span (core-rec-entry-span entry)))
                  entries)
        :span (core-rec-group-span term))))
    (core-newtype
     (make-core-newtype
      :nominal-id (core-newtype-nominal-id term)
      :underlying (core-walk (core-newtype-underlying term) on-var depth on-meta)
      :span (core-newtype-span term)))
    (core-coerce
     (make-core-coerce
      :term (core-walk (core-coerce-term term) on-var depth on-meta)
      :type (core-walk (core-coerce-type term) on-var depth on-meta)
      :span (core-coerce-span term)))
    (core-multiplicity
     (make-core-multiplicity
      :kind (core-multiplicity-kind term)
      :type (core-walk (core-multiplicity-type term) on-var depth on-meta)
      :span (core-multiplicity-span term)))
    (core-meta
     (if on-meta
         (funcall on-meta term depth)
         term))
    (core-refl
     (make-core-refl
      :type (core-walk (core-refl-type term) on-var depth on-meta)
      :value (core-walk (core-refl-value term) on-var depth on-meta)
      :span (core-refl-span term)))
    (core-rewrite
     (make-core-rewrite
      :motive (core-walk (core-rewrite-motive term) on-var depth on-meta)
      :proof (core-walk (core-rewrite-proof term) on-var depth on-meta)
      :value (core-walk (core-rewrite-value term) on-var depth on-meta)
      :span (core-rewrite-span term)))
    (core-acc
     (make-core-acc
      :types (mapcar (lambda (type-term)
                       (core-walk type-term on-var depth on-meta))
                     (core-acc-types term))
      :relation (core-walk (core-acc-relation term) on-var depth on-meta)
      :indices (mapcar (lambda (index-term)
                         (core-walk index-term on-var depth on-meta))
                       (core-acc-indices term))
      :span (core-acc-span term)))
    (core-acc-intro
     (make-core-acc-intro
      :types (mapcar (lambda (type-term)
                       (core-walk type-term on-var depth on-meta))
                     (core-acc-intro-types term))
      :relation (core-walk (core-acc-intro-relation term) on-var depth on-meta)
      :indices (mapcar (lambda (index-term)
                         (core-walk index-term on-var depth on-meta))
                       (core-acc-intro-indices term))
      :below (core-walk (core-acc-intro-below term) on-var depth on-meta)
      :span (core-acc-intro-span term)))
    (core-wf-rec
     (make-core-wf-rec
      :evidence (core-walk (core-wf-rec-evidence term) on-var depth on-meta)
      :step (core-walk (core-wf-rec-step term) on-var depth on-meta)
      :indices (mapcar (lambda (index-term)
                         (core-walk index-term on-var depth on-meta))
                       (core-wf-rec-indices term))
      :span (core-wf-rec-span term)))))

(defun core-shift (term delta cutoff)
  (core-walk
   term
   (lambda (var depth)
     (if (>= (core-var-index var) (+ cutoff depth))
         (let ((index (+ (core-var-index var) delta)))
           (when (minusp index)
             (error 'core-syntax-error
                    :message "de Bruijn shift produced a negative index"))
           (make-core-var :index index :span (core-var-span var)))
         var))
   0))

(defun core-subst-many (term replacements)
  (let ((count (length replacements)))
    (core-walk
     term
     (lambda (var depth)
       (let* ((index (core-var-index var))
              (relative (- index depth)))
         (cond
           ((< relative 0)
            var)
           ((< relative count)
            (core-shift (nth relative replacements) depth 0))
           (t
            (make-core-var :index (- index count)
                           :span (core-var-span var))))))
     0)))

(defun core-instantiate-group (body arguments)
  (core-subst-many body (reverse arguments)))

(defun core-visit-term (term visitor &key (depth 0) (visit-role-data-p nil))
  "Walk TERM top-down without allocating, calling (VISITOR node current-depth)
on every CoreTerm subnode with accurate de Bruijn binding depth tracking."
  (labels ((visit-role-data (role-data d)
             (when (and visit-role-data-p role-data)
               (loop for (key val) on role-data by #'cddr
                     when (eq key :arg-cores)
                       do (dolist (arg val)
                            (visit arg d)))))
           (visit-binders (binders d)
             (let ((current d))
               (dolist (binder binders current)
                 (visit (core-binder-type binder) current)
                 (visit-role-data (core-binder-role-data binder) current)
                 (incf current))))
           (visit (node d)
             (when node
               (funcall visitor node d)
               (etypecase node
                 (core-var nil)
                 (core-global nil)
                 (core-literal nil)
                 (core-meta nil)
                 (core-universe
                  (visit (core-universe-level node) d))
                 (core-pi-group
                  (let ((inner (visit-binders (core-pi-group-binders node) d)))
                    (visit (core-pi-group-result node) inner)))
                 (core-lam-group
                  (let ((inner (visit-binders (core-lam-group-binders node) d)))
                    (visit (core-lam-group-body node) inner)))
                 (core-app-group
                  (visit (core-app-group-function node) d)
                  (dolist (arg (core-app-group-arguments node))
                    (visit arg d)))
                 (core-record-type
                  (let ((current d))
                    (dolist (field (core-record-type-fields node))
                      (visit (core-field-type field) current)
                      (incf current))))
                 (core-record-value
                  (dolist (entry (core-record-value-entries node))
                    (visit (core-record-entry-value entry) d)))
                 (core-projection
                  (visit (core-projection-object node) d))
                 (core-let
                  (let ((binder (core-let-binder node)))
                    (when binder
                      (visit (core-binder-type binder) d)
                      (visit-role-data (core-binder-role-data binder) d)))
                  (visit (core-let-value node) d)
                  (visit (core-let-body node) (1+ d)))
                 (core-constructor-spec
                  (let ((payloads (core-constructor-spec-payload-types node)))
                    (dolist (payload payloads)
                      (visit payload d))
                    (visit-binders (core-constructor-spec-proof-binders node)
                                   (+ d (length payloads)))))
                 (core-choice
                  (dolist (spec (core-choice-constructors node))
                    (visit spec d)))
                 (core-constructor
                  (visit (core-constructor-owner node) d)
                  (dolist (arg (core-constructor-arguments node))
                    (visit arg d)))
                 (core-case-alternative
                  (let* ((idx-depth
                           (visit-binders
                            (core-case-alternative-index-binders node) d))
                         (body-depth
                           (visit-binders
                            (core-case-alternative-binders node) idx-depth)))
                    (visit (core-case-alternative-body node) body-depth)))
                 (core-case
                  (visit (core-case-scrutinee node) d)
                  (visit (core-case-scrutinee-type node) d)
                  (visit (core-case-result-type node) d)
                  (visit (core-case-motive node) d)
                  (dolist (alt (core-case-alternatives node))
                    (visit alt d)))
                 (core-rec-entry
                  (visit (core-rec-entry-type node) d)
                  (visit (core-rec-entry-body node) d))
                 (core-rec-group
                  (let* ((entries (core-rec-group-entries node))
                         (inner (+ d (length entries))))
                    (dolist (entry entries)
                      (visit (core-rec-entry-type entry) d)
                      (visit (core-rec-entry-body entry) inner))))
                 (core-newtype
                  (visit (core-newtype-underlying node) d))
                 (core-coerce
                  (visit (core-coerce-term node) d)
                  (visit (core-coerce-type node) d))
                 (core-multiplicity
                  (visit (core-multiplicity-type node) d))
                 (core-refl
                  (visit (core-refl-type node) d)
                  (visit (core-refl-value node) d))
                 (core-rewrite
                  (visit (core-rewrite-motive node) d)
                  (visit (core-rewrite-proof node) d)
                  (visit (core-rewrite-value node) d))
                 (core-acc
                  (dolist (ty (core-acc-types node))
                    (visit ty d))
                  (visit (core-acc-relation node) d)
                  (dolist (idx (core-acc-indices node))
                    (visit idx d)))
                 (core-acc-intro
                  (dolist (ty (core-acc-intro-types node))
                    (visit ty d))
                  (visit (core-acc-intro-relation node) d)
                  (dolist (idx (core-acc-intro-indices node))
                    (visit idx d))
                  (visit (core-acc-intro-below node) d))
                 (core-wf-rec
                  (visit (core-wf-rec-evidence node) d)
                  (visit (core-wf-rec-step node) d)
                  (dolist (idx (core-wf-rec-indices node))
                    (visit idx d)))))))
    (visit term depth)
    nil))
