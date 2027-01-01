(in-package #:castam)

(defstruct mc-usage-entry
  path
  status
  mult
  span)

(defstruct mc-root
  id
  name
  type
  multiplicity
  leaves
  span)

(defstruct mc-session
  global-env
  definition-id
  (root-counter 0))

(defstruct mc-context
  kernel
  roots
  session)

(defun mc-context-global-env (context)
  (mc-session-global-env (mc-context-session context)))

(defun mc-context-definition-id (context)
  (mc-session-definition-id (mc-context-session context)))

(defun mc-join (left right)
  (cond
    ((or (eq left :linear) (eq right :linear)) :linear)
    ((or (eq left :affine) (eq right :affine)) :affine)
    (t :default)))

(defun mc-join-all (multiplicities)
  (reduce #'mc-join multiplicities :initial-value :default))

(defun mc-combine (inherited exact)
  (cond
    ((or (eq inherited :erased) (eq exact :erased)) :erased)
    ((eq inherited :default) exact)
    ((eq exact :default) inherited)
    (t (mc-join inherited exact))))

(defun mc-semantic-outer-multiplicity (value)
  (let ((value (handler-case (force-semantic-value value)
                 (core-eval-error () nil))))
    (cond
      ((null value) :default)
      ((sem-multiplicity-type-p value)
       (sem-multiplicity-type-multiplicity value))
      ((sem-pi-group-p value)
       (core-pi-group-multiplicity
        (sem-pi-group-term value)))
      (t :default))))

(defun mc-erased-type-p (value)
  (kernel-erased-type-p value))

(defun effective-constructor-payload-multiplicity (payload-type payload-mult)
  (if (and (not (eq payload-mult :erased))
           (mc-erased-type-p payload-type))
      :erased
      payload-mult))

(defun semantic-value-kind-tag (value)
  (cond
    ((sem-pi-group-p value) :pi)
    ((sem-equal-type-p value) :equal)
    ((sem-acc-type-p value) :acc)
    (t :other)))

(defun mc-type-key (value &optional (depth 0))
  (if (> depth 16)
      :depth-limit
      (let ((value (handler-case (force-semantic-value value)
                     (core-eval-error () nil))))
        (cond
          ((null value) :nil)
          ((sem-universe-p value) :universe)
          ((sem-neutral-p value)
           (let ((head (sem-neutral-head value))
                 (spine (sem-neutral-spine value)))
             (list :neutral
                   (sem-neutral-head-kind head)
                   (sem-neutral-head-value head)
                   (loop for frame in spine
                         collect (cond
                                   ((sem-neutral-app-p frame)
                                    (loop for argument
                                          in (sem-neutral-app-arguments frame)
                                          collect (mc-type-key argument
                                                               (1+ depth))))
                                   ((sem-neutral-projection-p frame)
                                    (sem-neutral-projection-key frame))
                                   (t :frame))))))
          ((sem-record-type-p value)
           (list :record
                 (sem-record-type-term value)))
          ((sem-choice-type-p value)
           (list :choice
                 (sem-choice-type-source-global-id value)
                 (sem-choice-type-nominal-id value)
                 (loop for argument in (sem-choice-type-source-args value)
                       collect (mc-type-key argument (1+ depth)))))
          ((sem-newtype-type-p value)
           (mc-type-key (sem-newtype-type-underlying value) (1+ depth)))
          ((sem-multiplicity-type-p value)
           (list :multiplicity
                 (sem-multiplicity-type-multiplicity value)
                 (mc-type-key (sem-multiplicity-type-type value)
                              (1+ depth))))
          (t (semantic-value-kind-tag value))))))

(defun mc-record-field-type (record-type field-index)
  (let* ((base (allocate-synthetic-levels field-index))
         (prior-values
           (loop for index from 0 below field-index
                 collect (make-sem-neutral-var (+ base index)))))
    (instantiate-record-field-type record-type field-index prior-values)))

(defun mc-field-restriction (field-type inherited visited depth)
  (let ((leaves (mc-type-leaves field-type nil :default visited (1+ depth))))
    (let ((joined (mc-join-all (mapcar #'cdr leaves))))
      (mc-combine inherited joined))))

(defstruct mc-pass-caches
  (global (make-hash-table :test #'equal))
  (closed-record (make-hash-table :test #'eq))
  (choice (make-hash-table :test #'equal)))

(defvar *mc-pass-caches* nil)

(defstruct mc-weak-env-cache
  (kind :global)
  (table #+sbcl (make-hash-table :test #'eq :weakness :key)
         #-sbcl (make-hash-table :test #'eq))
  (test #'equal)
  (last-env nil)
  (last-cache nil))

(defvar *mc-global-leaves-cache*
  (make-mc-weak-env-cache :kind :global :test #'equal))
(defvar *mc-closed-record-leaves-cache*
  (make-mc-weak-env-cache :kind :closed-record :test #'eq))
(defvar *mc-choice-leaves-cache*
  (make-mc-weak-env-cache :kind :choice :test #'equal))

(defun mc-env-cache (cache global-env &key test)
  (declare (ignore test))
  (let ((pass *mc-pass-caches*))
    (when pass
      (return-from mc-env-cache
        (ecase (mc-weak-env-cache-kind cache)
          (:global (mc-pass-caches-global pass))
          (:closed-record (mc-pass-caches-closed-record pass))
          (:choice (mc-pass-caches-choice pass))))))
  (if (eq global-env (mc-weak-env-cache-last-env cache))
      (mc-weak-env-cache-last-cache cache)
      (let* ((table (mc-weak-env-cache-table cache))
             (entry (or (gethash global-env table)
                        (setf (gethash global-env table)
                              (make-hash-table
                               :test (mc-weak-env-cache-test cache))))))
        (setf (mc-weak-env-cache-last-env cache) global-env
              (mc-weak-env-cache-last-cache cache) entry)
        entry)))

(defun mc-prefix-leaves (prefix raw-leaves)
  (if (or (null prefix) (null raw-leaves))
      raw-leaves
      (loop for leaf in raw-leaves
            collect (cons (append prefix (car leaf)) (cdr leaf)))))

(defun mc-record-type-leaves (value prefix inherited visited depth)
  (let* ((term (sem-record-type-term value))
         (fields (core-record-type-fields term))
         (cur-env (sem-record-type-env value))
         (global-env (sem-record-type-global-env value))
         (leaves nil))
    (dolist (field fields)
      (let* ((field-name (core-field-name field))
             (field-prefix (append prefix (list field-name)))
             (field-type
               (handler-case
                   (eval-core (core-field-type field) cur-env global-env)
                 (core-eval-error () nil)))
             (field-mult (core-field-multiplicity field))
             (universe-p
               (and field-type
                    (handler-case
                        (sem-universe-p (force-semantic-value field-type))
                      (core-eval-error () nil)))))
        (unless (or (eq field-mult :erased) universe-p)
          (let ((combined (mc-combine inherited field-mult)))
            (cond
              ((eq combined :erased) nil)
              ((not (eq field-mult :default))
               (push (cons field-prefix combined) leaves))
              ((not (eq inherited :default))
               (let ((nested
                       (mc-type-leaves
                        field-type field-prefix inherited
                        visited (1+ depth))))
                 (dolist (leaf nested)
                   (push leaf leaves))))
              (t
               (dolist (leaf (mc-type-leaves
                              field-type field-prefix :default
                              visited (1+ depth)))
                 (push leaf leaves))))))
        (setf cur-env
              (cons (make-sem-neutral-var (allocate-synthetic-levels 1))
                    cur-env))))
    (nreverse leaves)))

(defun mc-choice-type-leaves (value prefix inherited visited depth)
  (let ((combined inherited))
    (dolist (spec (sem-choice-constructor-specs value))
      (let ((payload-types (eval-choice-payload-types value spec))
            (payload-index 0))
        (dolist (payload-type payload-types)
          (let ((payload-mult
                  (core-constructor-payload-multiplicity
                   spec payload-index))
                (universe-p
                  (handler-case
                      (sem-universe-p (force-semantic-value payload-type))
                    (core-eval-error () nil))))
            (unless (or universe-p (eq payload-mult :erased))
              (if (not (eq payload-mult :default))
                  (setf combined (mc-combine combined payload-mult))
                  (setf combined
                        (mc-join
                         combined
                         (mc-field-restriction
                          payload-type inherited visited depth))))))
          (incf payload-index))))
    (when (and (not (eq combined :default))
               (not (eq combined :erased)))
      (list (cons prefix combined)))))

(defun mc-type-leaves (type prefix inherited visited &optional (depth 0))
  (if (> depth 48)
      nil
      (let ((value (handler-case (force-semantic-value type)
                     (core-eval-error () nil))))
        (cond
          ((null value) nil)
          ((or (sem-universe-p value)
               (sem-equal-type-p value)
               (sem-acc-type-p value))
           nil)
          ((sem-multiplicity-type-p value)
           (let ((combined
                   (mc-combine inherited
                               (sem-multiplicity-type-multiplicity value))))
             (if (eq combined :erased)
                 nil
                 (mc-type-leaves
                  (sem-multiplicity-type-type value)
                  prefix combined visited (1+ depth)))))
          ((sem-newtype-type-p value)
           (mc-type-leaves
            (sem-newtype-type-underlying value)
            prefix inherited visited (1+ depth)))
          ((sem-pi-group-p value)
           (let ((combined
                   (mc-combine
                    inherited
                    (core-pi-group-multiplicity
                     (sem-pi-group-term value)))))
             (if (or (eq combined :default) (eq combined :erased))
                 nil
                 (list (cons prefix combined)))))
          ((sem-record-type-p value)
           (let* ((term (sem-record-type-term value))
                  (cacheable-p
                    (and (null (sem-record-type-env value))
                         (eq inherited :default)))
                  (env-cache
                    (when cacheable-p
                      (mc-env-cache *mc-closed-record-leaves-cache*
                                    (sem-record-type-global-env value)
                                    :test #'eq))))
             (multiple-value-bind (cached found-p)
                 (if env-cache (gethash term env-cache) (values nil nil))
               (if found-p
                   (mc-prefix-leaves prefix cached)
                   (let ((key (list :record term))
                         (top-level-p (zerop (hash-table-count visited))))
                     (if (and (gethash key visited)
                              (not (eq inherited :default)))
                         (list (cons prefix inherited))
                         (if (gethash key visited)
                             nil
                             (progn
                               (setf (gethash key visited) t)
                               (let ((result
                                       (unwind-protect
                                           (mc-record-type-leaves
                                            value (if (and cacheable-p top-level-p)
                                                      nil
                                                      prefix)
                                            inherited visited depth)
                                         (remhash key visited))))
                                 (if (and cacheable-p top-level-p)
                                     (progn
                                       (setf (gethash term env-cache) result)
                                       (mc-prefix-leaves prefix result))
                                     result))))))))))
          ((sem-choice-type-p value)
           (let* ((key (mc-type-key value))
                  (cacheable-p (eq inherited :default))
                  (env-cache
                    (when cacheable-p
                      (mc-env-cache *mc-choice-leaves-cache*
                                    (sem-choice-type-global-env value)
                                    :test #'equal))))
             (multiple-value-bind (cached found-p)
                 (if env-cache (gethash key env-cache) (values nil nil))
               (if found-p
                   (mc-prefix-leaves prefix cached)
                   (if (gethash key visited)
                       nil
                       (let ((top-level-p (zerop (hash-table-count visited))))
                         (setf (gethash key visited) t)
                         (let ((result
                                 (unwind-protect
                                     (mc-choice-type-leaves
                                      value (if (and cacheable-p top-level-p)
                                                nil
                                                prefix)
                                      inherited visited depth)
                                   (remhash key visited))))
                           (if (and cacheable-p top-level-p)
                               (progn
                                 (setf (gethash key env-cache) result)
                                 (mc-prefix-leaves prefix result))
                               result))))))))
          (t
           (if (or (eq inherited :default) (eq inherited :erased))
               nil
               (list (cons prefix inherited))))))))

(defun mc-binding-leaves (effective type root-id)
  (let ((prefix (list root-id)))
    (cond
      ((eq effective :erased) nil)
      (t
       (let ((leaves
               (mc-type-leaves
                type prefix effective
                (make-hash-table :test #'equal) 0)))
         (if (and (null leaves)
                  (not (eq effective :default)))
             (list (cons prefix effective))
             leaves))))))

(defun new-mc-context (session)
  (make-mc-context :kernel (empty-kernel-context) :roots nil :session session))

(defun mc-context-depth (context)
  (kernel-context-depth (mc-context-kernel context)))

(defun mc-context-extend (context name type multiplicity
                          &key definition span)
  (let* ((root-id (incf (mc-session-root-counter
                         (mc-context-session context))))
         (kernel
           (kernel-context-extend
            (mc-context-kernel context)
            name type
            :multiplicity multiplicity
            :definition definition
            :span span))
         (root
           (make-mc-root
            :id root-id
            :name name
            :type type
            :multiplicity multiplicity
            :leaves (mc-binding-leaves multiplicity type root-id)
            :span span)))
    (make-mc-context
     :kernel kernel
     :roots (cons root (mc-context-roots context))
     :session (mc-context-session context))))

(defun mc-context-root-at (context index term)
  (let ((roots (mc-context-roots context)))
    (unless (and (integerp index)
                 (>= index 0)
                 (< index (length roots)))
      (kernel-error :unbound-variable
                    (format nil "multiplicity context has no variable ~S"
                            index)
                    :span (core-term-span term)
                    :term term))
    (nth index roots)))

(defun mc-usage-make-entry (path status mult span)
  (make-mc-usage-entry :path path :status status :mult mult :span span))

(defun mc-usage-find (map path)
  (find path map :key #'mc-usage-entry-path :test #'equal))

(defvar *mc-hole-snapshots* nil
  "When non-NIL, maps typed-hole meta-cell IDs to per-binding usage status lists.")
(defvar *mc-prefix-usage* nil
  "Accumulated resource usage prior to entering the current subterm during hole analysis.")

(defun mc-usage-add (map path status mult span context)
  (let ((existing (mc-usage-find map path)))
    (when existing
      (when *mc-hole-snapshots*
        (return-from mc-usage-add map))
      (kernel-error
       :multiplicity-conflict
       (format nil
               "restricted resource at path ~S is used more than once"
               path)
       :span span
       :term nil
       :id (mc-context-definition-id context)
       :reason (list :previous-span (mc-usage-entry-span existing)
                     :previous-status (mc-usage-entry-status existing))))
    (cons (mc-usage-make-entry path status mult span) map)))

(defun mc-usage-merge-sequential (first second context)
  (let ((result first))
    (dolist (entry second result)
      (setf result
            (mc-usage-add
             result
             (mc-usage-entry-path entry)
             (mc-usage-entry-status entry)
             (mc-usage-entry-mult entry)
             (mc-usage-entry-span entry)
             context)))))

(defun mc-path-under-p (path prefix)
  (and (>= (length path) (length prefix))
       (equal (subseq path 0 (length prefix)) prefix)))

(defun mc-consume-leaves-under (map all-leaves prefix span context)
  (let ((result map))
    (dolist (leaf all-leaves result)
      (when (mc-path-under-p (car leaf) prefix)
        (setf result
              (mc-usage-add
               result
               (car leaf)
               :definite
               (cdr leaf)
               span
               context))))))

(defun mc-usage-merge-branches (maps)
  (let ((paths nil)
        (result nil))
    (dolist (map maps)
      (dolist (entry map)
        (unless (member (mc-usage-entry-path entry) paths :test #'equal)
          (push (mc-usage-entry-path entry) paths))))
    (dolist (path (nreverse paths) result)
      (let ((entries
              (loop for map in maps
                    for entry = (mc-usage-find map path)
                    collect entry))
            (present-count 0)
            (definite-all t)
            (first nil))
        (dolist (entry entries)
          (when entry
            (incf present-count)
            (unless first (setf first entry))
            (unless (eq (mc-usage-entry-status entry) :definite)
              (setf definite-all nil))))
        (let ((status
                (if (and (= present-count (length maps))
                         definite-all)
                    :definite
                    :maybe)))
          (when first
            (push
             (mc-usage-make-entry
              path status
              (mc-usage-entry-mult first)
              (mc-usage-entry-span first))
             result)))))))

(defun mc-usage-strip-roots (map roots)
  (let ((ids (mapcar #'mc-root-id roots)))
    (remove-if (lambda (entry)
                 (member (first (mc-usage-entry-path entry)) ids))
               map)))

(defun mc-usage-join-multiplicity (map)
  (mc-join-all (mapcar #'mc-usage-entry-mult map)))

(defun mc-check-roots (roots usage context)
  (when *mc-hole-snapshots*
    (return-from mc-check-roots nil))
  (dolist (root roots)
    (dolist (leaf (mc-root-leaves root))
      (let* ((path (car leaf))
             (mult (cdr leaf))
             (entry (mc-usage-find usage path)))
        (when (eq mult :linear)
          (unless (and entry
                       (eq (mc-usage-entry-status entry) :definite))
            (kernel-error
             :linear-unused
             (format nil
                     "linear resource ~A is not used exactly once on every path"
                     (mc-root-name root))
             :span (mc-root-span root)
             :term nil
             :id (mc-context-definition-id context)
             :reason (list :root (mc-root-name root)
                           :path path
                           :status (when entry
                                     (mc-usage-entry-status entry))))))))))

(defun mc-check-compatible (actual required term what context)
  (when *mc-hole-snapshots*
    (return-from mc-check-compatible t))
  (unless (multiplicity-compatible-p actual required)
    (kernel-error
     :multiplicity-mismatch
     (format nil "~A has multiplicity ~S but requires ~S"
             what actual required)
     :span (core-term-span term)
     :term term
     :expected required
     :actual actual
     :id (mc-context-definition-id context)))
  t)

(defun mc-required-result-multiplicity (type)
  (if (mc-erased-type-p type)
      :erased
      (let ((outer (mc-semantic-outer-multiplicity type)))
        (if (not (eq outer :default))
            outer
            (mc-join-all
             (mapcar #'cdr
                     (mc-type-leaves
                      type '(0) :default
                      (make-hash-table :test #'equal) 0)))))))

(defun mc-eval-binder-type (context binder)
  (handler-case
      (kernel-evaluate-type
       (mc-context-global-env context)
       (mc-context-kernel context)
       (core-binder-type binder))
    (core-eval-error () nil)))

(defun mc-flatten-projection (term)
  (let ((keys nil)
        (current term))
    (loop while (core-projection-p current)
          do (push (core-projection-key current) keys)
             (setf current (core-projection-object current)))
    (when (core-var-p current)
      (values current keys))))

(defun mc-field-info (record-type key)
  (let* ((unwrapped
           (handler-case
               (unwrap-semantic-newtype (force-semantic-value record-type))
             (core-eval-error () nil)))
         (fields
           (when (and unwrapped (sem-record-type-p unwrapped))
             (core-record-type-fields
              (sem-record-type-term unwrapped)))))
    (when fields
      (let ((index (position key fields
                             :key #'core-field-name
                             :test #'equal)))
        (when index
          (values unwrapped (nth index fields)
                  (mc-record-field-type unwrapped index)))))))

(defun mc-type-for-term (context term)
  (handler-case
      (infer-core-term (mc-context-global-env context) (mc-context-kernel context) term)
    (core-type-error () nil)
    (core-eval-error () nil)))

(defun mc-var-actual-multiplicity (root type)
  (let ((effective (mc-root-multiplicity root)))
    (if (eq effective :erased)
        :erased
        (let ((leaf-mult (mc-join-all (mapcar #'cdr (mc-root-leaves root)))))
          (cond
            ((not (eq effective :default))
             (mc-join effective leaf-mult))
            ((not (eq leaf-mult :default)) leaf-mult)
            (t (mc-semantic-outer-multiplicity type)))))))

(defun mc-global-leaves (global-env id)
  (let ((env-cache (mc-env-cache *mc-global-leaves-cache* global-env :test #'equal)))
    (multiple-value-bind (cached found-p)
        (gethash id env-cache)
      (if found-p
          (values (car cached) (cdr cached))
          (let* ((definition (lookup-core-definition global-env id))
                 (signature (and definition
                                 (core-definition-signature definition)))
                 (type (when signature
                         (handler-case
                             (eval-core signature nil global-env)
                           (core-eval-error () nil)))))
            (if type
                (let* ((prefix (list (list :global id)))
                       (leaves
                         (mc-type-leaves
                          type prefix :default
                          (make-hash-table :test #'equal) 0)))
                  (setf (gethash id env-cache) (cons leaves type))
                  (values leaves type))
                (progn
                  (setf (gethash id env-cache) (cons nil nil))
                  (values nil nil))))))))

(defun mc-global-actual-multiplicity (type leaves)
  (let ((leaf-mult (mc-join-all (mapcar #'cdr leaves)))
        (outer (mc-semantic-outer-multiplicity type)))
    (if (not (eq leaf-mult :default))
        (mc-join leaf-mult outer)
        outer)))

(defun mc-analyze-projection
    (context term runtime-p expected-type)
  (declare (ignore expected-type))
  (let ((root-var nil)
        (keys nil))
    (multiple-value-setq (root-var keys) (mc-flatten-projection term))
    (if root-var
        (let* ((index (core-var-index root-var))
               (root (mc-context-root-at context index root-var))
               (effective (mc-root-multiplicity root))
               (current-type (mc-root-type root))
               (root-leaves (mc-root-leaves root))
               (actual :default)
               (erased-projection nil)
               (ok t))
          (dolist (key keys)
            (multiple-value-bind (record field field-type)
                (mc-field-info current-type key)
              (declare (ignore record))
              (unless field
                (setf ok nil)
                (return))
              (let ((field-mult (core-field-multiplicity field)))
                (when (or (eq field-mult :erased)
                          (and field-type
                               (handler-case
                                   (sem-universe-p
                                    (force-semantic-value field-type))
                                 (core-eval-error () nil))))
                  (setf erased-projection t))
                (setf current-type field-type
                      actual (if (eq field-mult :default)
                                 (mc-semantic-outer-multiplicity field-type)
                                 field-mult)))))
          (cond
            ((not ok)
             (values (mc-var-actual-multiplicity root (mc-root-type root))
                     nil))
            ((and runtime-p (or (eq effective :erased) erased-projection))
             (kernel-error
              :erased-value-used-at-runtime
              "erased value or field is used in a runtime projection"
              :span (core-projection-span term)
              :term term
              :id (mc-context-definition-id context)))
            (t
             (let* ((target-prefix
                      (append (list (mc-root-id root)) keys))
                    (matching
                      (remove-if-not
                       (lambda (leaf)
                         (mc-path-under-p (car leaf) target-prefix))
                       root-leaves))
                    (root-leaf
                      (find (list (mc-root-id root))
                            root-leaves
                            :key #'car :test #'equal))
                    (selected
                      (if root-leaf (adjoin root-leaf matching) matching))
                    (leaf-mult (mc-join-all (mapcar #'cdr selected)))
                    (usage (when runtime-p
                             (mc-consume-leaves-under
                              nil selected target-prefix
                              (core-projection-span term) context))))
               (values
                (cond
                  ((and (not (eq leaf-mult :default))
                        (not (eq actual :default)))
                   (mc-join leaf-mult actual))
                  ((not (eq leaf-mult :default)) leaf-mult)
                  ((and (not (eq effective :default))
                        (not (eq actual :default)))
                   (mc-join effective actual))
                  ((not (eq actual :default)) actual)
                  (t (if (eq effective :erased) :erased effective)))
                usage)))))
        (let* ((object-analysis
                 (multiple-value-list
                  (mc-analyze context (core-projection-object term)
                              runtime-p nil)))
               (object-usage (second object-analysis))
               (object-type (mc-type-for-term
                             context (core-projection-object term))))
          (multiple-value-bind (record field field-type)
              (mc-field-info object-type (core-projection-key term))
            (declare (ignore record))
            (unless field
              (return-from mc-analyze-projection
                (values :default object-usage)))
            (let ((field-mult (core-field-multiplicity field)))
              (when (and runtime-p (eq field-mult :erased))
                (kernel-error
                 :erased-value-used-at-runtime
                 "erased field is used in a runtime projection"
                 :span (core-projection-span term)
                 :term term
                 :id (mc-context-definition-id context)))
              (values
               (cond
                 ((not (eq field-mult :default)) field-mult)
                 (t (mc-semantic-outer-multiplicity field-type)))
               object-usage)))))))

;; Forward declaration for mutual recursion.
(declaim (ftype (function (t t t t) (values t t))
                mc-analyze))

(defun mc-analyze-lambda
    (context term runtime-p expected-type)
  (let* ((global-env (mc-context-global-env context))
         (expected
           (or (and expected-type
                    (handler-case
                        (force-semantic-value expected-type)
                      (core-eval-error () nil)))
               (handler-case
                   (infer-core-term global-env
                                    (mc-context-kernel context)
                                    term)
                 (core-type-error () nil)
                 (core-eval-error () nil))))
         (lambda-binders (core-lam-group-binders term))
         (pi-term (when (and expected (sem-pi-group-p expected))
                    (sem-pi-group-term expected)))
         (expected-binders
           (when pi-term (core-pi-group-binders pi-term))))
    (unless (and pi-term
                 (= (length lambda-binders) (length expected-binders)))
      (return-from mc-analyze-lambda
        (values :default nil)))
    (let ((cur context)
          (roots nil)
          (prior-values nil))
      (loop for binder in lambda-binders
            for index from 0
            do (let* ((domain
                        (handler-case
                            (instantiate-pi-domain expected prior-values)
                          (core-eval-error () nil)))
                      (mult (core-binder-multiplicity binder)))
                 (setf cur
                       (mc-context-extend
                        cur
                        (core-binder-name binder)
                        domain
                        mult
                        :span (or (core-binder-span binder)
                                  (core-lam-group-span term))))
                 (push (first (mc-context-roots cur)) roots)
                 (setf prior-values
                       (append prior-values
                               (list (make-sem-neutral-var
                                      (+ (mc-context-depth context) index)))))))
      (let* ((result-type
               (when pi-term
                 (handler-case
                     (instantiate-pi-result expected prior-values)
                   (core-eval-error () nil))))
             (result-mult
               (if pi-term
                   (let* ((declared
                            (core-pi-group-result-multiplicity
                             pi-term))
                          (outer (mc-required-result-multiplicity
                                  result-type)))
                     (mc-combine declared outer))
                   :default))
             (body-runtime-p
               (and runtime-p
                    (not (eq result-mult :erased))
                    (not (mc-erased-type-p result-type)))))
        (multiple-value-bind (body-actual body-usage)
            (mc-analyze cur (core-lam-group-body term)
                        body-runtime-p result-type)
          (mc-check-compatible
           body-actual result-mult
           (core-lam-group-body term)
           "function result" context)
          (let* ((local-roots (reverse roots))
                 (remaining
                   (mc-usage-strip-roots body-usage local-roots)))
            (mc-check-roots local-roots body-usage context)
            (values
             (mc-usage-join-multiplicity remaining)
             remaining)))))))

(defun mc-analyze-application
    (context term runtime-p expected-type)
  (declare (ignore expected-type))
  (let* ((function-term (core-app-group-function term))
         (arguments (core-app-group-arguments term))
         (function-type (mc-type-for-term context function-term)))
    (unless (and function-type (sem-pi-group-p function-type))
      (multiple-value-bind (fa fu)
          (mc-analyze context function-term runtime-p nil)
        (declare (ignore fa))
        (let ((usage fu))
          (dolist (argument arguments)
            (multiple-value-bind (aa au)
                (mc-analyze context argument runtime-p nil)
              (declare (ignore aa))
              (setf usage (mc-usage-merge-sequential usage au context))))
          (return-from mc-analyze-application
            (values :default usage)))))
    (let* ((pi-term (sem-pi-group-term function-type))
           (binders (core-pi-group-binders pi-term))
           (prior-values nil)
           (usage nil)
           (result-type nil))
      (multiple-value-bind (function-actual function-usage)
          (mc-analyze context function-term runtime-p function-type)
        (declare (ignore function-actual))
        (setf usage (mc-usage-merge-sequential usage function-usage context)))
      (loop for binder in binders
            for argument in arguments
            do (let* ((domain
                        (instantiate-pi-domain function-type prior-values))
                      (binder-mult (core-binder-multiplicity binder))
                      (required
                        (if (eq binder-mult :erased)
                            :erased
                            (mc-combine
                             binder-mult
                             (mc-required-result-multiplicity domain))))
                      (argument-runtime-p
                        (and runtime-p (not (eq required :erased)))))
                 (multiple-value-bind (arg-actual arg-usage)
                     (let ((*mc-prefix-usage*
                             (if *mc-hole-snapshots*
                                 (mc-usage-merge-sequential
                                  *mc-prefix-usage* usage context)
                                 *mc-prefix-usage*)))
                       (mc-analyze context argument
                                   argument-runtime-p domain))
                   (when runtime-p
                     (mc-check-compatible
                      arg-actual required argument
                      (format nil "argument for ~A"
                              (core-binder-name binder)) context))
                   (setf usage
                         (mc-usage-merge-sequential usage arg-usage context)))
                 (setf prior-values
                       (append prior-values
                               (list (make-sem-neutral-var
                                      (+ (mc-context-depth context)
                                         (length prior-values))))))))
      (setf result-type
            (instantiate-pi-result function-type prior-values))
      (let* ((effective-result
               (core-pi-group-result-multiplicity pi-term))
             (result-mult
               (if (not (eq effective-result :default))
                   effective-result
                   (mc-required-result-multiplicity result-type)))
             (actual (if (eq result-mult :erased)
                         :default
                         result-mult)))
        (values actual usage)))))

(defun mc-record-type-from-term (context term expected-type)
  (let ((expected
          (and expected-type
               (handler-case (force-semantic-value expected-type)
                 (core-eval-error () nil)))))
    (if (and expected (sem-record-type-p expected))
        expected
        (let ((type (or expected (mc-type-for-term context term))))
          (handler-case
              (let ((forced (force-semantic-value type)))
                (if (sem-record-type-p forced)
                    forced
                    (let ((unwrapped
                            (unwrap-semantic-newtype
                             (unwrap-semantic-multiplicity forced))))
                      (and (sem-record-type-p unwrapped) unwrapped))))
            (core-eval-error () nil))))))

(defun mc-analyze-record
    (context term runtime-p expected-type)
  (let* ((record-type
           (mc-record-type-from-term context term expected-type))
         (fields (when record-type
                   (core-record-type-fields
                    (sem-record-type-term record-type))))
         (entries (core-record-value-entries term))
         (usage nil)
         (actuals nil))
    (if (null fields)
        (values (if runtime-p :default :erased) nil)
        (progn
          (loop for field in fields
                for entry in entries
                for index from 0
                do (let* ((field-mult
                            (core-field-multiplicity field))
                          (field-type
                            (handler-case
                                (mc-record-field-type record-type index)
                              (core-eval-error () nil)))
                          (field-required
                            (if (eq field-mult :erased)
                                :erased
                                (mc-combine
                                 field-mult
                                 (mc-required-result-multiplicity
                                  field-type))))
                          (entry-runtime-p
                            (and runtime-p
                                 (not (eq field-required :erased))
                                 (not (mc-erased-type-p field-type)))))
                     (multiple-value-bind (entry-actual entry-usage)
                         (let ((*mc-prefix-usage*
                                 (if *mc-hole-snapshots*
                                     (mc-usage-merge-sequential
                                      *mc-prefix-usage* usage context)
                                     *mc-prefix-usage*)))
                           (mc-analyze context
                                       (core-record-entry-value entry)
                                       entry-runtime-p field-type))
                       (when runtime-p
                         (mc-check-compatible
                          entry-actual field-required
                          (core-record-entry-value entry)
                          (format nil "field ~A"
                                  (core-record-entry-name entry)) context))
                       (setf usage
                             (mc-usage-merge-sequential usage entry-usage context))
                       (when (and runtime-p
                                  (not (eq field-mult :erased))
                                  (not (eq entry-actual :erased)))
                         (push entry-actual actuals)))))
          (values
           (if runtime-p
               (mc-combine
                (mc-join-all actuals)
                (mc-semantic-outer-multiplicity
                 (or expected-type record-type)))
               :erased)
           usage)))))

(defun mc-analyze-constructor
    (context term runtime-p expected-type)
  (declare (ignore expected-type))
  (let* ((global-env (mc-context-global-env context))
         (owner-term (core-constructor-owner term))
         (owner-value
           (handler-case
               (kernel-resolve-choice-value
                global-env
                (kernel-evaluate-type global-env
                                      (mc-context-kernel context)
                                      owner-term))
             (core-eval-error () nil)))
         (spec (when owner-value
                 (find-choice-constructor-spec-by-key
                  owner-value
                  (core-constructor-name term)
                  (core-constructor-unique-id term)))))
    (if (null spec)
        (values (if runtime-p :default :erased) nil)
        (let* ((payload-types
                 (eval-choice-payload-types owner-value spec))
               (arguments (core-constructor-arguments term))
               (usage nil)
               (actuals nil))
          (loop for argument in arguments
                for payload-type in payload-types
                for index from 0
                do (let* ((payload-mult
                            (effective-constructor-payload-multiplicity
                             payload-type
                             (core-constructor-payload-multiplicity
                              spec index)))
                          (universe-p
                            (handler-case
                                (sem-universe-p
                                 (force-semantic-value payload-type))
                              (core-eval-error () nil)))
                          (effective
                            (if (or universe-p
                                    (eq payload-mult :erased))
                                :erased
                                (mc-combine
                                 payload-mult
                                 (mc-semantic-outer-multiplicity
                                  payload-type))))
                          (argument-runtime-p
                            (and runtime-p
                                 (not (eq effective :erased)))))
                     (multiple-value-bind (arg-actual arg-usage)
                         (let ((*mc-prefix-usage*
                                 (if *mc-hole-snapshots*
                                     (mc-usage-merge-sequential
                                      *mc-prefix-usage* usage context)
                                     *mc-prefix-usage*)))
                           (mc-analyze context argument
                                       argument-runtime-p payload-type))
                       (when runtime-p
                         (mc-check-compatible
                          arg-actual effective argument
                          (format nil "payload for constructor ~A"
                                  (core-constructor-name term)) context))
                       (setf usage (mc-usage-merge-sequential
                                    usage arg-usage context))
                       (when (and runtime-p
                                  (not (eq effective :erased))
                                  (not (eq arg-actual :erased)))
                         (push arg-actual actuals)))))
          (values (mc-join-all actuals)
                  usage)))))

(defun mc-analyze-let
    (context term runtime-p expected-type)
  (let* ((binder (core-let-binder term))
         (binder-type (mc-eval-binder-type context binder))
         (binder-mult (core-binder-multiplicity binder))
         (required
           (if (eq binder-mult :erased)
               :erased
               (mc-combine binder-mult
                           (mc-semantic-outer-multiplicity binder-type))))
         (value-runtime-p
           (and runtime-p (not (eq required :erased))))
         (value-term (core-let-value term)))
    (multiple-value-bind (value-actual value-usage)
        (mc-analyze context value-term value-runtime-p binder-type)
      (when runtime-p
        (let ((type-leaf-join
                (mc-join-all
                 (mapcar #'cdr
                         (mc-type-leaves
                          binder-type '(0) :default
                          (make-hash-table :test #'equal) 0)))))
          (unless (multiplicity-compatible-p value-actual required)
            (unless (and (eq required :default)
                         (multiplicity-compatible-p
                          value-actual type-leaf-join))
              (mc-check-compatible value-actual required value-term
                                   "let value" context)))))
      (let* ((inner
               (mc-context-extend
                context
                (core-binder-name binder)
                binder-type
                binder-mult
                :span (core-binder-span binder)))
             (root (first (mc-context-roots inner))))
        (multiple-value-bind (body-actual body-usage)
            (let ((*mc-prefix-usage*
                    (if *mc-hole-snapshots*
                        (mc-usage-merge-sequential
                         *mc-prefix-usage* value-usage context)
                        *mc-prefix-usage*)))
              (mc-analyze inner (core-let-body term)
                          runtime-p expected-type))
          (when runtime-p
            (mc-check-roots (list root) body-usage context))
          (let* ((remaining
                   (mc-usage-strip-roots body-usage (list root)))
                 (usage
                   (mc-usage-merge-sequential value-usage remaining context)))
            (values body-actual usage)))))))

(defun mc-var-occasion-usage (root term runtime-p context)
  (if (not runtime-p)
      nil
      (mc-consume-leaves-under
       nil
       (mc-root-leaves root)
       (list (mc-root-id root))
       (core-var-span term) context)))

(defun mc-global-occasion-usage (id term runtime-p context)
  (if (not runtime-p)
      nil
      (multiple-value-bind (leaves type)
          (mc-global-leaves (mc-context-global-env context) id)
        (declare (ignore type))
        (mc-consume-leaves-under
         nil leaves (list (list :global id))
         (core-global-span term) context))))

(defun mc-analyze-case
    (context term runtime-p expected-type)
  (let* ((scrutinee-term (core-case-scrutinee term))
         (scrutinee-runtime-p
           (and runtime-p (not (null (core-case-alternatives term))))))
    (multiple-value-bind (scrutinee-actual scrutinee-usage)
        (mc-analyze context scrutinee-term scrutinee-runtime-p nil)
      (declare (ignore scrutinee-actual))
      (let* ((branch-maps nil)
             (branch-actuals nil))
        (dolist (alternative (core-case-alternatives term))
          (unless (core-case-alternative-impossible-p alternative)
            (let* ((binders (core-case-alternative-binders alternative))
                   (branch-context context)
                   (branch-roots nil))
              (dolist (ibinder (core-case-alternative-index-binders alternative))
                (let* ((ib-type (mc-eval-binder-type branch-context ibinder)))
                  (setf branch-context
                        (mc-context-extend
                         branch-context
                         (core-binder-name ibinder)
                         ib-type :erased
                         :span (core-binder-span ibinder)))))
              (dolist (binder binders)
                (let* ((binder-type
                          (mc-eval-binder-type branch-context binder))
                       (mult (core-binder-multiplicity binder)))
                  (setf branch-context
                        (mc-context-extend
                         branch-context
                         (core-binder-name binder)
                         binder-type
                         mult
                         :span (or (core-binder-span binder)
                                   (core-case-alternative-span alternative))))
                  (push (first (mc-context-roots branch-context))
                        branch-roots)))
              (let* ((result-term (core-case-result-type term))
                     (branch-expected
                       (or expected-type
                           (when result-term
                             (handler-case
                                 (kernel-evaluate-type
                                  (mc-context-global-env context)
                                  (mc-context-kernel branch-context)
                                  result-term)
                               (core-eval-error () nil)))))
                     (body-term (core-case-alternative-body alternative)))
                (when body-term
                  (multiple-value-bind (body-actual body-usage)
                      (let ((*mc-prefix-usage*
                              (if *mc-hole-snapshots*
                                  (mc-usage-merge-sequential
                                   *mc-prefix-usage* scrutinee-usage context)
                                  *mc-prefix-usage*)))
                        (mc-analyze branch-context body-term
                                    runtime-p branch-expected))
                    (let ((roots (reverse branch-roots)))
                      (when runtime-p
                        (mc-check-roots roots body-usage context))
                      (let ((remaining
                              (mc-usage-strip-roots
                               body-usage roots)))
                        (push remaining branch-maps)
                        (push body-actual branch-actuals)))))))))
        (let* ((merged-branches
                 (mc-usage-merge-branches
                  (nreverse branch-maps)))
               (usage
                 (mc-usage-merge-sequential
                  scrutinee-usage merged-branches context))
               (actual (mc-join-all branch-actuals)))
          (values actual usage))))))

(defun mc-analyze-rec-group
    (context term runtime-p expected-type)
  (declare (ignore expected-type))
  (let* ((entries (core-rec-group-entries term))
         (cur context)
         (roots nil))
    (dolist (entry entries)
      (let ((type-value
              (handler-case
                  (kernel-evaluate-type (mc-context-global-env context)
                                        (mc-context-kernel cur)
                                        (core-rec-entry-type entry))
                (core-eval-error () nil))))
        (setf cur
              (mc-context-extend
               cur (core-rec-entry-name entry)
               type-value :default
               :span (core-rec-entry-span entry)))
        (push (first (mc-context-roots cur)) roots)))
    (let ((usage nil)
          (actuals nil))
      (dolist (entry entries)
        (let ((entry-type
                (handler-case
                    (kernel-evaluate-type (mc-context-global-env context)
                                          (mc-context-kernel cur)
                                          (core-rec-entry-type entry))
                  (core-eval-error () nil))))
          (multiple-value-bind (entry-actual entry-usage)
              (mc-analyze cur (core-rec-entry-body entry)
                          runtime-p entry-type)
            (setf usage
                  (mc-usage-merge-sequential usage entry-usage context))
            (push (if (eq entry-actual :erased)
                      :default
                      entry-actual)
                  actuals))))
      (let* ((local-roots (nreverse roots))
             (remaining (mc-usage-strip-roots usage local-roots)))
        (values (mc-join-all actuals)
                remaining)))))

(defun mc-analyze-rewrite (context term runtime-p expected-type)
  (let ((proof-term (core-rewrite-proof term))
        (motive-term (core-rewrite-motive term))
        (value-term (core-rewrite-value term)))
    (mc-analyze context proof-term nil nil)
    (mc-analyze context motive-term nil nil)
    (mc-analyze context value-term runtime-p expected-type)))

(defun mc-analyze-wf-rec (context term runtime-p)
  (mc-analyze context (core-wf-rec-evidence term) nil nil)
  (multiple-value-bind (step-actual step-usage)
      (mc-analyze context (core-wf-rec-step term) runtime-p nil)
    (declare (ignore step-actual))
    (let* ((global-env (mc-context-global-env context))
           (step-type (handler-case
                          (force-semantic-value
                           (infer-core-term global-env
                                            (mc-context-kernel context)
                                            (core-wf-rec-step term)))
                        (error () nil)))
           (step-binders (when (sem-pi-group-p step-type)
                           (core-pi-group-binders (sem-pi-group-term step-type))))
           (usage step-usage))
      (loop for index-term in (core-wf-rec-indices term)
            for idx from 0
            for binder = (and step-binders (nth idx step-binders))
            for idx-runtime-p = (and runtime-p
                                     (not (and binder
                                               (eq (core-binder-multiplicity binder)
                                                   :erased))))
            do (multiple-value-bind (index-actual index-usage)
                   (mc-analyze context index-term idx-runtime-p nil)
                 (declare (ignore index-actual))
                 (setf usage (mc-usage-merge-sequential usage index-usage context))))
      (values :default usage))))

(defun mc-analyze (context term runtime-p expected-type)
  (etypecase term
    (core-var
     (let* ((root (mc-context-root-at
                   context (core-var-index term) term))
            (effective (mc-root-multiplicity root))
            (actual (mc-var-actual-multiplicity root
                                                (mc-root-type root))))
       (when (and runtime-p (eq effective :erased) (not *mc-hole-snapshots*))
         (kernel-error
          :erased-value-used-at-runtime
          "erased variable is used at runtime"
          :span (core-var-span term)
          :term term
          :id (mc-context-definition-id context)))
       (when (and runtime-p
                  (not (eq effective :erased))
                  (mc-erased-type-p (mc-root-type root))
                  (not *mc-hole-snapshots*))
         (kernel-error
          :erased-value-used-at-runtime
          "proof or type value is used at runtime"
          :span (core-var-span term)
          :term term
          :id (mc-context-definition-id context)))
       (values actual
               (mc-var-occasion-usage root term runtime-p context))))
    (core-global
     (let* ((id (core-global-id term))
            (usage (mc-global-occasion-usage id term runtime-p context)))
       (values
        (multiple-value-bind (leaves type)
            (mc-global-leaves (mc-context-global-env context) id)
          (mc-global-actual-multiplicity type leaves))
        usage)))
    (core-literal
     (values :default nil))
    (core-pi-group
     (values :erased nil))
    (core-lam-group
     (mc-analyze-lambda context term runtime-p expected-type))
    (core-app-group
     (mc-analyze-application context term runtime-p expected-type))
    (core-record-type
     (values :erased nil))
    (core-record-value
     (mc-analyze-record context term runtime-p expected-type))
    (core-projection
     (mc-analyze-projection context term runtime-p expected-type))
    (core-let
     (mc-analyze-let context term runtime-p expected-type))
    (core-constructor-spec
     (values :erased nil))
    (core-choice
     (values :erased nil))
    (core-constructor
     (mc-analyze-constructor context term runtime-p expected-type))
    (core-case-alternative
     (values :erased nil))
    (core-case
     (mc-analyze-case context term runtime-p expected-type))
    (core-rec-entry
     (values :erased nil))
    (core-rec-group
     (mc-analyze-rec-group context term runtime-p expected-type))
    (core-meta
     (when (and *mc-hole-snapshots*
                (core-meta-cell term)
                (eq (meta-cell-reason (core-meta-cell term)) :typed-hole))
       (setf (gethash (meta-cell-id (core-meta-cell term)) *mc-hole-snapshots*)
             (mc-hole-root-usage-statuses (mc-context-roots context)
                                          *mc-prefix-usage*)))
     (values (if runtime-p :default :erased) nil))
    (core-newtype
     (values :erased nil))
    (core-coerce
     (mc-analyze context (core-coerce-term term)
                 runtime-p expected-type))
    (core-multiplicity
     (values :erased nil))
    (core-refl
     (values :default nil))
    (core-rewrite
     (mc-analyze-rewrite context term runtime-p expected-type))
    (core-acc
     (values :erased nil))
    (core-acc-intro
     (values :default nil))
    (core-wf-rec
     (mc-analyze-wf-rec context term runtime-p))
    (core-universe
     (values :erased nil))))

(defun check-core-definition-multiplicity (global-env definition)
  (let* ((kind (core-definition-kind definition))
         (id (core-definition-id definition)))
    (when (member kind '(:inductive :nominal :oracle))
      (return-from check-core-definition-multiplicity definition))
    (let* ((signature (core-definition-signature definition))
           (body (core-definition-body definition))
           (declared-type
             (handler-case (eval-core signature nil global-env)
               (core-eval-error () nil)))
           (value-mult (core-definition-value-multiplicity definition))
           (required (mc-combine
                      value-mult
                      (mc-required-result-multiplicity declared-type)))
           (runtime-p
             (and (not (eq value-mult :erased))
                  (not (eq required :erased))
                  (not (mc-erased-type-p declared-type))))
           (session (make-mc-session
                     :global-env global-env
                     :definition-id id
                     :root-counter 0))
           (context (new-mc-context session)))
      (when (and body declared-type)
        (multiple-value-bind (actual usage)
            (mc-analyze context body runtime-p declared-type)
          (declare (ignore usage))
          (when runtime-p
            (mc-check-compatible
             actual required body
             "definition body" context))))
      definition)))

(defun mc-hole-root-usage-statuses (roots prefix-usage)
  "Compute (:consumed | :must-use | :available) for each root in ROOTS given PREFIX-USAGE."
  (loop for root in roots
        collect
        (let ((leaves (mc-root-leaves root))
              (consumed-p nil)
              (linear-p nil))
          (dolist (leaf leaves)
            (let ((path (car leaf))
                  (mult (cdr leaf)))
              (when (eq mult :linear)
                (setf linear-p t))
              (when (and (member mult '(:affine :linear) :test #'eq)
                         (mc-usage-find prefix-usage path))
                (setf consumed-p t))))
          (cond
            (consumed-p :consumed)
            (linear-p :must-use)
            (t :available)))))

(defun analyze-definition-hole-usage (global-env definition)
  "Run a non-throwing multiplicity pass over DEFINITION to capture per-binding usage
statuses (:consumed, :must-use, :available) at every :typed-hole meta."
  (let ((*mc-hole-snapshots* (make-hash-table :test #'eql))
        (*mc-prefix-usage* nil))
    (when (and definition (core-definition-body definition))
      (handler-case
          (let* ((signature (core-definition-signature definition))
                 (body (core-definition-body definition))
                 (declared-type
                   (when signature
                     (handler-case (eval-core signature nil global-env)
                       (core-eval-error () nil))))
                 (value-mult (core-definition-value-multiplicity definition))
                 (required (mc-combine
                            value-mult
                            (mc-required-result-multiplicity declared-type)))
                 (runtime-p
                   (and (not (eq value-mult :erased))
                        (not (eq required :erased))
                        (not (mc-erased-type-p declared-type))))
                 (session (make-mc-session
                           :global-env global-env
                           :definition-id (core-definition-id definition)
                           :root-counter 0))
                 (context (new-mc-context session)))
            (mc-analyze context body runtime-p declared-type))
        (error () nil)))
    *mc-hole-snapshots*))
