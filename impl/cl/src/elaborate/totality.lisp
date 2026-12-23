(in-package #:castam)

(defstruct total-frame
  relations
  call-target
  acc-below-p
  constructor)

(defstruct total-node
  key
  arity
  binders
  inner
  coverage-ok
  initial-outer-frames)

(defstruct totality-context
  nodes
  (edges nil)
  global-env
  current-node
  failure
  definition-id)

(defun total-record-failure (tctx &rest details)
  (unless (totality-context-failure tctx)
    (setf (totality-context-failure tctx) details))
  nil)

(defun total-relation-better-p (candidate current)
  (cond
    ((eq candidate :less) (not (eq current :less)))
    ((eq candidate :leq) (eq current :unknown))
    (t nil)))

(defun total-relations-merge (left right)
  (let ((result nil))
    (dolist (entry left)
      (let ((existing (assoc (car entry) result)))
        (if existing
            (when (total-relation-better-p (cdr entry) (cdr existing))
              (setf (cdr existing) (cdr entry)))
            (push (cons (car entry) (cdr entry)) result))))
    (dolist (entry right result)
      (let ((existing (assoc (car entry) result)))
        (if existing
            (when (total-relation-better-p (cdr entry) (cdr existing))
              (setf (cdr existing) (cdr entry)))
            (push (cons (car entry) (cdr entry)) result))))))

(defun total-flatten-application (term)
  (if (core-app-group-p term)
      (multiple-value-bind (head arguments)
          (total-flatten-application (core-app-group-function term))
        (values head (append arguments (core-app-group-arguments term))))
      (values term nil)))

(defun total-term-relations (term stack)
  (cond
    ((core-var-p term)
     (let* ((index (core-var-index term))
            (frame (nth index stack)))
       (when frame
         (total-frame-relations frame))))
    ((core-coerce-p term)
     (total-term-relations (core-coerce-term term) stack))
    ((core-app-group-p term)
     (multiple-value-bind (head arguments)
         (total-flatten-application term)
       (declare (ignore arguments))
       (let ((frame (and (core-var-p head)
                         (nth (core-var-index head) stack))))
         (when (and frame (total-frame-acc-below-p frame))
           (total-frame-relations frame)))))
    (t nil)))

(defun total-constructor-spec-key (spec)
  (format nil "~A~A"
          (or (core-constructor-spec-name spec) "")
          (or (core-constructor-spec-unique-id spec) "")))

(defun total-call-target (term stack)
  (cond
    ((core-coerce-p term)
     (total-call-target (core-coerce-term term) stack))
    ((core-global-p term)
     (values (core-global-id term) :global))
    ((core-var-p term)
     (let ((frame (nth (core-var-index term) stack)))
       (when (and frame (total-frame-call-target frame))
         (values (total-frame-call-target frame) :internal))))
    ((core-app-group-p term)
     (total-call-target (core-app-group-function term) stack))
    (t (values nil nil))))

(defun total-term-acc-below-p (term stack)
  (cond
    ((core-var-p term)
     (let ((frame (nth (core-var-index term) stack)))
       (and frame (total-frame-acc-below-p frame))))
    ((core-coerce-p term)
     (total-term-acc-below-p (core-coerce-term term) stack))
    (t nil)))

(defun total-term-constructor-contexts (term stack)
  (cond
    ((core-var-p term)
     (let ((frame (nth (core-var-index term) stack)))
       (when (and frame (total-frame-constructor frame))
         (list (total-frame-constructor frame)))))
    ((core-coerce-p term)
     (total-term-constructor-contexts (core-coerce-term term) stack))
    ((core-constructor-p term)
     (list (core-constructor-name term)))
    ((core-app-group-p term)
     (multiple-value-bind (head arguments)
         (total-flatten-application term)
       (declare (ignore arguments))
       (cond
         ((core-constructor-p head)
          (list (core-constructor-name head)))
         ((core-var-p head)
          (let ((frame (nth (core-var-index head) stack)))
            (when (and frame (total-frame-constructor frame))
              (list (total-frame-constructor frame)))))
         (t nil))))
    (t nil)))

(defun total-check-external-global (tctx id &optional span)
  (let ((definition (lookup-core-definition (totality-context-global-env tctx) id))
        (caller (and (totality-context-current-node tctx)
                     (total-node-key (totality-context-current-node tctx)))))
    (cond
      ((null definition)
       (total-record-failure
        tctx
        :reason :unknown-global :caller caller :callee id
        :call-span span))
      ((not (core-definition-pure-p definition))
       (total-record-failure
        tctx
        :reason :impure-call :caller caller :callee id
        :call-span span))
      ((not (core-definition-total-p definition))
       (total-record-failure
        tctx
        :reason :external-non-total :caller caller :callee id
        :call-span span))
      (t nil))))

(defun total-argument-contexts (args stack)
  (mapcar (lambda (argument)
            (remove-duplicates
             (total-term-constructor-contexts argument stack)
             :test #'string=))
          args))

(defun total-make-matrix (tctx node args stack)
  (let* ((target (gethash node (totality-context-nodes tctx)))
         (arity (if target (total-node-arity target) (length args)))
         (caller-arity (total-node-arity (totality-context-current-node tctx)))
         (rows nil))
    (dotimes (index arity)
      (let* ((argument (nth index args))
             (relations (when argument
                          (total-term-relations argument stack)))
             (row
               (loop for param below caller-arity
                     collect (let ((entry (assoc param relations)))
                               (if entry (cdr entry) :unknown)))))
        (push row rows)))
    (nreverse rows)))

(defun total-record-call (tctx target-key args stack &optional span)
  (let ((callee (gethash target-key (totality-context-nodes tctx))))
    (if (not callee)
        (total-check-external-global tctx target-key span)
        (let ((matrix (total-make-matrix tctx target-key args stack))
              (contexts (total-argument-contexts args stack)))
          (push (list (total-node-key (totality-context-current-node tctx))
                      target-key
                      matrix
                      span
                      contexts)
                (totality-context-edges tctx))))))

(defun total-walk-binder-list (tctx binders stack)
  (let ((current stack))
    (dolist (binder binders)
      (total-walk-term tctx (core-binder-type binder) current)
      (push (make-total-frame :relations nil :call-target nil) current))
    current))

(defun total-walk-pi-group (tctx term stack)
  (let ((current stack))
    (dolist (binder (core-pi-group-binders term))
      (total-walk-term tctx (core-binder-type binder) current)
      (push (make-total-frame :relations nil :call-target nil) current))
    (total-walk-term tctx (core-pi-group-result term) current)))

(defun total-walk-let (tctx term stack)
  (let* ((value (core-let-value term))
         (relations (total-term-relations value stack))
         (acc-below-p (total-term-acc-below-p value stack))
         (target (multiple-value-bind (key kind)
                     (total-call-target value stack)
                   (declare (ignore kind))
                   key)))
    (total-walk-term tctx value stack)
    (let ((frame (make-total-frame :relations relations
                                   :call-target target
                                   :acc-below-p acc-below-p)))
      (total-walk-term tctx (core-let-body term) (cons frame stack)))))

(defun total-walk-case (tctx term stack)
  (total-walk-term tctx (core-case-scrutinee term) stack)
  (total-walk-term tctx (core-case-scrutinee-type term) stack)
  (total-walk-term tctx (core-case-result-type term) stack)
  (when (core-case-motive term)
    (total-walk-term tctx (core-case-motive term) stack))
  (let* ((relations (total-term-relations (core-case-scrutinee term) stack))
         (strict-relations
           (mapcar (lambda (entry)
                     (cons (car entry) :less))
                   relations))
         (acc-scrutinee-p
           (core-acc-p (core-case-scrutinee-type term))))
    (dolist (alternative (core-case-alternatives term))
      (unless (core-case-alternative-impossible-p alternative)
        (let ((current stack))
          (dolist (binder (core-case-alternative-index-binders alternative))
            (total-walk-term tctx (core-binder-type binder) current)
            (push (make-total-frame
                   :relations nil
                   :call-target nil
                   :acc-below-p nil)
                  current))
          (dolist (binder (core-case-alternative-binders alternative))
            (total-walk-term tctx (core-binder-type binder) current)
            (push (make-total-frame
                   :relations strict-relations
                   :call-target nil
                   :acc-below-p acc-scrutinee-p
                   :constructor
                   (core-case-alternative-constructor-name alternative))
                  current))
          (when (core-case-alternative-body alternative)
            (total-walk-term
             tctx (core-case-alternative-body alternative) current)))))))

(defun total-walk-choice (tctx term stack)
  (dolist (spec (core-choice-constructors term))
    (dolist (payload (core-constructor-spec-payload-types spec))
      (total-walk-term tctx payload stack))))

(defun total-walk-record-type (tctx term stack)
  (let ((current stack))
    (dolist (field (core-record-type-fields term))
      (total-walk-term tctx (core-field-type field) current)
      (push (make-total-frame :relations nil :call-target nil) current))))

(defun total-walk-rec-group (tctx term stack)
  (let* ((entries (core-rec-group-entries term))
         (group-frames
           (loop for entry in entries
                 for key = (format nil "~A#~A"
                                   (or (totality-context-definition-id tctx) "group")
                                   (core-rec-entry-name entry))
                 collect (make-total-frame
                          :relations nil
                          :call-target key)))
         (outer (append (reverse group-frames) stack)))
    (dolist (entry entries)
      (total-walk-term tctx (core-rec-entry-type entry) stack)
      (let* ((value (total-flatten-lambda (core-rec-entry-body entry)))
             (binders (first value))
             (inner (rest value))
             (param-frames
               (total-parameter-frames binders)))
        (total-walk-term tctx inner (append param-frames outer))))))

(defun total-walk-term (tctx term stack)
  (etypecase term
    (core-var nil)
    (core-global
     (let ((id (core-global-id term)))
       (if (gethash id (totality-context-nodes tctx))
           (when (or (null (totality-context-current-node tctx))
                     (string= id (total-node-key (totality-context-current-node tctx))))
             (total-record-failure
              tctx
              :reason :unapplied-recursion
              :caller (and (totality-context-current-node tctx)
                           (total-node-key (totality-context-current-node tctx)))
              :callee id
              :call-span (core-global-span term)))
           (total-check-external-global
            tctx id (core-global-span term)))))
    (core-universe
     (total-walk-term tctx (core-universe-level term) stack))
    (core-literal nil)
    (core-meta nil)
    (core-pi-group
     (total-walk-pi-group tctx term stack))
    (core-lam-group
     (let ((current (total-walk-binder-list
                     tctx (core-lam-group-binders term) stack)))
       (total-walk-term tctx (core-lam-group-body term) current)))
    (core-app-group
     (multiple-value-bind (function arguments)
         (total-flatten-application term)
       (multiple-value-bind (target kind)
           (total-call-target function stack)
         (declare (ignore kind))
         (if target
             (progn
               (dolist (argument arguments)
                 (total-walk-term tctx argument stack))
               (total-record-call
                tctx target arguments stack (core-app-group-span term)))
             (progn
               (total-walk-term tctx function stack)
               (dolist (argument arguments)
                 (total-walk-term tctx argument stack)))))))
    (core-record-type
     (total-walk-record-type tctx term stack))
    (core-record-value
     (dolist (entry (core-record-value-entries term))
       (total-walk-term tctx (core-record-entry-value entry) stack)))
    (core-projection
     (total-walk-term tctx (core-projection-object term) stack))
    (core-let
     (total-walk-let tctx term stack))
    (core-choice
     (total-walk-choice tctx term stack))
    (core-constructor-spec
     (dolist (payload (core-constructor-spec-payload-types term))
       (total-walk-term tctx payload stack)))
    (core-constructor
     (total-walk-term tctx (core-constructor-owner term) stack)
     (dolist (argument (core-constructor-arguments term))
       (total-walk-term tctx argument stack)))
    (core-case-alternative
     (when (core-case-alternative-body term)
       (total-walk-term tctx (core-case-alternative-body term) stack)))
    (core-case
     (total-walk-case tctx term stack))
    (core-rec-entry
     (total-walk-term tctx (core-rec-entry-type term) stack)
     (total-walk-term tctx (core-rec-entry-body term) stack))
    (core-rec-group
     (total-walk-rec-group tctx term stack))
    (core-newtype
     (total-walk-term tctx (core-newtype-underlying term) stack))
    (core-coerce
     (total-walk-term tctx (core-coerce-term term) stack)
     (total-walk-term tctx (core-coerce-type term) stack))
    (core-multiplicity
     (total-walk-term tctx (core-multiplicity-type term) stack))
    (core-refl
     (total-walk-term tctx (core-refl-type term) stack)
     (total-walk-term tctx (core-refl-value term) stack))
    (core-rewrite
     (total-walk-term tctx (core-rewrite-motive term) stack)
     (total-walk-term tctx (core-rewrite-proof term) stack)
     (total-walk-term tctx (core-rewrite-value term) stack))
    (core-acc
     (dolist (type-term (core-acc-types term))
       (total-walk-term tctx type-term stack))
     (total-walk-term tctx (core-acc-relation term) stack)
     (dolist (index-term (core-acc-indices term))
       (total-walk-term tctx index-term stack)))
    (core-acc-intro
     (dolist (type-term (core-acc-intro-types term))
       (total-walk-term tctx type-term stack))
     (total-walk-term tctx (core-acc-intro-relation term) stack)
     (dolist (index-term (core-acc-intro-indices term))
       (total-walk-term tctx index-term stack))
     (total-walk-term tctx (core-acc-intro-below term) stack))
    (core-wf-rec
     (total-walk-term tctx (core-wf-rec-evidence term) stack)
     (total-walk-term tctx (core-wf-rec-step term) stack)
     (dolist (index-term (core-wf-rec-indices term))
       (total-walk-term tctx index-term stack)))))

(defun total-flatten-lambda (term)
  (let ((binders nil)
        (current term))
    (loop while (core-lam-group-p current)
          do (setf binders
                   (append binders (core-lam-group-binders current))
                   current (core-lam-group-body current)))
    (cons binders current)))

(defun total-parameter-frames (binders)
  (let ((indexed
          (loop for binder in binders
                for position from 0
                collect (cons binder position))))
    (mapcar (lambda (entry)
              (make-total-frame
               :relations (list (cons (cdr entry) :leq))
               :call-target nil))
            (reverse indexed))))

(defun total-rel-compose (later earlier)
  (cond
    ((or (eq later :unknown) (eq earlier :unknown)) :unknown)
    ((or (eq later :less) (eq earlier :less)) :less)
    (t :leq)))

(defun total-matrix-compose (later earlier)
  (let* ((mid-arity (length earlier))
         (source-arity (if (and earlier (first earlier))
                           (length (first earlier))
                           0)))
    (loop for later-row in later
          collect
          (loop for source-index from 0 below source-arity
                collect
                (let ((best :unknown))
                  (loop for mid-index from 0 below mid-arity
                        do (let ((result
                                   (total-rel-compose
                                    (nth mid-index later-row)
                                    (nth source-index
                                         (nth mid-index earlier)))))
                             (when (total-relation-better-p result best)
                               (setf best result))))
                  best)))))

(defun total-matrix-strict-p (matrix)
  (some (lambda (row)
          (some (lambda (relation)
                  (eq relation :less))
                row))
        matrix))

(defun total-matrix-size (matrix)
  (reduce #'+ (mapcar #'length matrix) :initial-value 0))

(defun total-size-change-ok-p (edges scc-keys)
  (let ((matrices nil)
        (too-many nil)
        (converged nil))
    (dolist (edge edges)
      (when (and (member (first edge) scc-keys :test #'string=)
                 (member (second edge) scc-keys :test #'string=))
        (pushnew (list (first edge) (second edge) (third edge))
                 matrices :test #'equal)))
    (block closure
      (loop
        for changed = nil
        for iteration from 0 below 100
        do (progn
             (when (> (length matrices) 800)
               (setf too-many t)
               (return-from closure nil))
             (let ((snapshot (copy-list matrices)))
               (dolist (first snapshot)
                 (dolist (second snapshot)
                   (when (string= (second first) (first second))
                     (let ((composed
                             (list (first first)
                                   (second second)
                                   (total-matrix-compose
                                    (third second)
                                    (third first)))))
                       (unless (member composed matrices :test #'equal)
                         (push composed matrices)
                         (setf changed t)))))))
             (unless changed
               (setf converged t)
               (return))))
      (when (and (not too-many) (not converged))
        (setf too-many t)))
    (if too-many
        (values nil (list :reason :size-change-limit
                          :scc (copy-list scc-keys)))
        (progn
          (dolist (matrix matrices)
            (when (and (string= (first matrix) (second matrix))
                       (equal (third matrix)
                              (total-matrix-compose (third matrix)
                                                    (third matrix)))
                       (not (total-matrix-strict-p (third matrix))))
              (return-from total-size-change-ok-p
                (values nil
                        (list :reason :non-decreasing-recursion
                              :caller (first matrix)
                              :callee (second matrix)
                              :matrix (third matrix)
                              :scc (copy-list scc-keys))))))
          (values t nil)))))

(defun total-scc-groups (nodes edges)
  (let ((keys (mapcar #'total-node-key nodes))
        (result nil)
        (remaining nil))
    (labels ((reachable-p (from to)
               (if (string= from to)
                   t
                   (let ((visited (list from))
                         (queue (list from)))
                     (loop while queue
                           for current = (pop queue)
                           do (dolist (edge edges)
                                (when (string= (first edge) current)
                                  (let ((next (second edge)))
                                    (unless (member next visited :test #'string=)
                                      (setf visited (cons next visited))
                                      (setf queue (append queue (list next))))))))
                     (member to visited :test #'string=)))))
      (setf remaining (copy-list keys))
      (loop while remaining
            for key = (first remaining)
            do (let ((group
                       (remove-if-not
                        (lambda (other)
                          (and (reachable-p key other)
                               (reachable-p other key)))
                        remaining)))
                 (push group result)
                 (setf remaining
                       (remove-if (lambda (x)
                                    (member x group :test #'string=))
                                  remaining)))))
    result))

(defun total-node-self-loop-p (node-key edges)
  (some (lambda (edge)
          (and (string= (first edge) node-key)
               (string= (second edge) node-key)))
        edges))

(defun total-edges-valid-p (nodes edges)
  (let ((groups (total-scc-groups nodes edges)))
    (dolist (group groups)
      (if (and (= 1 (length group))
               (not (total-node-self-loop-p (first group) edges)))
          t
          (multiple-value-bind (valid witness)
              (total-size-change-ok-p edges group)
            (unless valid
              (return-from total-edges-valid-p
                (values nil witness))))))
    (values t nil)))

(defun total-group-node-keys (entries definition-id)
  (loop for entry in entries
        collect (format nil "~A#~A"
                        (or definition-id "group")
                        (core-rec-entry-name entry))))

(defun total-build-nodes (definition)
  (let* ((id (core-definition-id definition))
         (body (core-definition-body definition))
         (coverage (core-definition-coverage-complete-p definition)))
    (if (core-rec-group-p body)
        (let* ((entries (core-rec-group-entries body))
               (keys (total-group-node-keys entries id))
               (group-frames
                 (loop for entry in entries
                       for key in keys
                       collect (make-total-frame
                                :relations nil
                                :call-target key)))
               (outer-frames (reverse group-frames)))
          (loop for entry in entries
                for key in keys
                for flattened = (total-flatten-lambda
                                 (core-rec-entry-body entry))
                collect
                (make-total-node
                 :key key
                 :arity (length (first flattened))
                 :binders (first flattened)
                 :inner (rest flattened)
                 :coverage-ok coverage
                 :initial-outer-frames outer-frames)))
        (let ((flattened (total-flatten-lambda body)))
          (list
           (make-total-node
            :key id
            :arity (length (first flattened))
            :binders (first flattened)
            :inner (rest flattened)
            :coverage-ok coverage
            :initial-outer-frames nil))))))

(defun total-friendly-parameter-name (name)
  (when (and (stringp name)
             (plusp (length name))
             (not (char= (char name 0) #\$)))
    name))

(defun total-failure-from-witness (nodes edges witness)
  (let* ((scc (getf witness :scc))
         (caller-key (getf witness :caller))
         (callee-key (getf witness :callee))
         (candidate
           (or (find-if
                (lambda (edge)
                  (and (string= (first edge) caller-key)
                       (string= (second edge) caller-key)))
                edges)
               (find-if
                (lambda (edge)
                  (and (or (null scc)
                           (member (first edge) scc :test #'string=))
                       (or (null scc)
                           (member (second edge) scc :test #'string=))))
                edges)
               (first edges)))
         (matrix (or (getf witness :matrix)
                     (and candidate (third candidate))))
         (node-key (or (and candidate (first candidate)) caller-key))
         (node (find node-key nodes
                     :key #'total-node-key :test #'string=))
         (columns (if (and matrix (first matrix))
                      (length (first matrix))
                      0))
         (parameter
           (when (plusp columns)
             (or (loop for column below columns
                       unless (some (lambda (row)
                                      (eq (nth column row) :less))
                                    matrix)
                         return column)
                 0)))
         (binder (and node parameter
                      (nth parameter (total-node-binders node))))
         (contexts
           (loop for context in (and candidate (fifth candidate))
                 append context)))
    (list :reason :non-decreasing-recursion
          :caller (or (and candidate (first candidate)) caller-key)
          :callee (or (and candidate (second candidate)) callee-key)
          :call-span (and candidate (fourth candidate))
          :parameter-index parameter
          :parameter-name
          (and binder
               (total-friendly-parameter-name
                (core-binder-name binder)))
          :constructors
          (remove-duplicates contexts :test #'string=)
          :matrix matrix
          :scc scc)))

(defun analyze-definition-total (definition global-env)
  (let* ((nodes (total-build-nodes definition))
         (table (make-hash-table :test #'equal)))
    (dolist (node nodes)
      (setf (gethash (total-node-key node) table) node))
    (let ((tctx (make-totality-context
                 :nodes table
                 :edges nil
                 :global-env global-env
                 :current-node nil
                 :failure nil
                 :definition-id (core-definition-id definition))))
      (dolist (node nodes)
        (when (total-node-coverage-ok node)
          (let* ((param-frames (total-parameter-frames
                                (total-node-binders node)))
                 (stack (append param-frames
                                (total-node-initial-outer-frames node))))
            (setf (totality-context-current-node tctx) node)
            (total-walk-term tctx (total-node-inner node) stack))))
      (let ((failure
              (cond
                ((totality-context-failure tctx) (totality-context-failure tctx))
                ((not (every #'total-node-coverage-ok nodes))
                 (list :reason :coverage-incomplete))
                (t
                 (multiple-value-bind (valid witness)
                     (total-edges-valid-p nodes (totality-context-edges tctx))
                   (unless valid
                     (total-failure-from-witness
                      nodes (totality-context-edges tctx) witness)))))))
        (values (null failure) failure)))))

(defun core-type-requires-total-p (type)
  (cond
    ((core-pi-group-p type)
     (or (core-pi-group-total-p type)
         (core-type-requires-total-p (core-pi-group-result type))))
    ((core-lam-group-p type)
     (core-type-requires-total-p (core-lam-group-body type)))
    (t nil)))

(defun total-type-level-signature-p (definition global-env)
  (let ((value
          (handler-case
              (eval-core (core-definition-signature definition)
                         nil global-env)
            (core-eval-error () nil))))
    (loop repeat 64
          do (setf value (force-semantic-value value))
             (cond
               ((null value) (return nil))
               ((sem-universe-p value) (return t))
               ((sem-pi-group-p value)
                (let* ((term (sem-pi-group-term value))
                       (binders (core-pi-group-binders term)))
                  ;; 中性变量索引必须高于任何用户 de Bruijn 深度，避免与上下文变量碰撞。
                  (setf value
                        (instantiate-pi-result
                         value
                         (loop for index from 0 below (length binders)
                               collect (make-sem-neutral-var
                                        (+ 10000000 index)))))))
               (t (return nil))))))

(defun total-failure-message (id type-level details)
  (let ((reason (getf details :reason))
        (callee (getf details :callee))
        (parameter-name (getf details :parameter-name))
        (parameter-index (getf details :parameter-index))
        (constructors (getf details :constructors)))
    (case reason
      (:non-decreasing-recursion
       (format nil
               "definition ~S is not total: recursive call to ~S~@[ uses parameter ~S~]~@[ at position ~D~]~@[ under constructor ~S~], which is not a strictly smaller matched subterm"
               id callee parameter-name parameter-index
               (first constructors)))
      (:external-non-total
       (format nil
               "definition ~S is not total: call to ~S lacks a termination proof"
               id callee))
      (:impure-call
       (format nil
               "definition ~S is not total: call to ~S is not pure"
               id callee))
      (:unknown-global
       (format nil
               "definition ~S is not total: call to unknown definition ~S"
               id callee))
      (:unapplied-recursion
       (format nil
               "definition ~S is not total: recursive definition ~S is used as a value"
               id callee))
      (:coverage-incomplete
       (format nil
               "definition ~S is not total: pattern coverage is incomplete"
               id))
      (:size-change-limit
       (format nil
               "definition ~S is not total: termination analysis exceeded its size-change limit"
               id))
      (:impure-definition
       (format nil
               "definition ~S cannot be total because it is not pure"
               id))
      (t
       (if type-level
           (format nil
                   "type-level definition ~S could not be proved total"
                   id)
           (format nil
                   "could not prove definition ~S is total"
                   id))))))

(defun finalize-definition-totality (state definition global-env)
  (let ((explicit-total
          (core-type-requires-total-p
           (core-definition-signature definition)))
        (type-level
          (total-type-level-signature-p definition global-env))
        (kind (core-definition-kind definition))
        (id (core-definition-id definition))
        (definition-span (core-definition-span definition)))
    (cond
      ((member kind '(:inductive :nominal :oracle))
       definition)
      (t
       (multiple-value-bind (analyzed failure)
           (if (core-definition-pure-p definition)
               (analyze-definition-total definition global-env)
               (values nil (list :reason :impure-definition)))
         (let ((total-p analyzed))
           (when (and (or explicit-total type-level) (not total-p))
             (let ((call-span (getf failure :call-span)))
               (elaborate-fail
                :not-total
                (total-failure-message id type-level failure)
                nil
                :span (or call-span definition-span)
                :details
                (append
                 (list :definition id
                       :coverage
                       (core-definition-coverage-complete-p definition)
                       :type-level type-level)
                 failure))))
           (setf (core-definition-total-p definition)
                 (if total-p t nil))
           definition))))))
