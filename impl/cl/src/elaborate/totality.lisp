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
  (node-failures nil)
  (group-record-ids nil)
  definition-id)

(defun total-record-failure (tctx &rest details)
  (let* ((current (totality-context-current-node tctx))
         (caller (and current (total-node-key current)))
         (table (totality-context-node-failures tctx)))
    (when (and table caller (null (gethash caller table)))
      (setf (gethash caller table) details)))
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
    ((core-projection-p term)
     (mapcar (lambda (entry) (cons (car entry) :less))
             (total-term-relations (core-projection-object term) stack)))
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

(defun total-projection-call-target (term)
  (let ((unwrapped (loop while (core-coerce-p term)
                         do (setf term (core-coerce-term term))
                         finally (return term))))
    (when (core-projection-p unwrapped)
      (let ((key (core-projection-key unwrapped))
            (obj (core-projection-object unwrapped)))
        (multiple-value-bind (base-head base-args)
            (total-flatten-application obj)
          (loop while (core-coerce-p base-head)
                do (setf base-head (core-coerce-term base-head)))
          (when (core-global-p base-head)
            (let ((base-id (core-global-id base-head)))
              (values (format nil "~A.~A" base-id key)
                      :projection
                      base-id
                      key
                      base-args))))))))

(defun total-call-target (term stack)
  (multiple-value-bind (proj-key proj-kind base-id field base-args)
      (total-projection-call-target term)
    (when proj-key
      (return-from total-call-target
        (values proj-key proj-kind base-id field base-args))))
  (cond
    ((core-coerce-p term)
     (total-call-target (core-coerce-term term) stack))
    ((core-global-p term)
     (values (core-global-id term) :global nil nil nil))
    ((core-var-p term)
     (let ((frame (nth (core-var-index term) stack)))
       (when (and frame (total-frame-call-target frame))
         (values (total-frame-call-target frame) :internal nil nil nil))))
    ((core-app-group-p term)
     (total-call-target (core-app-group-function term) stack))
    (t (values nil nil nil nil nil))))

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

(defun total-collect-term-group-dict-ids (term group-record-ids)
  "Collect global IDs in TERM that refer to impl/record definitions in GROUP-RECORD-IDS."
  (when (and term group-record-ids)
    (let ((found nil))
      (labels ((scan (node)
                 (cond
                   ((null node) nil)
                   ((core-global-p node)
                    (let ((id (core-global-id node)))
                      (when (gethash id group-record-ids)
                        (pushnew id found :test #'string=))))
                   ((core-coerce-p node)
                    (scan (core-coerce-term node)))
                   ((core-app-group-p node)
                    (scan (core-app-group-function node))
                    (dolist (arg (core-app-group-arguments node))
                      (scan arg)))
                   ((core-projection-p node)
                    (scan (core-projection-object node))))))
        (scan term))
      (nreverse found))))

(defun total-verify-structural-dict-forwarding (global-env base-id field dict-arg-index)
  "Statically verify that external pure+total polymorphic impl BASE-ID's method FIELD
only uses its dictionary parameter at leading-binder position DICT-ARG-INDEX by:
  (a) forwarding it unchanged in the same dict slot to a self-recursive call whose
      container arguments stay equal-or-less, OR
  (b) projecting (dict.<called-field> arg_0 ... arg_{r-1}) where EVERY arg_p is a
      strictly smaller (:less) matched subterm of an outer container parameter.
Returns (values t called-specs) where called-specs is an alist of
(called-field . outer-param-indices), or (values nil nil) if unsafe."
  (let ((base-def (and global-env (lookup-core-definition global-env base-id))))
    (unless (and base-def
                 (core-definition-pure-p base-def)
                 (core-definition-total-p base-def)
                 (core-definition-body base-def))
      (return-from total-verify-structural-dict-forwarding (values nil nil)))
    (multiple-value-bind (leading-binders record-entries)
        (total-impl-record-entries (core-definition-body base-def))
      (unless (and record-entries
                   (integerp dict-arg-index)
                   (>= dict-arg-index 0)
                   (< dict-arg-index (length leading-binders)))
        (return-from total-verify-structural-dict-forwarding (values nil nil)))
      (let ((entry (find field record-entries
                         :key #'core-record-entry-name :test #'equal)))
        (unless entry
          (return-from total-verify-structural-dict-forwarding (values nil nil)))
        (let* ((flattened (total-flatten-lambda (core-record-entry-value entry)))
               (method-binders (first flattened))
               (method-body (rest flattened))
               (n-leading (length leading-binders))
               (n-method (length method-binders))
               (all-binders (append leading-binders method-binders))
               (active-binders all-binders)
               (active-body method-body)
               (self-global-id nil)
               (dict-level dict-arg-index)
               (param-map
                 (loop for j from 0 below n-method
                       collect (cons (+ n-leading j) j))))
          ;; 1-step inline if method body simply delegates to a pure+total helper
          ;; (e.g. impl Eq(List(A)) = { eq = (left, right) => eqList<A>(left, right) })
          (when (core-app-group-p method-body)
            (multiple-value-bind (hfn hargs)
                (total-flatten-application method-body)
              (when (core-global-p hfn)
                (let* ((hid (core-global-id hfn))
                       (hdef (lookup-core-definition global-env hid)))
                  (when (and hdef
                             (core-definition-pure-p hdef)
                             (core-definition-total-p hdef)
                             (core-definition-body hdef))
                    (let* ((hflat (total-flatten-lambda (core-definition-body hdef)))
                           (hbinders (first hflat))
                           (hbody (rest hflat))
                           (outer-dict-idx (- (+ n-leading n-method) 1 dict-arg-index))
                           (h-dict-pos nil)
                           (h-param-map nil)
                           (ok t))
                      (when (= (length hargs) (length hbinders))
                        (loop for harg in hargs
                              for pos from 0
                              do (when (core-var-p harg)
                                   (let ((vidx (core-var-index harg)))
                                     (cond
                                       ((= vidx outer-dict-idx)
                                        (if h-dict-pos
                                            (setf ok nil)
                                            (setf h-dict-pos pos)))
                                       ((< vidx n-method)
                                        (push (cons pos (- n-method 1 vidx))
                                              h-param-map))))))
                        (when (and ok h-dict-pos)
                          (setf active-binders hbinders
                                active-body hbody
                                self-global-id hid
                                dict-level h-dict-pos
                                param-map (nreverse h-param-map))))))))))
          (let ((called-specs nil)
                (safe-p t))
            (labels ((dict-var-p (term stack)
                       (and (core-var-p term)
                            (= (core-var-index term)
                               (- (length stack) 1 dict-level))))
                     (less-outer-param (term stack)
                       (let ((rels (total-term-relations term stack)))
                         (loop for (pidx . rel) in rels
                               for mapped = (assoc pidx param-map)
                               when (and mapped (eq rel :less))
                                 return (cdr mapped))))
                     (le-outer-param-p (term stack)
                       (let ((rels (total-term-relations term stack)))
                         (some (lambda (pair)
                                 (and (assoc (car pair) param-map)
                                      (member (cdr pair) '(:less :equal))))
                               rels)))
                     (walk (term stack)
                       (unless safe-p (return-from walk nil))
                       (etypecase term
                         (core-var
                          (when (dict-var-p term stack)
                            (setf safe-p nil)))
                         (core-global nil)
                         (core-universe
                          (walk (core-universe-level term) stack))
                         (core-literal nil)
                         (core-meta nil)
                         (core-pi-group
                          (let ((cur stack))
                            (dolist (b (core-pi-group-binders term))
                              (when (core-binder-type b)
                                (walk (core-binder-type b) cur))
                              (push (make-total-frame :relations nil) cur))
                            (walk (core-pi-group-result term) cur)))
                         (core-lam-group
                          (let ((cur stack))
                            (dolist (b (core-lam-group-binders term))
                              (when (core-binder-type b)
                                (walk (core-binder-type b) cur))
                              (push (make-total-frame :relations nil) cur))
                            (walk (core-lam-group-body term) cur)))
                         (core-app-group
                          (multiple-value-bind (fn args)
                              (total-flatten-application term)
                            (let ((direct-proj-field nil)
                                  (direct-proj-args nil)
                                  (direct-proj-extra-args nil))
                              (cond
                                ((and (core-projection-p fn)
                                      (dict-var-p (core-projection-object fn) stack))
                                 (setf direct-proj-field (core-projection-key fn)
                                       direct-proj-args args))
                                ;; Inline method-selector beta-redex emitted by elaborator:
                                ;; ((lam (A, $d) => $d.<field>)(A, dict_var))(arg0, ...)
                                ((and (core-lam-group-p fn)
                                      (core-projection-p (core-lam-group-body fn))
                                      (core-var-p (core-projection-object
                                                   (core-lam-group-body fn))))
                                 (let* ((lbinders (core-lam-group-binders fn))
                                        (nb (length lbinders))
                                        (vidx (core-var-index
                                               (core-projection-object
                                                (core-lam-group-body fn))))
                                        (pos (- nb 1 vidx)))
                                   (when (and (>= pos 0)
                                              (< pos nb)
                                              (>= (length args) nb)
                                              (dict-var-p (nth pos args) stack))
                                     (setf direct-proj-field
                                           (core-projection-key
                                            (core-lam-group-body fn))
                                           direct-proj-extra-args
                                           (loop for a in (subseq args 0 nb)
                                                 for i from 0
                                                 unless (= i pos)
                                                   collect a)
                                           direct-proj-args (subseq args nb))))))
                              (cond
                                ;; (a) Direct or beta-redex method call on dict_var
                                (direct-proj-field
                                 (dolist (a direct-proj-extra-args) (walk a stack))
                                 (dolist (a direct-proj-args) (walk a stack))
                                 (when safe-p
                                   (let ((mapped-indices nil)
                                         (all-less t))
                                     (dolist (a direct-proj-args)
                                       (let ((outer-idx (less-outer-param a stack)))
                                         (if outer-idx
                                             (push outer-idx mapped-indices)
                                             (setf all-less nil))))
                                     (if (and all-less mapped-indices)
                                         (pushnew (cons direct-proj-field
                                                        (nreverse mapped-indices))
                                                  called-specs :test #'equal)
                                         (setf safe-p nil)))))
                                ;; (b) Self-recursive helper call preserving dict_var & <= container args
                                ((and self-global-id
                                      (core-global-p fn)
                                      (string= (core-global-id fn) self-global-id)
                                      (= (length args) (length active-binders))
                                      (dict-var-p (nth dict-level args) stack))
                                 (loop for a in args
                                       for pos from 0
                                       do (unless (= pos dict-level)
                                            (walk a stack)
                                            (when (and safe-p (assoc pos param-map))
                                              (unless (le-outer-param-p a stack)
                                                (setf safe-p nil))))))
                                ;; (c) Any other application
                                (t
                                 (walk fn stack)
                                 (dolist (a args) (walk a stack)))))))
                         (core-record-type
                          (let ((cur stack))
                            (dolist (f (core-record-type-fields term))
                              (walk (core-field-type f) cur)
                              (push (make-total-frame :relations nil) cur))))
                         (core-record-value
                          (dolist (e (core-record-value-entries term))
                            (walk (core-record-entry-value e) stack)))
                         (core-projection
                          (walk (core-projection-object term) stack))
                         (core-let
                          (walk (core-let-value term) stack)
                          (when (and (core-let-binder term)
                                     (core-binder-type (core-let-binder term)))
                            (walk (core-binder-type (core-let-binder term)) stack))
                          (let ((frame (make-total-frame
                                        :relations (total-term-relations
                                                    (core-let-value term) stack))))
                            (walk (core-let-body term) (cons frame stack))))
                         (core-choice
                          (dolist (spec (core-choice-constructors term))
                            (dolist (pt (core-constructor-spec-payload-types spec))
                              (walk pt stack))))
                         (core-constructor-spec
                          (dolist (pt (core-constructor-spec-payload-types term))
                            (walk pt stack)))
                         (core-constructor
                          (walk (core-constructor-owner term) stack)
                          (dolist (a (core-constructor-arguments term))
                            (walk a stack)))
                         (core-case-alternative
                          (when (core-case-alternative-body term)
                            (walk (core-case-alternative-body term) stack)))
                         (core-case
                          (walk (core-case-scrutinee term) stack)
                          (let ((scr-rels (total-term-relations
                                           (core-case-scrutinee term) stack)))
                            (dolist (alt (core-case-alternatives term))
                              (unless (core-case-alternative-impossible-p alt)
                                (let* ((n-idx (length (core-case-alternative-index-binders alt)))
                                       (n-b (length (core-case-alternative-binders alt)))
                                       (sub-rels
                                         (mapcar (lambda (p) (cons (car p) :less))
                                                 scr-rels))
                                       (cur stack))
                                  (loop repeat n-idx
                                        do (push (make-total-frame :relations nil) cur))
                                  (loop repeat n-b
                                        do (push (make-total-frame :relations sub-rels) cur))
                                  (when (core-case-alternative-body alt)
                                    (walk (core-case-alternative-body alt) cur)))))))
                         (core-rec-entry
                          (walk (core-rec-entry-type term) stack)
                          (walk (core-rec-entry-body term) stack))
                         (core-rec-group
                          (let ((cur stack))
                            (dolist (e (core-rec-group-entries term))
                              (walk (core-rec-entry-type e) stack)
                              (push (make-total-frame :relations nil) cur))
                            (dolist (e (core-rec-group-entries term))
                              (walk (core-rec-entry-body e) cur))))
                         (core-newtype
                          (walk (core-newtype-underlying term) stack))
                         (core-coerce
                          (walk (core-coerce-term term) stack))
                         (core-multiplicity
                          (walk (core-multiplicity-type term) stack))
                         (core-refl
                          (walk (core-refl-type term) stack)
                          (walk (core-refl-value term) stack))
                         (core-rewrite
                          (walk (core-rewrite-motive term) stack)
                          (walk (core-rewrite-proof term) stack)
                          (walk (core-rewrite-value term) stack))
                         (core-acc
                          (dolist (ty (core-acc-types term)) (walk ty stack))
                          (walk (core-acc-relation term) stack)
                          (dolist (idx (core-acc-indices term)) (walk idx stack)))
                         (core-acc-intro
                          (dolist (ty (core-acc-intro-types term)) (walk ty stack))
                          (walk (core-acc-intro-relation term) stack)
                          (dolist (idx (core-acc-intro-indices term)) (walk idx stack))
                          (walk (core-acc-intro-below term) stack))
                         (core-wf-rec
                          (walk (core-wf-rec-evidence term) stack)
                          (walk (core-wf-rec-step term) stack)
                          (dolist (idx (core-wf-rec-indices term)) (walk idx stack))))))
              (walk active-body (total-parameter-frames active-binders))
              (if safe-p
                  (values t (nreverse called-specs))
                  (values nil nil)))))))))

(defun total-decompose-dict-arg (term group-record-ids)
  "If TERM is a mutual-group dict global or an application of one, return
(values member-id leading-args t); otherwise (values nil nil nil)."
  (cond
    ((and (core-global-p term)
          (gethash (core-global-id term) group-record-ids))
     (values (core-global-id term) nil t))
    ((core-app-group-p term)
     (multiple-value-bind (fn args)
         (total-flatten-application term)
       (if (and (core-global-p fn)
                (gethash (core-global-id fn) group-record-ids))
           (values (core-global-id fn) args t)
           (values nil nil nil))))
    (t (values nil nil nil))))

(defun total-walk-forwarded-dict-arg (tctx barg called-specs outer-arguments stack span)
  "Handle a verified structurally-forwarded dictionary argument BARG.
Supports direct mutual-group dicts (plain or parameterized) and nested
pure+total polymorphic container dicts (e.g. Eq(List(Maybe(Binder)))).
Returns T if handled soundly, NIL if caller must fall back to walking BARG."
  (let ((group-ids (totality-context-group-record-ids tctx))
        (global-env (totality-context-global-env tctx)))
    (multiple-value-bind (member-id member-leading-args direct-p)
        (total-decompose-dict-arg barg group-ids)
      (cond
        (direct-p
         (dolist (larg member-leading-args)
           (total-walk-term tctx larg stack))
         (dolist (spec called-specs)
           (let* ((called-field (car spec))
                  (param-indices (cdr spec))
                  (member-target (format nil "~A.~A" member-id called-field)))
             (when (gethash member-target (totality-context-nodes tctx))
               (let ((mapped-args
                       (mapcar (lambda (idx) (nth idx outer-arguments))
                               param-indices)))
                 (total-record-call
                  tctx member-target
                  (append member-leading-args mapped-args)
                  stack span)))))
         t)
        ((and (core-app-group-p barg)
              (total-collect-term-group-dict-ids barg group-ids))
         (multiple-value-bind (inner-fn inner-args)
             (total-flatten-application barg)
           (when (core-global-p inner-fn)
             (let ((inner-id (core-global-id inner-fn))
                   (all-ok t)
                   (inner-work nil))
               (loop for iarg in inner-args
                     for iidx from 0
                     do (when (total-collect-term-group-dict-ids iarg group-ids)
                          (let ((combined-specs nil))
                            (dolist (spec called-specs)
                              (let ((cfield (car spec))
                                    (outer-pidxs (cdr spec)))
                                (multiple-value-bind (ok sub-specs)
                                    (total-verify-structural-dict-forwarding
                                     global-env inner-id cfield iidx)
                                  (if ok
                                      (dolist (ss sub-specs)
                                        (push (cons (car ss)
                                                    (mapcar (lambda (si)
                                                              (nth si outer-pidxs))
                                                            (cdr ss)))
                                              combined-specs))
                                      (setf all-ok nil)))))
                            (push (cons iarg (nreverse combined-specs)) inner-work))))
               (when all-ok
                 (total-check-external-global tctx inner-id span)
                 (dolist (iarg inner-args)
                   (let ((entry (assoc iarg inner-work :test #'eq)))
                     (if entry
                         (unless (total-walk-forwarded-dict-arg
                                  tctx iarg (cdr entry) outer-arguments stack span)
                           (total-walk-term tctx iarg stack))
                         (total-walk-term tctx iarg stack))))
                 t)))))
        (t nil)))))

(defun total-method-selector-beta-redex (function arguments)
  "Recognize the elaborator's inline method-selector beta-redex:
  ((lam (A, $d) => $d.<field>)(A, dict))(arg0, ...)
Returns (values dict-term field extra-args call-args t) or (values nil nil nil nil nil)."
  (when (and (core-lam-group-p function)
             (core-projection-p (core-lam-group-body function))
             (core-var-p (core-projection-object (core-lam-group-body function))))
    (let* ((lbinders (core-lam-group-binders function))
           (nb (length lbinders))
           (vidx (core-var-index (core-projection-object (core-lam-group-body function))))
           (pos (- nb 1 vidx)))
      (when (and (>= pos 0)
                 (< pos nb)
                 (>= (length arguments) nb))
        (values (nth pos arguments)
                (core-projection-key (core-lam-group-body function))
                (loop for a in (subseq arguments 0 nb)
                      for i from 0
                      unless (= i pos)
                        collect a)
                (subseq arguments nb)
                t)))))

(defun total-walk-projected-call (tctx target base-id field base-args call-args stack span)
  (if (gethash target (totality-context-nodes tctx))
      (progn
        (dolist (barg base-args)
          (total-walk-term tctx barg stack))
        (total-record-call
         tctx target (append base-args call-args)
         stack span))
      (let ((group-ids (totality-context-group-record-ids tctx)))
        (unless (and group-ids (gethash base-id group-ids))
          (total-check-external-global tctx base-id span))
        (loop for barg in base-args
              for bidx from 0
              do (if (and group-ids
                          (total-collect-term-group-dict-ids barg group-ids))
                     (multiple-value-bind (ok called-specs)
                         (total-verify-structural-dict-forwarding
                          (totality-context-global-env tctx)
                          base-id field bidx)
                       (unless (and ok
                                    (total-walk-forwarded-dict-arg
                                     tctx barg called-specs
                                     call-args stack span))
                         (total-walk-term tctx barg stack)))
                     (total-walk-term tctx barg stack))))))

(defun total-walk-term (tctx term stack)
  (etypecase term
    (core-var nil)
    (core-global
     (let ((id (core-global-id term)))
       (cond
         ((gethash id (totality-context-nodes tctx))
          (when (or (null (totality-context-current-node tctx))
                    (string= id (total-node-key (totality-context-current-node tctx))))
            (total-record-failure
             tctx
             :reason :unapplied-recursion
             :caller (and (totality-context-current-node tctx)
                          (total-node-key (totality-context-current-node tctx)))
             :callee id
             :call-span (core-global-span term))))
         ((and (totality-context-group-record-ids tctx)
               (gethash id (totality-context-group-record-ids tctx)))
          (total-record-failure
           tctx
           :reason :unapplied-recursion
           :caller (and (totality-context-current-node tctx)
                        (total-node-key (totality-context-current-node tctx)))
           :callee id
           :call-span (core-global-span term)))
         (t
          (total-check-external-global
           tctx id (core-global-span term))))))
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
       (multiple-value-bind (dict-term sel-field extra-args call-args beta-p)
           (total-method-selector-beta-redex function arguments)
         (if beta-p
             (progn
               (dolist (ea extra-args) (total-walk-term tctx ea stack))
               (dolist (ca call-args) (total-walk-term tctx ca stack))
               (multiple-value-bind (base-head base-args)
                   (total-flatten-application dict-term)
                 (loop while (core-coerce-p base-head)
                       do (setf base-head (core-coerce-term base-head)))
                 (if (core-global-p base-head)
                     (let* ((base-id (core-global-id base-head))
                            (target (format nil "~A.~A" base-id sel-field)))
                       (total-walk-projected-call
                        tctx target base-id sel-field base-args call-args
                        stack (core-app-group-span term)))
                     (total-walk-term tctx dict-term stack))))
             (multiple-value-bind (target kind base-id field base-args)
                 (total-call-target function stack)
               (cond
                 ((eq kind :projection)
                  (dolist (argument arguments)
                    (total-walk-term tctx argument stack))
                  (total-walk-projected-call
                   tctx target base-id field base-args arguments
                   stack (core-app-group-span term)))
                 (target
                  (dolist (argument arguments)
                    (total-walk-term tctx argument stack))
                  (total-record-call
                   tctx target arguments stack (core-app-group-span term)))
                 (t
                  (total-walk-term tctx function stack)
                  (dolist (argument arguments)
                    (total-walk-term tctx argument stack)))))))))
    (core-record-type
     (total-walk-record-type tctx term stack))
    (core-record-value
     (dolist (entry (core-record-value-entries term))
       (total-walk-term tctx (core-record-entry-value entry) stack)))
    (core-projection
     (let ((proj-target (total-projection-call-target term)))
       (if (and proj-target
                (gethash proj-target (totality-context-nodes tctx)))
           (total-record-failure
            tctx
            :reason :unapplied-recursion
            :caller (and (totality-context-current-node tctx)
                         (total-node-key (totality-context-current-node tctx)))
            :callee proj-target
            :call-span (core-projection-span term))
           (total-walk-term tctx (core-projection-object term) stack))))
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

(defun total-impl-record-entries (body)
  "When BODY is a record value (optionally wrapped in leading core-lam-groups) containing at least one lambda entry, return (values leading-binders entries)."
  (let ((binders nil)
        (current body))
    (loop while (core-lam-group-p current)
          do (setf binders (append binders (core-lam-group-binders current))
                   current (core-lam-group-body current)))
    (when (and (core-record-value-p current)
               (some (lambda (entry)
                       (core-lam-group-p (core-record-entry-value entry)))
                     (core-record-value-entries current)))
      (values binders (core-record-value-entries current)))))

(defun total-build-nodes (definition)
  (let* ((id (core-definition-id definition))
         (body (core-definition-body definition))
         (coverage (core-definition-coverage-complete-p definition)))
    (cond
      ((core-rec-group-p body)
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
                :initial-outer-frames outer-frames))))
      (t
       (multiple-value-bind (leading-binders record-entries)
           (total-impl-record-entries body)
         (if record-entries
             (loop for entry in record-entries
                   for flattened = (total-flatten-lambda
                                    (core-record-entry-value entry))
                   for all-binders = (append leading-binders (first flattened))
                   collect
                   (make-total-node
                    :key (format nil "~A.~A" id (core-record-entry-name entry))
                    :arity (length all-binders)
                    :binders all-binders
                    :inner (rest flattened)
                    :coverage-ok coverage
                    :initial-outer-frames nil))
             (let ((flattened (total-flatten-lambda body)))
               (list
                (make-total-node
                 :key id
                 :arity (length (first flattened))
                 :binders (first flattened)
                 :inner (rest flattened)
                 :coverage-ok coverage
                 :initial-outer-frames nil)))))))))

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

(defun core-type-requires-total-p (type &optional global-env)
  (cond
    ((core-pi-group-p type)
     (or (core-pi-group-total-p type)
         (core-type-requires-total-p (core-pi-group-result type) global-env)))
    ((core-lam-group-p type)
     (core-type-requires-total-p (core-lam-group-body type) global-env))
    ((core-record-type-p type)
     (some (lambda (field)
             (core-type-requires-total-p (core-field-type field) nil))
           (core-record-type-fields type)))
    ((core-multiplicity-p type)
     (core-type-requires-total-p (core-multiplicity-type type) global-env))
    ((and global-env (or (core-global-p type) (core-app-group-p type)))
     (multiple-value-bind (head args)
         (total-flatten-application type)
       (declare (ignore args))
       (when (core-global-p head)
         (let ((def (lookup-core-definition global-env (core-global-id head))))
           (when (and def (core-definition-body def))
             (core-type-requires-total-p (core-definition-body def) nil))))))
    (t nil)))

(defun analyze-mutual-definitions-total (definitions global-env)
  "Analyze totality for a group of mutually recursive top-level DEFINITIONS.
Returns a hash-table mapping each definition-id to (cons total-p failure-details)."
  (let ((group-env global-env)
        (all-nodes nil)
        (node-table (make-hash-table :test #'equal))
        (node-owner (make-hash-table :test #'equal))
        (def-nodes (make-hash-table :test #'equal))
        (group-record-ids (make-hash-table :test #'equal))
        (node-failures (make-hash-table :test #'equal))
        (results (make-hash-table :test #'equal)))
    (dolist (def definitions)
      (let ((placeholder (copy-core-definition def)))
        (setf (core-definition-total-p placeholder) t)
        (setf group-env (acons (core-definition-id def) placeholder group-env))))
    (dolist (def definitions)
      (let ((id (core-definition-id def))
            (kind (core-definition-kind def)))
        (unless (member kind '(:inductive :nominal :oracle))
          (multiple-value-bind (leading-binders record-entries)
              (total-impl-record-entries (core-definition-body def))
            (declare (ignore leading-binders))
            (when record-entries
              (setf (gethash id group-record-ids) t)))
          (let ((nodes (total-build-nodes def)))
            (setf (gethash id def-nodes) nodes)
            (dolist (node nodes)
              (let ((key (total-node-key node)))
                (push node all-nodes)
                (setf (gethash key node-table) node
                      (gethash key node-owner) id)
                (unless (core-definition-pure-p def)
                  (setf (gethash key node-failures)
                        (list :reason :impure-definition)))
                (unless (total-node-coverage-ok node)
                  (unless (gethash key node-failures)
                    (setf (gethash key node-failures)
                          (list :reason :coverage-incomplete))))))))))
    (setf all-nodes (nreverse all-nodes))
    (let ((tctx (make-totality-context
                 :nodes node-table
                 :edges nil
                 :global-env group-env
                 :current-node nil
                 :failure nil
                 :node-failures node-failures
                 :group-record-ids group-record-ids
                 :definition-id nil)))
      (dolist (node all-nodes)
        (setf (totality-context-current-node tctx) node
              (totality-context-definition-id tctx)
              (gethash (total-node-key node) node-owner))
        (let ((stack (append (total-parameter-frames (total-node-binders node))
                             (total-node-initial-outer-frames node))))
          (total-walk-term tctx (total-node-inner node) stack)))
      (let* ((edges (totality-context-edges tctx))
             (sccs (total-scc-groups all-nodes edges)))
        (dolist (scc sccs)
          (unless (and (= 1 (length scc))
                       (not (total-node-self-loop-p (first scc) edges)))
            (multiple-value-bind (valid witness)
                (total-size-change-ok-p edges scc)
              (unless valid
                (let ((failure (total-failure-from-witness
                                all-nodes edges witness)))
                  (dolist (key scc)
                    (unless (gethash key node-failures)
                      (setf (gethash key node-failures) failure))))))))
        ;; Propagate failures backward along internal call edges
        (loop with changed = t
              while changed
              do (setf changed nil)
                 (dolist (edge edges)
                   (let ((caller (first edge))
                         (callee (second edge))
                         (span (fourth edge)))
                     (when (and (gethash callee node-failures)
                                (null (gethash caller node-failures)))
                       (setf (gethash caller node-failures)
                             (list :reason :external-non-total
                                   :caller caller
                                   :callee callee
                                   :call-span span)
                             changed t))))))
      (dolist (def definitions)
        (let ((id (core-definition-id def))
              (kind (core-definition-kind def)))
          (if (member kind '(:inductive :nominal :oracle))
              (setf (gethash id results) (cons t nil))
              (let ((nodes (gethash id def-nodes))
                    (first-failure nil))
                (dolist (node nodes)
                  (let ((f (gethash (total-node-key node) node-failures)))
                    (when (and f (null first-failure))
                      (setf first-failure f))))
                (setf (gethash id results)
                      (cons (null first-failure) first-failure)))))))
    results))

(defun finalize-mutual-definitions-totality (state definitions global-env)
  (declare (ignore state))
  (let* ((group-env
           (let ((env global-env))
             (dolist (def definitions env)
               (setf env (acons (core-definition-id def) def env)))))
         (results (analyze-mutual-definitions-total definitions global-env)))
    (dolist (definition definitions)
      (let* ((kind (core-definition-kind definition))
             (id (core-definition-id definition))
             (span (core-definition-span definition)))
        (unless (member kind '(:inductive :nominal :oracle))
          (let* ((entry (gethash id results))
                 (total-p (car entry))
                 (failure (cdr entry))
                 (explicit-total
                   (core-type-requires-total-p
                    (core-definition-signature definition) group-env))
                 (type-level
                   (total-type-level-signature-p definition group-env)))
            (when (and (or explicit-total type-level) (not total-p))
              (let ((call-span (getf failure :call-span)))
                (elaborate-fail
                 :not-total
                 (total-failure-message id type-level failure)
                 nil
                 :span (or call-span span)
                 :details
                 (append
                  (list :definition id
                        :coverage (core-definition-coverage-complete-p definition)
                        :type-level type-level)
                  failure))))
            (setf (core-definition-total-p definition)
                  (if total-p t nil))))))
    ;; Verify no signature or :inductive/:nominal body references a non-total/impure group member
    (let ((final-group-env
            (let ((env global-env))
              (dolist (def definitions env)
                (setf env (acons (core-definition-id def) def env))))))
      (dolist (definition definitions)
        (kernel-check-type-term-globals
         (core-definition-signature definition) final-group-env)
        (when (and (member (core-definition-kind definition) '(:inductive :nominal))
                   (core-definition-body definition))
          (kernel-check-type-term-globals
           (core-definition-body definition) final-group-env))))
    definitions))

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
           (core-definition-signature definition) global-env))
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
