(in-package #:castam)

(defun core-term-contains-global-p (term id)
  (core-visit-term
   term
   (lambda (node depth)
     (declare (ignore depth))
     (when (and (core-global-p node)
                (string= id (core-global-id node)))
       (return-from core-term-contains-global-p t)))))

(defun core-term-contains-any-global-p (term target-ids)
  (core-visit-term
   term
   (lambda (node depth)
     (declare (ignore depth))
     (when (and (core-global-p node)
                (member (core-global-id node) target-ids :test #'string=))
       (return-from core-term-contains-any-global-p t)))))

(defun core-term-target-var-occurs-p (term targets depth)
  (core-visit-term
   term
   (lambda (node d)
     (when (and (core-var-p node)
                (member (- (core-var-index node) d) targets :test #'eql))
       (return-from core-term-target-var-occurs-p t)))
   :depth depth))

(defun core-term-contains-parameter-index-p (term param-index depth)
  (core-visit-term
   term
   (lambda (node d)
     (when (and (core-var-p node)
                (= (core-var-index node) (- d 1 param-index)))
       (return-from core-term-contains-parameter-index-p t)))
   :depth depth))

(defun core-term-has-meta-p (term)
  (core-visit-term
   term
   (lambda (node depth)
     (declare (ignore depth))
     (when (core-meta-p node)
       (return-from core-term-has-meta-p t)))
   :visit-role-data-p t))

(defun core-term-has-unsolved-meta-p (term &optional (seen-ids nil))
  (block found-unsolved
    (labels ((check-term (core)
               (core-visit-term
                core
                (lambda (node depth)
                  (declare (ignore depth))
                  (when (core-meta-p node)
                    (let* ((cell (core-meta-cell node))
                           (id (meta-cell-id cell)))
                      (unless (member id seen-ids :test #'eql)
                        (setf seen-ids (cons id seen-ids))
                        (unless (meta-cell-solved-p cell)
                          (return-from found-unsolved t))
                        (when (meta-cell-solution-core cell)
                          (check-term (meta-cell-solution-core cell)))))))
                :visit-role-data-p t)))
      (check-term term)
      nil)))

(defun core-leading-lambda-parameter-count (term)
  (let ((count 0)
        (current term))
    (loop while (core-lam-group-p current)
          do (incf count (length (core-lam-group-binders current)))
             (setf current (core-lam-group-body current)))
    count))

(defun core-leading-lambda-body (term)
  (let ((current term))
    (loop while (core-lam-group-p current)
          do (setf current (core-lam-group-body current)))
    current))

(declaim (ftype (function (t t t &optional t) t)
                core-type-constructor-parameter-positive-p))

(defun core-term-strictly-positive-p
    (term global-env depth &key occurs-p on-global on-target-app seen)
  (labels ((rec (node d)
             (etypecase node
               (core-var t)
               (core-global
                (if on-global (funcall on-global node) t))
               (core-universe t)
               (core-literal t)
               (core-meta t)
               (core-pi-group
                (let ((current d))
                  (dolist (binder (core-pi-group-binders node))
                    (when (funcall occurs-p (core-binder-type binder) current)
                      (return-from rec nil))
                    (incf current))
                  (rec (core-pi-group-result node) current)))
               (core-lam-group
                (let ((current d))
                  (dolist (binder (core-lam-group-binders node))
                    (when (funcall occurs-p (core-binder-type binder) current)
                      (return-from rec nil))
                    (incf current))
                  (rec (core-lam-group-body node) current)))
               (core-app-group
                (let ((function (core-app-group-function node))
                      (arguments (core-app-group-arguments node)))
                  (when on-target-app
                    (multiple-value-bind (handled result)
                        (funcall on-target-app function arguments d #'rec)
                      (when handled
                        (return-from rec result))))
                  (if (core-global-p function)
                      (let ((head-id (core-global-id function)))
                        (loop for argument in arguments
                              for index from 0
                              do (when (funcall occurs-p argument d)
                                   (unless (and
                                            (core-type-constructor-parameter-positive-p
                                             global-env head-id index seen)
                                            (rec argument d))
                                     (return-from rec nil)))
                              finally (return t)))
                      (not (funcall occurs-p node d)))))
               (core-record-type
                (let ((current d))
                  (dolist (field (core-record-type-fields node))
                    (unless (rec (core-field-type field) current)
                      (return-from rec nil))
                    (incf current))
                  t))
               (core-choice
                (every (lambda (spec) (rec spec d))
                       (core-choice-constructors node)))
               (core-constructor-spec
                (and (every (lambda (payload) (rec payload d))
                            (core-constructor-spec-payload-types node))
                     (let ((current (+ d (length (core-constructor-spec-payload-types node)))))
                       (every (lambda (pb)
                                (prog1 (rec (core-binder-type pb) current)
                                  (incf current)))
                              (core-constructor-spec-proof-binders node)))))
               (core-let
                (and (not (funcall occurs-p (core-let-value node) d))
                     (rec (core-let-body node) (1+ d))))
               (core-newtype
                (rec (core-newtype-underlying node) d))
               (core-coerce
                (and (rec (core-coerce-term node) d)
                     (rec (core-coerce-type node) d)))
               (core-multiplicity
                (rec (core-multiplicity-type node) d))
               (t
                (not (funcall occurs-p node d))))))
    (rec term depth)))

(defun core-mutual-positive-p (term targets global-env depth)
  (core-term-strictly-positive-p
   term global-env depth
   :occurs-p (lambda (sub d)
               (core-term-target-var-occurs-p sub targets d))
   :on-target-app
   (lambda (function arguments d rec)
     (declare (ignore rec))
     (if (and (core-var-p function)
              (member (- (core-var-index function) d) targets :test #'eql))
         (values t
                 (every (lambda (argument)
                          (not (core-term-target-var-occurs-p argument targets d)))
                        arguments))
         (values nil nil)))))

(defun core-parameter-positive-p
    (term param-index depth target-id global-env seen)
  (core-term-strictly-positive-p
   term global-env depth
   :seen seen
   :occurs-p (lambda (sub d)
               (core-term-contains-parameter-index-p sub param-index d))
   :on-target-app
   (lambda (function arguments d rec)
     (if (and (core-global-p function)
              (string= (core-global-id function) target-id))
         (values t
                 (every (lambda (argument) (funcall rec argument d))
                        arguments))
         (values nil nil)))))

(defun core-type-constructor-parameter-positive-p
    (global-env id index &optional seen)
  (let ((key (cons id index)))
    (when (member key seen :test #'equal)
      (return-from core-type-constructor-parameter-positive-p nil))
    (let* ((definition (lookup-core-definition global-env id))
           (body (and definition (core-definition-body definition))))
      (unless (and definition
                   body
                   (or (member (core-definition-kind definition)
                               '(:inductive :nominal))
                       (and (member (core-definition-kind definition)
                                    '(:alias :function))
                            (core-definition-total-p definition)
                            (core-definition-pure-p definition))))
        (return-from core-type-constructor-parameter-positive-p nil))
      (let* ((param-count (core-leading-lambda-parameter-count body))
             (inner (core-leading-lambda-body body)))
        (when (>= index param-count)
          (return-from core-type-constructor-parameter-positive-p nil))
        (let ((next-seen (cons key seen)))
          (cond
            ((core-choice-p inner)
             (every (lambda (spec)
                      (core-parameter-positive-p
                       spec index param-count id global-env next-seen))
                    (core-choice-constructors inner)))
            ((core-record-type-p inner)
             (core-parameter-positive-p
              inner index param-count id global-env next-seen))
            ((core-newtype-p inner)
             (core-parameter-positive-p
              (core-newtype-underlying inner) index param-count
              id global-env next-seen))
            (t nil)))))))

(defun core-strictly-positive-in-targets-p
    (term target-ids global-env
     &optional (depth 0) uniform-target-id uniform-param-count)
  (core-term-strictly-positive-p
   term global-env depth
   :occurs-p (lambda (sub d)
               (declare (ignore d))
               (core-term-contains-any-global-p sub target-ids))
   :on-global (lambda (node)
                (if (and uniform-target-id
                         (string= (core-global-id node) uniform-target-id))
                    (zerop uniform-param-count)
                    t))
   :on-target-app
   (lambda (function arguments d rec)
     (declare (ignore rec))
     (cond
       ((and (core-global-p function)
             uniform-target-id
             (string= uniform-target-id (core-global-id function)))
        (values t
                (and (= (length arguments) uniform-param-count)
                     (loop for argument in arguments
                           for index from 0
                           always (and (not (core-term-contains-any-global-p
                                             argument target-ids))
                                       (core-var-p argument)
                                       (= (core-var-index argument)
                                          (- d 1 index)))))))
       ((and (core-global-p function)
             (member (core-global-id function) target-ids :test #'string=))
        (values t
                (every (lambda (argument)
                         (not (core-term-contains-any-global-p argument target-ids)))
                       arguments)))
       (t (values nil nil))))))

(defun core-strictly-positive-p
    (term target-id global-env &optional param-count (depth 0))
  (core-strictly-positive-in-targets-p
   term (list target-id) global-env depth target-id param-count))
