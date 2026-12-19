(in-package #:castam)

(defun core-binder->s-expression (binder)
  `(:binder
    ,(core-binder-name binder)
    ,(core-term->s-expression (core-binder-type binder))
    ,(core-binder-multiplicity binder)
    ,(core-binder-visibility binder)
    ,(core-binder-relevance binder)))

(defun core-field->s-expression (field)
  `(:field
    ,(core-field-name field)
    ,(core-term->s-expression (core-field-type field))
    ,(core-field-multiplicity field)
    ,(core-field-relevance field)))

(defun core-term->s-expression (term)
  (etypecase term
    (core-var
     `(:var ,(core-var-index term)))
    (core-global
     `(:global ,(core-global-id term)))
    (core-universe
     `(:universe ,(core-term->s-expression (core-universe-level term))))
    (core-pi-group
     `(:pi-group
       ,(mapcar #'core-binder->s-expression
                (core-pi-group-binders term))
       ,(core-term->s-expression (core-pi-group-result term))
       ,(core-pi-group-total-p term)
       ,@(unless (eq (core-pi-group-result-multiplicity term) :default)
           (list :result-multiplicity
                 (core-pi-group-result-multiplicity term)))
       ,@(unless (eq (core-pi-group-multiplicity term) :default)
           (list :multiplicity (core-pi-group-multiplicity term)))))
    (core-lam-group
     `(:lam-group
       ,(mapcar #'core-binder->s-expression
                (core-lam-group-binders term))
       ,(core-term->s-expression (core-lam-group-body term))))
    (core-app-group
     `(:app-group
       ,(core-term->s-expression (core-app-group-function term))
       ,(mapcar #'core-term->s-expression
                (core-app-group-arguments term))))
    (core-record-type
     `(:record-type
       ,(mapcar #'core-field->s-expression
                (core-record-type-fields term))))
    (core-record-value
     `(:record-value
       ,(mapcar
         (lambda (entry)
           `(:entry
             ,(core-record-entry-name entry)
             ,(core-term->s-expression (core-record-entry-value entry))))
         (core-record-value-entries term))))
    (core-projection
     `(:projection
       ,(core-term->s-expression (core-projection-object term))
       ,(core-projection-key term)))
    (core-let
     `(:let
       ,(core-binder->s-expression (core-let-binder term))
       ,(core-term->s-expression (core-let-value term))
       ,(core-term->s-expression (core-let-body term))))
    (core-literal
     `(:literal ,(core-literal-kind term) ,(core-literal-value term)))
    (core-if
     `(:if
       ,(core-term->s-expression (core-if-condition term))
       ,(core-term->s-expression (core-if-then term))
       ,(core-term->s-expression (core-if-else term))))
    (core-constructor-spec
     `(:constructor-spec
       ,(core-constructor-spec-name term)
       ,(core-constructor-spec-unique-id term)
       ,(mapcar #'core-term->s-expression
                (core-constructor-spec-payload-types term))
       ,@(when (some (lambda (multiplicity)
                       (not (eq multiplicity :default)))
                     (core-constructor-spec-payload-multiplicities term))
           (list (core-constructor-spec-payload-multiplicities term)))))
    (core-choice
     `(:choice
       ,(core-choice-nominal-id term)
       ,(mapcar (lambda (constructor)
                  `(:spec
                    ,(core-constructor-spec-name constructor)
                    ,(core-constructor-spec-unique-id constructor)
                    ,(mapcar #'core-term->s-expression
                             (core-constructor-spec-payload-types constructor))))
                (core-choice-constructors term))))
    (core-constructor
     `(:constructor
       ,(core-term->s-expression (core-constructor-owner term))
       ,(core-constructor-name term)
       ,(core-constructor-unique-id term)
       ,(mapcar #'core-term->s-expression
                (core-constructor-arguments term))))
    (core-case-alternative
     `(:alternative
       ,(core-case-alternative-constructor-name term)
       ,(core-case-alternative-constructor-unique-id term)
       ,(mapcar #'core-binder->s-expression
                (core-case-alternative-binders term))
       ,@(when (core-case-alternative-impossible-p term)
           '(:impossible))
       ,(core-term->s-expression
         (or (core-case-alternative-body term)
             (make-core-literal :kind :boolean :value nil)))))
    (core-case
     `(:case
       ,(core-term->s-expression (core-case-scrutinee term))
       ,(core-term->s-expression (core-case-scrutinee-type term))
       ,(core-term->s-expression (core-case-result-type term))
       ,@(when (core-case-motive term)
           (list (core-term->s-expression (core-case-motive term))))
       ,(mapcar #'core-term->s-expression
                (core-case-alternatives term))))
    (core-rec-entry
     `(:rec-entry
       ,(core-rec-entry-name term)
       ,(core-term->s-expression (core-rec-entry-type term))
       ,(core-term->s-expression (core-rec-entry-body term))))
    (core-rec-group
     `(:rec-group
       ,(mapcar #'core-term->s-expression
                (core-rec-group-entries term))))
    (core-newtype
     `(:newtype ,(core-newtype-nominal-id term)
       ,(core-term->s-expression (core-newtype-underlying term))))
    (core-coerce
     `(:coerce
       ,(core-term->s-expression (core-coerce-term term))
       ,(core-term->s-expression (core-coerce-type term))))
    (core-multiplicity
     `(:multiplicity ,(core-multiplicity-kind term)
       ,(core-term->s-expression (core-multiplicity-type term))))
    (core-meta
     `(:meta ,(meta-cell-id (core-meta-cell term))))
    (core-equal
     `(:equal
       ,(core-term->s-expression (core-equal-type term))
       ,(core-term->s-expression (core-equal-left term))
       ,(core-term->s-expression (core-equal-right term))))
    (core-refl
     `(:refl
       ,(core-term->s-expression (core-refl-type term))
       ,(core-term->s-expression (core-refl-value term))))
    (core-rewrite
     `(:rewrite
       ,(core-term->s-expression (core-rewrite-motive term))
       ,(core-term->s-expression (core-rewrite-proof term))
       ,(core-term->s-expression (core-rewrite-value term))))
    (core-acc
     `(:acc
       ,(core-term->s-expression (core-acc-type term))
       ,(core-term->s-expression (core-acc-relation term))
       ,(core-term->s-expression (core-acc-index term))))
    (core-acc-intro
     `(:acc-intro
       ,(core-term->s-expression (core-acc-intro-type term))
       ,(core-term->s-expression (core-acc-intro-relation term))
       ,(core-term->s-expression (core-acc-intro-index term))
       ,(core-term->s-expression (core-acc-intro-below term))))
    (core-wf-rec
     `(:wf-rec
       ,(core-term->s-expression (core-wf-rec-evidence term))
       ,(core-term->s-expression (core-wf-rec-step term))
       ,(core-term->s-expression (core-wf-rec-index term))))))
