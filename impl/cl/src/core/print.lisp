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
       ,(core-pi-group-total-p term)))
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
       ,(core-term->s-expression (core-if-else term))))))
