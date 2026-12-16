(in-package #:castam-tests)

(defun core-test-global (id)
  (castam::make-core-global :id id))

(defun core-test-var (index)
  (castam::make-core-var :index index))

(defun core-test-binder (&optional
                           (name "x")
                           (type (core-test-global "std:Nat")))
  (castam::make-core-binder :name name :type type))

(test core-syntax-preserves-parameter-groups
  (let* ((nat (core-test-global "std:Nat"))
         (function-type (castam::make-core-pi-group
                         :binders (list (core-test-binder "x" nat)
                                        (core-test-binder "y" nat))
                         :result nat)))
    (is (= 2 (length (castam::core-pi-group-binders function-type))))
    (is (null (castam::core-pi-group-total-p function-type)))))

(test core-shift-preserves-bound-variables
  (let* ((term (castam::make-core-lam-group
                :binders (list (core-test-binder))
                :body (castam::make-core-app-group
                       :function (core-test-global "std:f")
                       :arguments (list (core-test-var 0)
                                        (core-test-var 2)))))
         (shifted (castam::core-shift term 1 0))
         (arguments (castam::core-app-group-arguments
                     (castam::core-lam-group-body shifted))))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 3 (castam::core-var-index (second arguments))))))

(test core-shift-rejects-negative-indices
  (signals castam::core-syntax-error
    (castam::core-shift (core-test-var 0) -1 0)))

(test core-shift-threads-pi-group-binders
  (let* ((function-type
           (castam::make-core-pi-group
            :binders (list (core-test-binder "x")
                           (core-test-binder "y" (core-test-var 0)))
            :result (castam::make-core-app-group
                     :function (core-test-global "std:f")
                     :arguments (list (core-test-var 0)
                                      (core-test-var 1)
                                      (core-test-var 2)))))
         (shifted (castam::core-shift function-type 1 0))
         (binders (castam::core-pi-group-binders shifted))
         (arguments (castam::core-app-group-arguments
                     (castam::core-pi-group-result shifted))))
    (is (= 0 (castam::core-var-index
              (castam::core-binder-type (second binders)))))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 1 (castam::core-var-index (second arguments))))
    (is (= 3 (castam::core-var-index (third arguments))))))

(test core-shift-threads-record-fields
  (let* ((record-type
           (castam::make-core-record-type
            :fields (list (castam::make-core-field
                           :name "x" :type (core-test-global "std:Nat"))
                          (castam::make-core-field
                           :name "y" :type (core-test-var 2)))))
         (shifted (castam::core-shift record-type 1 0)))
    (is (= 3 (castam::core-var-index
              (castam::core-field-type
               (second (castam::core-record-type-fields shifted))))))))

(test core-shift-threads-let
  (let* ((term (castam::make-core-let
                :binder (core-test-binder "x" (core-test-var 0))
                :value (core-test-var 0)
                :body (castam::make-core-app-group
                       :function (core-test-global "std:f")
                       :arguments (list (core-test-var 0)
                                        (core-test-var 1)))))
         (shifted (castam::core-shift term 1 0))
         (arguments (castam::core-app-group-arguments
                     (castam::core-let-body shifted))))
    (is (= 1 (castam::core-var-index
              (castam::core-binder-type
               (castam::core-let-binder shifted)))))
    (is (= 1 (castam::core-var-index (castam::core-let-value shifted))))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 2 (castam::core-var-index (second arguments))))))

(test core-instantiate-group-preserves-argument-order
  (let* ((body (castam::make-core-app-group
                :function (core-test-global "std:f")
                :arguments (list (core-test-var 1) (core-test-var 0))))
         (result (castam::core-instantiate-group
                  body
                  (list (core-test-global "std:a")
                        (core-test-global "std:b"))))
         (arguments (castam::core-app-group-arguments result)))
    (is (string= "std:a" (castam::core-global-id (first arguments))))
    (is (string= "std:b" (castam::core-global-id (second arguments))))))

(test core-instantiate-group-shifts-under-inner-binders
  (let* ((body (castam::make-core-lam-group
                :binders (list (core-test-binder "z"))
                :body (castam::make-core-app-group
                       :function (core-test-global "std:f")
                       :arguments (list (core-test-var 0)
                                        (core-test-var 1)))))
         (result (castam::core-instantiate-group
                  body (list (core-test-var 0))))
         (arguments (castam::core-app-group-arguments
                     (castam::core-lam-group-body result))))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 1 (castam::core-var-index (second arguments))))))

(test core-instantiate-group-lowers-outer-free-variables
  (let* ((body (castam::make-core-app-group
                :function (core-test-global "std:f")
                :arguments (list (core-test-var 1))))
         (result (castam::core-instantiate-group
                  body (list (core-test-global "std:a"))))
         (argument (first (castam::core-app-group-arguments result))))
    (is (= 0 (castam::core-var-index argument)))))

(test core-environment-registers-and-finds-definitions
  (let* ((empty-environment (castam::empty-core-environment))
         (definition (castam::make-core-definition
                      :id "example:Nat"
                      :kind :inductive
                      :signature (core-test-global "std:Type")
                      :body nil
                      :total-p t
                      :pure-p t))
         (environment (castam::register-core-definition
                       empty-environment
                       definition)))
    (is (null (castam::lookup-core-definition
               empty-environment "example:Nat")))
    (is (eq :inductive
            (castam::core-definition-kind
             (castam::lookup-core-definition environment "example:Nat"))))
    (is (null (castam::lookup-core-definition environment "example:Missing")))
    (signals castam::core-definition-error
      (castam::register-core-definition environment definition))
    (signals castam::core-definition-error
      (castam::register-core-definition
       environment
       (castam::make-core-definition
        :id "example:Invalid" :kind :unknown)))))

(test core-printer-covers-current-core-forms
  (let* ((nat (core-test-global "std:Nat"))
         (binder (core-test-binder "x" nat))
         (field (castam::make-core-field :name "n" :type nat))
         (entry (castam::make-core-record-entry
                 :name "n" :value (core-test-global "std:Z")))
         (cases
           (list
            (cons (core-test-var 2)
                  '(:var 2))
            (cons nat
                  '(:global "std:Nat"))
            (cons (castam::make-core-universe :level (core-test-global "std:Z"))
                  '(:universe (:global "std:Z")))
            (cons (castam::make-core-pi-group
                   :binders (list binder) :result nat :total-p nil)
                  '(:pi-group
                    ((:binder "x" (:global "std:Nat") :default :explicit :runtime))
                    (:global "std:Nat") nil))
            (cons (castam::make-core-lam-group
                   :binders (list binder) :body (core-test-var 0))
                  '(:lam-group
                    ((:binder "x" (:global "std:Nat") :default :explicit :runtime))
                    (:var 0)))
            (cons (castam::make-core-app-group
                   :function (core-test-global "std:f")
                   :arguments (list (core-test-var 0)))
                  '(:app-group (:global "std:f") ((:var 0))))
            (cons (castam::make-core-record-type :fields (list field))
                  '(:record-type
                    ((:field "n" (:global "std:Nat") :default :runtime))))
            (cons (castam::make-core-record-value :entries (list entry))
                  '(:record-value
                    ((:entry "n" (:global "std:Z")))))
            (cons (castam::make-core-projection
                   :object (core-test-global "std:r") :key "n")
                  '(:projection (:global "std:r") "n"))
            (cons (castam::make-core-let
                   :binder binder
                   :value (core-test-global "std:Z")
                   :body (core-test-var 0))
                  '(:let
                    (:binder "x" (:global "std:Nat") :default :explicit :runtime)
                    (:global "std:Z")
                    (:var 0))))))
    (dolist (test-case cases)
      (is (equal (cdr test-case)
                 (castam::core-term->s-expression (car test-case)))))))

(test core-printer-preserves-binder-metadata
  (let ((binder (castam::make-core-binder
                 :name "resource"
                 :type (core-test-global "std:File")
                 :multiplicity :linear
                 :visibility :implicit
                 :relevance :erased)))
    (is (equal
         '(:lam-group
           ((:binder "resource" (:global "std:File") :linear :implicit :erased))
           (:var 0))
         (castam::core-term->s-expression
          (castam::make-core-lam-group
           :binders (list binder)
           :body (core-test-var 0)))))))

(test core-field-metadata-defaults-and-overrides
  (let ((plain (castam::make-core-field
                :name "x" :type (core-test-global "std:Nat")))
        (stealth (castam::make-core-field
                  :name "proof"
                  :type (core-test-global "std:Equal")
                  :multiplicity :affine
                  :relevance :erased)))
    (is (eq :default (castam::core-field-multiplicity plain)))
    (is (eq :runtime (castam::core-field-relevance plain)))
    (is (eq :affine (castam::core-field-multiplicity stealth)))
    (is (eq :erased (castam::core-field-relevance stealth)))
    (is (equal '(:field "proof" (:global "std:Equal") :affine :erased)
               (castam::core-field->s-expression stealth)))))

(test core-printer-covers-literals-and-if
  (let ((cases
          (list
           (cons (castam::make-core-literal :kind :integer :value 42)
                 '(:literal :integer 42))
           (cons (castam::make-core-literal :kind :float :value 1.5)
                 '(:literal :float 1.5))
           (cons (castam::make-core-literal :kind :string :value "yes")
                 '(:literal :string "yes"))
           (cons (castam::make-core-literal :kind :boolean :value t)
                 '(:literal :boolean t))
           (cons (castam::make-core-if
                  :condition (core-test-var 0)
                  :then (castam::make-core-literal :kind :integer :value 1)
                  :else (castam::make-core-literal :kind :integer :value 2))
                 '(:if (:var 0) (:literal :integer 1)
                       (:literal :integer 2))))))
    (dolist (test-case cases)
      (is (equal (cdr test-case)
                 (castam::core-term->s-expression (car test-case)))))))

(test core-shift-walks-literal-and-if
  (let* ((term (castam::make-core-if
                :condition (core-test-var 0)
                :then (castam::make-core-literal :kind :integer :value 1)
                :else (core-test-var 1)))
         (shifted (castam::core-shift term 2 0)))
    (is (castam::core-if-p shifted))
    (is (= 2 (castam::core-var-index
              (castam::core-if-condition shifted))))
    (is (= 3 (castam::core-var-index
              (castam::core-if-else shifted))))
    (is (= 1 (castam::core-literal-value
              (castam::core-if-then shifted))))))
