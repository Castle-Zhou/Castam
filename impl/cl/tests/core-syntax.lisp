(in-package #:castam-tests)

(in-suite castam-unit-tests)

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

(test core-environment-indexed-lookup-preserves-persistence
  (let ((env (castam::empty-core-environment)))
    (dotimes (index 30)
      (setf env
            (castam::register-core-definition
             env
             (castam::make-core-definition
              :id (format nil "example:Def~D" index)
              :kind :function
              :signature (core-test-global "std:Int")
              :body nil
              :total-p t
              :pure-p t))))
    ;; Query deepest entry to trigger hash index construction
    (let ((first-def (castam::lookup-core-definition env "example:Def0"))
          (mid-def (castam::lookup-core-definition env "example:Def15"))
          (last-def (castam::lookup-core-definition env "example:Def29")))
      (is (not (null first-def)))
      (is (string= "example:Def0" (castam::core-definition-id first-def)))
      (is (string= "example:Def15" (castam::core-definition-id mid-def)))
      (is (string= "example:Def29" (castam::core-definition-id last-def)))
      (is (null (castam::lookup-core-definition env "example:Missing")))
      ;; Extending an indexed environment must not mutate the base environment
      (let* ((extra (castam::make-core-definition
                     :id "example:Extra"
                     :kind :function
                     :signature (core-test-global "std:Int")
                     :body nil
                     :total-p t
                     :pure-p t))
             (extended (castam::register-core-definition env extra)))
        (is (eq extra (castam::lookup-core-definition extended "example:Extra")))
        (is (eq first-def (castam::lookup-core-definition extended "example:Def0")))
        (is (null (castam::lookup-core-definition env "example:Extra")))
        (signals castam::core-definition-error
          (castam::register-core-definition extended first-def))))))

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

(test core-printer-covers-literals
  (let ((cases
          (list
           (cons (castam::make-core-literal :kind :integer :value 42)
                 '(:literal :integer 42))
           (cons (castam::make-core-literal :kind :float :value 1.5)
                 '(:literal :float 1.5))
           (cons (castam::make-core-literal :kind :string :value "yes")
                 '(:literal :string "yes")))))
    (dolist (test-case cases)
      (is (equal (cdr test-case)
                 (castam::core-term->s-expression (car test-case)))))))

(test core-shift-walks-literals-and-vars
  (let* ((term (castam::make-core-app-group
                :function (core-test-var 0)
                :arguments (list (castam::make-core-literal
                                  :kind :integer :value 1)
                                 (core-test-var 1))))
         (shifted (castam::core-shift term 2 0)))
    (is (= 2 (castam::core-var-index
              (castam::core-app-group-function shifted))))
    (is (= 3 (castam::core-var-index
              (second (castam::core-app-group-arguments shifted)))))
    (is (= 1 (castam::core-literal-value
              (first (castam::core-app-group-arguments shifted)))))))

(test core-choice-and-constructor-print-and-shift
  (let* ((nat (core-test-global "std:Nat"))
         (spec (castam::make-core-constructor-spec
                :name "S"
                :payload-types (list (core-test-var 0))
                :unique-id nil))
         (choice (castam::make-core-choice
                  :constructors (list spec)
                  :nominal-id nil))
         (constructor (castam::make-core-constructor
                       :owner choice
                       :name "S"
                       :unique-id nil
                       :arguments (list (core-test-var 0)))))
    (is (equal '(:constructor-spec "S" nil ((:var 0)))
               (castam::core-term->s-expression spec)))
    (is (equal '(:choice nil
                         ((:spec "S" nil ((:var 0)))))
               (castam::core-term->s-expression choice)))
    (is (equal '(:constructor
                 (:choice nil ((:spec "S" nil ((:var 0)))))
                 "S" nil ((:var 0)))
               (castam::core-term->s-expression constructor)))
    (let ((shifted (castam::core-shift constructor 1 0)))
      (is (string= "S" (castam::core-constructor-name shifted)))
      (is (= 1 (castam::core-var-index
                (first (castam::core-constructor-arguments shifted))))))))

(test core-case-print-and-shift
  (let* ((binder (core-test-binder "x" (core-test-global "std:Nat")))
         (alternative (castam::make-core-case-alternative
                       :constructor-name "S"
                       :constructor-unique-id nil
                       :binders (list binder)
                       :body (castam::make-core-app-group
                              :function (core-test-global "std:f")
                              :arguments (list (core-test-var 0)
                                               (core-test-var 1)))))
         (case-term (castam::make-core-case
                     :scrutinee (core-test-var 2)
                     :scrutinee-type (core-test-global "std:Nat")
                     :result-type (core-test-global "std:Nat")
                     :alternatives (list alternative)))
         (shifted (castam::core-shift case-term 1 0))
         (shifted-alt (first (castam::core-case-alternatives shifted)))
         (arguments (castam::core-app-group-arguments
                     (castam::core-case-alternative-body shifted-alt))))
    (is (equal '(:alternative
                 "S" nil
                 ((:binder "x" (:global "std:Nat") :default :explicit :runtime))
                 (:app-group (:global "std:f") ((:var 0) (:var 1))))
               (castam::core-term->s-expression alternative)))
    (is (equal '(:case
                 (:var 2)
                 (:global "std:Nat")
                 (:global "std:Nat")
                 ((:alternative
                   "S" nil
                   ((:binder "x" (:global "std:Nat") :default :explicit :runtime))
                   (:app-group (:global "std:f") ((:var 0) (:var 1))))))
               (castam::core-term->s-expression case-term)))
    (is (= 3 (castam::core-var-index
              (castam::core-case-scrutinee shifted))))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 2 (castam::core-var-index (second arguments))))))

(test core-rec-group-print-and-shift
  (let* ((entry (castam::make-core-rec-entry
                 :name "even"
                 :type (core-test-global "std:Nat")
                 :body (castam::make-core-app-group
                        :function (core-test-global "std:f")
                        :arguments (list (core-test-var 0)
                                         (core-test-var 1)))))
         (group (castam::make-core-rec-group :entries (list entry)))
         (shifted (castam::core-shift group 2 0))
         (arguments (castam::core-app-group-arguments
                     (castam::core-rec-entry-body
                      (first (castam::core-rec-group-entries shifted))))))
    (is (equal '(:rec-group
                 ((:rec-entry
                   "even"
                   (:global "std:Nat")
                   (:app-group (:global "std:f") ((:var 0) (:var 1))))))
               (castam::core-term->s-expression group)))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 3 (castam::core-var-index (second arguments))))))

(test core-binder-role-data-walk-shift-and-meta-callback
  (let* ((arg (castam::make-core-app-group
               :function (core-test-global "std:Id")
               :arguments (list (core-test-var 0))))
         (meta-node (castam::make-core-meta
                     :cell (castam::make-meta-cell :id 900001)))
         (binder (castam::make-core-binder
                  :name "$d"
                  :type (core-test-global "std:Type")
                  :role :dictionary
                  :role-data (list :interface-id "std:Id"
                                   :arg-cores (list arg meta-node))))
         (pi-term (castam::make-core-pi-group
                   :binders (list binder)
                   :result (core-test-var 1)
                   :total-p nil))
         (shifted (castam::core-shift pi-term 3 0))
         (shifted-binder (first (castam::core-pi-group-binders shifted)))
         (shifted-args (getf (castam::core-binder-role-data shifted-binder)
                             :arg-cores))
         (visited-ids nil))
    (is (= 3 (castam::core-var-index
              (first (castam::core-app-group-arguments
                      (first shifted-args))))))
    (is (= 4 (castam::core-var-index
              (castam::core-pi-group-result shifted))))
    (castam::core-walk
     pi-term
     (lambda (var depth) (declare (ignore depth)) var)
     0
     (lambda (meta depth)
       (declare (ignore depth))
       (push (castam::meta-cell-id (castam::core-meta-cell meta)) visited-ids)
       meta))
    (is (equal '(900001) visited-ids))))

(defun canonical-test-binder (name)
  (castam::make-core-binder
   :name name
   :type (core-test-global "std:Type")
   :multiplicity :affine
   :visibility :implicit
   :relevance :erased
   :role :proof
   :role-data (list :interface-id "std:Example"
                    :arg-cores (list (core-test-var 0)))))

(test canonical-core-serialization-roundtrip-and-fidelity
  (let* ((binder (canonical-test-binder "p"))
         (other-name-binder (canonical-test-binder "q"))
         (rich-body
           (castam::make-core-app-group
            :function
            (castam::make-core-lam-group
             :binders (list binder)
             :body
             (castam::make-core-let
              :binder (canonical-test-binder "$let")
              :value (castam::make-core-literal :kind :float :value 1.25d0)
              :body
              (castam::make-core-case
               :scrutinee (core-test-var 1)
               :scrutinee-type (core-test-global "std:Bool")
               :result-type (core-test-global "std:Type")
               :motive (core-test-global "std:Id")
               :alternatives
               (list
                (castam::make-core-case-alternative
                 :constructor-name "True"
                 :constructor-unique-id "std:Bool:True"
                 :binders nil
                 :impossible-p nil
                 :body (castam::make-core-refl
                        :type (core-test-global "std:Int")
                        :value (castam::make-core-literal :kind :integer :value 1)))
                (castam::make-core-case-alternative
                 :constructor-name "False"
                 :constructor-unique-id "std:Bool:False"
                 :binders nil
                 :impossible-p t
                 :body nil)))))
            :arguments
            (list
             (castam::make-core-literal :kind :float :value 0.5)
             (castam::make-core-literal :kind :character :value #\λ)
             (castam::make-core-literal :kind :string :value "hi")
             (castam::make-core-choice
              :nominal-id "std:Maybe"
              :constructors
              (list (castam::make-core-constructor-spec
                     :name "Just"
                     :unique-id "u1"
                     :payload-types (list (core-test-global "std:Int"))
                     :payload-multiplicities (list :linear))))
             (castam::make-core-constructor
              :owner (core-test-global "std:Bool")
              :name "True"
              :unique-id "std:Bool:True"
              :arguments nil)
             (castam::make-core-projection
              :object (core-test-global "std:r") :key "field")
             (castam::make-core-coerce
              :term (core-test-var 0) :type (core-test-global "std:Int"))
             (castam::make-core-multiplicity :kind :linear :type (core-test-global "std:Int"))
             (castam::make-core-rewrite
              :motive (core-test-var 0)
              :proof (castam::make-core-acc-intro
                      :types (list (core-test-global "std:Nat"))
                      :relation (core-test-global "std:Less")
                      :indices (list (core-test-var 0))
                      :below (core-test-var 0))
              :value (core-test-var 1))
             (castam::make-core-acc
              :types (list (core-test-global "std:Nat")
                           (core-test-global "std:Nat"))
              :relation (core-test-global "std:LexNat")
              :indices (list (core-test-var 0) (core-test-var 1)))
             (castam::make-core-wf-rec
              :evidence (core-test-var 0)
              :step (core-test-var 1)
              :indices (list (core-test-var 2) (core-test-var 3)))
             (castam::make-core-rec-group
              :entries (list (castam::make-core-rec-entry
                              :name "f"
                              :type (core-test-global "std:Int")
                              :body (core-test-var 0))))
             (castam::make-core-newtype :nominal-id "std:N" :underlying (core-test-global "std:Int")))))
         (term
           (castam::make-core-pi-group
            :binders (list binder)
            :result rich-body
            :total-p t
            :result-relevance :runtime
            :result-multiplicity :affine
            :multiplicity :default))
         (pi-alt
           (castam::make-core-pi-group
            :binders (list binder)
            :result (core-test-global "std:Nat")
            :total-p t))
         (pi-alt2
           (castam::make-core-pi-group
            :binders (list binder)
            :result (core-test-global "std:Nat")
            :total-p t
            :result-relevance :erased)))
    (let* ((sexpr (castam::core-term->canonical-sexpr term :strip-names nil))
           (roundtrip (castam::canonical-sexpr->core-term sexpr))
           (printed (write-to-string sexpr :readably t))
           (reread (let ((*read-eval* nil)) (read-from-string printed))))
      (is (equal sexpr (castam::core-term->canonical-sexpr roundtrip :strip-names nil)))
      (is (equal sexpr reread))
      (is (equal (castam::core-term->canonical-sexpr roundtrip)
                 (castam::core-term->canonical-sexpr
                  (castam::canonical-sexpr->core-term
                   (castam::core-term->canonical-sexpr term))
                  ))))
    (is (equal (castam::core-term->canonical-sexpr (castam::make-core-pi-group :binders (list binder) :result (core-test-global "std:Type")) :strip-names t)
               (castam::core-term->canonical-sexpr (castam::make-core-pi-group :binders (list other-name-binder) :result (core-test-global "std:Type")) :strip-names t)))
    (is (not (equal (castam::core-term->canonical-sexpr (castam::make-core-pi-group :binders (list binder) :result (core-test-global "std:Type")) :strip-names nil)
                    (castam::core-term->canonical-sexpr (castam::make-core-pi-group :binders (list other-name-binder) :result (core-test-global "std:Type")) :strip-names nil))))
    (is (not (castam::core-term-same-shape-p pi-alt pi-alt2)))
    (let ((meta-term (castam::make-core-meta :cell (castam::make-meta-cell :id 777001))))
      (signals castam::core-syntax-error (castam::core-term->canonical-sexpr meta-term))
      (is (equal `(:meta-id 777001) (castam::core-term->canonical-sexpr meta-term :allow-meta t))))))

(test case-alternative-index-binders-walk-and-serialize
  (let* ((k-binder (castam::make-core-binder
                    :name "k" :type (core-test-global "std:Nat")
                    :multiplicity :default :visibility :explicit
                    :relevance :erased))
         (p-binder (castam::make-core-binder
                    :name "rest" :type (core-test-global "std:Nat")
                    :multiplicity :default :visibility :explicit
                    :relevance :runtime))
         (body (castam::make-core-app-group
                :function (castam::make-core-var :index 2)
                :arguments (list (castam::make-core-var :index 1)
                                 (castam::make-core-var :index 0))))
         (alt (castam::make-core-case-alternative
               :constructor-name "Cons" :constructor-unique-id nil
               :binders (list p-binder) :index-binders (list k-binder)
               :body body))
         (shifted (castam::core-walk
                   alt
                   (lambda (var depth)
                     (if (>= (castam::core-var-index var) depth)
                         (castam::make-core-var
                          :index (1+ (castam::core-var-index var)))
                         var))
                   0))
         (s-body (castam::core-case-alternative-body shifted)))
    (is (= 3 (castam::core-var-index (castam::core-app-group-function s-body))))
    (is (= 1 (castam::core-var-index (first (castam::core-app-group-arguments s-body)))))
    (is (= 0 (castam::core-var-index (second (castam::core-app-group-arguments s-body)))))
    (is (= 1 (length (castam::core-case-alternative-index-binders shifted))))
    (let* ((sexpr (castam::core-term->canonical-sexpr alt :strip-names nil))
           (rt (castam::canonical-sexpr->core-term sexpr)))
      (is (= 1 (length (castam::core-case-alternative-index-binders rt))))
      (is (equal sexpr (castam::core-term->canonical-sexpr rt :strip-names nil))))))

(test core-constructor-spec-proof-binders-walk-and-serialize
  (let* ((nat (core-test-global "std:Nat"))
         (pb (castam::make-core-binder
              :name "$proof0"
              :type (castam::make-equal-type-application
                     nat (core-test-var 0) (core-test-var 1))
              :multiplicity :default
              :visibility :implicit
              :relevance :erased))
         (spec (castam::make-core-constructor-spec
                :name "Even"
                :payload-types (list nat)
                :payload-multiplicities (list :default)
                :payload-names (list "half")
                :proof-binders (list pb)))
         ;; Shifting outer free variable (index 1 inside proof-binder -> index 2;
         ;; payload var at index 0 stays 0)
         (shifted (castam::core-shift spec 1 0))
         (shifted-pb-type (castam::core-binder-type
                           (first (castam::core-constructor-spec-proof-binders shifted))))
         (shifted-args (castam::core-app-group-arguments shifted-pb-type)))
    (is (= 0 (castam::core-var-index (first shifted-args))))
    (is (= 2 (castam::core-var-index (second shifted-args))))
    (let* ((sexpr (castam::core-term->canonical-sexpr spec :strip-names t))
           (rt (castam::canonical-sexpr->core-term sexpr)))
      (is (= 1 (length (castam::core-constructor-spec-proof-binders rt))))
      (is (equal sexpr (castam::core-term->canonical-sexpr rt :strip-names t))))))
