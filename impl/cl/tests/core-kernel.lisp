(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun kt-env ()
  (castam::standard-core-environment))

(defun kt-ctx ()
  (castam::empty-kernel-context))

(defun kt-global (id)
  (castam::make-core-global :id id))

(defun kt-bool (value)
  (castam::make-core-constructor
   :owner (kt-global "std:Bool")
   :name (if value "True" "False")
   :unique-id (if value "std:True" "std:False")
   :arguments nil))

(defun kt-var (index)
  (castam::make-core-var :index index))

(defun kt-literal (kind value &key span)
  (castam::make-core-literal :kind kind :value value :span span))

(defun kt-app (function arguments &key span)
  (castam::make-core-app-group
   :function function :arguments arguments :span span))

(defun kt-binder (name type &key
                             (multiplicity :default)
                             (visibility :explicit)
                             span)
  (castam::make-core-binder
   :name name :type type
   :multiplicity multiplicity
   :visibility visibility
   :span span))

(defun kt-pi (binders result &key total-p span)
  (castam::make-core-pi-group
   :binders binders :result result
   :total-p total-p :span span))

(defun kt-lam (binders body &key span)
  (castam::make-core-lam-group
   :binders binders :body body :span span))

(defun kt-record-type (fields &key span)
  (castam::make-core-record-type :fields fields :span span))

(defun kt-field (name type &key
                            (multiplicity :default)
                            span)
  (castam::make-core-field
   :name name :type type
   :multiplicity multiplicity
   :span span))

(defun kt-record-value (entries &key span)
  (castam::make-core-record-value :entries entries :span span))

(defun kt-entry (name value &key span)
  (castam::make-core-record-entry
   :name name :value value :span span))

(defun kt-projection (object key &key span)
  (castam::make-core-projection
   :object object :key key :span span))

(defun kt-let (binder value body &key span)
  (castam::make-core-let
   :binder binder :value value :body body :span span))

(defun kt-universe (level &key span)
  (castam::make-core-universe :level level :span span))

(defun kt-type-value (env ctx term)
  (castam::kernel-evaluate-type env ctx term))

(defun kt-error (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (castam::core-type-error (condition)
      condition)))

(defun kt-error-code (thunk)
  (let ((condition (kt-error thunk)))
    (and condition (castam::core-type-error-code condition))))

(defun kt-level-wise (env term)
  (castam::sem-universe-level
   (castam::infer-core-term env (kt-ctx) term)))

(test kernel-standard-types-and-literals
  (let* ((env (kt-env))
         (ctx (kt-ctx)))
    (let ((type (castam::infer-core-term env ctx (kt-global "std:Int"))))
      (is (castam::sem-universe-p type))
      (is (castam::level-equal-p
           (castam::sem-universe-level type)
           (castam::make-sem-level-zero))))
    (dolist (pair '(("std:Float" :float 1.5)
                    ("std:Int" :integer 7)
                    ("std:String" :string "s")
                    ("std:Char" :character #\a)))
      (let* ((name (first pair))
             (kind (second pair))
             (value (third pair))
             (literal (kt-literal kind value))
             (type (castam::infer-core-term env ctx literal))
             (expected (castam::make-sem-neutral-global name)))
        (multiple-value-bind (ok reason)
            (castam::convert-type type expected)
          (is (not (null ok)))
          (is (eq :equal reason)))))
    (let* ((expected (kt-type-value env ctx (kt-global "std:Int")))
           (term (kt-literal :integer 3)))
      (is (eq term
              (castam::check-core-term env ctx term expected))))
    (let ((condition
            (kt-error
             (lambda ()
               (castam::check-core-term
                env ctx (kt-literal :integer 3)
                (kt-type-value env ctx (kt-global "std:String")))))))
      (is (not (null condition)))
      (is (eq :type-mismatch
              (castam::core-type-error-code condition)))
      (is (castam::core-type-error-expected condition))
      (is (castam::core-type-error-actual condition)))
    (let ((unit-type (kt-type-value env ctx (kt-global "std:Unit")))
          (unit-value (kt-record-value nil)))
      (is (eq unit-value
              (castam::check-core-term env ctx unit-value unit-type))))
    (let ((true-global (kt-global "std:True"))
          (bool-type (kt-type-value env ctx (kt-global "std:Bool"))))
      (let ((value (castam::eval-core true-global nil env)))
        (is (castam::sem-constructor-p value))
        (is (string= "True" (castam::sem-constructor-name value)))
        (is (string= "std:True" (castam::sem-constructor-unique-id value))))
      (multiple-value-bind (ok reason)
          (castam::convert-type
           (castam::infer-core-term env ctx true-global)
           bool-type)
        (is (not (null ok)))
        (is (eq :equal reason))))))

(test kernel-universe-levels
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (zero (kt-global "std:Z"))
         (universe-zero-term (kt-universe zero))
         (inferred (castam::infer-core-term env ctx universe-zero-term))
         (succ-zero (castam::make-sem-level-succ
                     (castam::make-sem-level-zero))))
    (is (castam::sem-universe-p inferred))
    (is (castam::level-equal-p
         (castam::sem-universe-level inferred)
         succ-zero))
    (let ((expected (castam::make-sem-universe :level succ-zero)))
      (is (eq universe-zero-term
              (castam::check-core-term
               env ctx universe-zero-term expected))))
    (let ((wrong (castam::make-sem-universe
                  :level (castam::make-sem-level-zero))))
      (is (eq :type-mismatch
              (kt-error-code
               (lambda ()
                 (castam::check-core-term
                  env ctx universe-zero-term wrong)))))))
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int-term (kt-global "std:Int"))
         (universe-zero (castam::make-sem-universe
                         :level (castam::make-sem-level-zero)))
         (universe-one (castam::make-sem-universe
                        :level (castam::make-sem-level-succ
                                (castam::make-sem-level-zero)))))
    (is (eq int-term
            (castam::check-core-term
             env ctx int-term universe-zero)))
    (is (eq int-term
            (castam::check-core-term
             env ctx int-term universe-one))))
  (let* ((env (kt-env))
         (ctx (kt-ctx)))
    (is (eq :invalid-universe-level
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-universe (kt-bool t)))))))))

(test kernel-type-universe-constructor
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (zero-ctor (castam::make-core-constructor
                     :owner (kt-global "std:Nat")
                     :name "Z"
                     :unique-id "std:Nat:ctor:Z"
                     :arguments nil))
         (succ-ctor (castam::make-core-constructor
                     :owner (kt-global "std:Nat")
                     :name "S"
                     :unique-id "std:Nat:ctor:S"
                     :arguments (list zero-ctor)))
         (one-term (kt-app (kt-global "std:TypeUniverse")
                           (list succ-ctor)))
         (level-one (castam::make-sem-level-succ
                     (castam::make-sem-level-zero)))
         (level-two (castam::make-sem-level-succ level-one))
         (inferred (castam::infer-core-term env ctx one-term))
         (value (castam::eval-core one-term nil env)))
    (is (castam::sem-universe-p inferred))
    (is (castam::level-equal-p
         (castam::sem-universe-level inferred)
         level-two))
    (is (castam::sem-universe-p value))
    (is (castam::level-equal-p
         (castam::sem-universe-level value)
         level-one))))

(test kernel-pi-lambda-application
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int (kt-global "std:Int"))
         (string (kt-global "std:String"))
         (pi-term (kt-pi (list (kt-binder "x" int)
                               (kt-binder "y" string))
                         int)))
    (let ((inferred (castam::infer-core-term env ctx pi-term)))
      (is (castam::sem-universe-p inferred))
      (is (eq :yes
              (castam::level-leq
               (castam::sem-universe-level inferred)
               (castam::make-sem-level-zero)))))
    (let* ((lam-term
             (kt-lam (list (kt-binder "x" int)
                           (kt-binder "y" string))
                     (kt-var 0)))
           (lam-type (castam::infer-core-term env ctx lam-term)))
      (is (castam::sem-pi-group-p lam-type))
      (let ((result-type (castam::instantiate-pi-result
                          lam-type
                          (list (kt-literal :integer 1)
                                (kt-literal :string "s")))))
        (is (castam::sem-neutral-p result-type))
        (is (equal "std:String"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head result-type))))))
    (let* ((lam-term
             (kt-lam (list (kt-binder "x" int)
                           (kt-binder "y" string))
                     (kt-var 1)))
           (app-term
             (kt-app lam-term
                     (list (kt-literal :integer 1)
                           (kt-literal :string "s")))))
      (is (castam::sem-neutral-p
           (castam::infer-core-term env ctx app-term)))
      (is (eq app-term
              (castam::check-core-term
               env ctx app-term
               (kt-type-value env ctx int)))))
    (is (eq :arity-mismatch
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-app
                 (kt-lam (list (kt-binder "x" int)
                               (kt-binder "y" string))
                         (kt-var 0))
                 (list (kt-literal :integer 1))))))))
    (is (eq :arity-mismatch
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-app
                 (kt-lam nil (kt-literal :integer 1))
                 (list (kt-literal :integer 1))))))))
    (is (eq :not-a-function
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-app (kt-literal :integer 1) nil))))))
    (is (eq :unbound-variable
            (kt-error-code
             (lambda ()
               (castam::infer-core-term env ctx (kt-var 0))))))
    (is (eq :unknown-global
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx (kt-global "m:missing"))))))
    (let ((condition
            (kt-error
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-app
                 (kt-lam (list (kt-binder "x" int))
                         (kt-var 0))
                 (list (kt-literal :string "no"))))))))
      (is (not (null condition)))
      (is (eq :type-mismatch
              (castam::core-type-error-code condition))))))

(test kernel-lambda-check-and-binder-compatibility
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int (kt-global "std:Int"))
         (pi-value (kt-type-value
                    env ctx
                    (kt-pi (list (kt-binder "x" int)) int))))
    (let ((lam (kt-lam (list (kt-binder "x" int)) (kt-var 0))))
      (is (eq lam
              (castam::check-core-term env ctx lam pi-value))))
    (is (eq :binder-type-mismatch
            (kt-error-code
             (lambda ()
               (castam::check-core-term
                env ctx
                (kt-lam (list (kt-binder "x" int)) (kt-var 0))
                (kt-type-value
                 env ctx
                 (kt-pi (list (kt-binder "x" (kt-global "std:String")))
                        int)))))))
    (is (eq :binder-mismatch
            (kt-error-code
             (lambda ()
               (castam::check-core-term
                env ctx
                (kt-lam (list (kt-binder "x" int :multiplicity :erased))
                        (kt-var 0))
                pi-value)))))
    (is (eq :arity-mismatch
            (kt-error-code
             (lambda ()
               (castam::check-core-term
                env ctx
                (kt-lam (list (kt-binder "x" int)
                              (kt-binder "y" int))
                        (kt-var 0))
                pi-value)))))))

(test kernel-dependent-pi-instantiation
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (type-term (kt-universe (kt-global "std:Z")))
         (pi-term
           (kt-pi
            (list (kt-binder "A" type-term :multiplicity :erased)
                  (kt-binder "x" (kt-var 0)))
            (kt-var 1)))
         (pi-type (kt-type-value env ctx pi-term)))
    (is (castam::sem-pi-group-p pi-type))
    (let* ((lam-term
             (kt-lam
              (list (kt-binder "A" type-term :multiplicity :erased)
                    (kt-binder "x" (kt-var 0)))
              (kt-var 0)))
           (app-term
             (kt-app lam-term
                     (list (kt-global "std:Int")
                           (kt-literal :integer 42))))
           (result-type (castam::infer-core-term env ctx app-term)))
      (is (castam::sem-neutral-p result-type))
      (is (equal "std:Int"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head result-type)))))
    (is (eq :type-mismatch
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-app
                 (kt-lam
                  (list (kt-binder "A" type-term :multiplicity :erased)
                        (kt-binder "x" (kt-var 0)))
                  (kt-var 0))
                 (list (kt-global "std:Int")
                       (kt-literal :string "no"))))))))
    (is (eq :type-mismatch
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-app
                 (kt-lam
                  (list (kt-binder "A" type-term :multiplicity :erased)
                        (kt-binder "x" (kt-var 0)))
                  (kt-var 0))
                 (list (kt-literal :integer 42)
                       (kt-literal :integer 1))))))))))

(test kernel-record-type-values-and-projections
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int (kt-global "std:Int"))
         (bool (kt-global "std:Bool"))
         (record-term (kt-record-type
                       (list (kt-field "n" int)
                             (kt-field "flag" bool))))
         (swapped-term (kt-record-type
                        (list (kt-field "flag" bool)
                              (kt-field "n" int))))
         (record-type (kt-type-value env ctx record-term)))
    (let ((inferred (castam::infer-core-term env ctx record-term)))
      (is (castam::sem-universe-p inferred))
      (is (eq :yes
              (castam::level-leq
               (castam::sem-universe-level inferred)
               (castam::make-sem-level-zero)))))
    (multiple-value-bind (ok reason)
        (castam::convert-type
         record-type
         (kt-type-value env ctx swapped-term))
      (is (not ok))
      (is (keywordp reason)))
    (let ((value (kt-record-value
                  (list (kt-entry "n" (kt-literal :integer 3))
                        (kt-entry "flag" (kt-bool t))))))
      (is (eq value
              (castam::check-core-term env ctx value record-type))))
    (dolist (value (list
                    (kt-record-value
                     (list (kt-entry "flag" (kt-bool t))
                           (kt-entry "n" (kt-literal :integer 3))))
                    (kt-record-value
                     (list (kt-entry "n" (kt-literal :integer 3))))
                    (kt-record-value
                     (list (kt-entry "n" (kt-literal :integer 3))
                           (kt-entry "flag" (kt-bool t))
                           (kt-entry "extra" (kt-literal :integer 4))))))
      (is (eq :record-field-mismatch
              (kt-error-code
               (lambda ()
                 (castam::check-core-term env ctx value record-type))))))
    (is (eq :type-mismatch
            (kt-error-code
             (lambda ()
               (castam::check-core-term
                env ctx
                (kt-record-value
                 (list (kt-entry "n" (kt-literal :string "bad"))
                       (kt-entry "flag" (kt-bool t))))
                record-type)))))
    (is (eq :duplicate-field
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-record-type
                 (list (kt-field "n" int)
                       (kt-field "n" int))))))))
    (let* ((ctx-with-record
             (castam::kernel-context-extend
              ctx "r" record-type))
           (proj-flag (kt-projection (kt-var 0) "flag"))
           (flag-type (castam::infer-core-term
                       env ctx-with-record proj-flag)))
      (multiple-value-bind (ok reason)
          (castam::convert-type
           flag-type
           (kt-type-value env ctx bool))
        (is (not (null ok)))
        (is (eq :equal reason))))
    (let* ((ctx-with-record
             (castam::kernel-context-extend ctx "r" record-type)))
      (is (eq :missing-field
              (kt-error-code
               (lambda ()
                 (castam::infer-core-term
                  env ctx-with-record
                  (kt-projection (kt-var 0) "missing"))))))
      (let* ((int-type (kt-type-value env ctx int))
             (ctx-int (castam::kernel-context-extend ctx "x" int-type)))
        (is (eq :not-a-record
                (kt-error-code
                 (lambda ()
                   (castam::infer-core-term
                    env ctx-int
                    (kt-projection (kt-var 0) "n"))))))))
    (let* ((dependent-record
             (kt-record-type
              (list (kt-field "A" (kt-universe (kt-global "std:Z"))
                              :multiplicity :erased)
                    (kt-field "x" (kt-var 0)))))
           (dependent-type (kt-type-value env ctx dependent-record)))
      (is (castam::sem-record-type-p dependent-type))
      (let* ((ctx-dep
               (castam::kernel-context-extend
                ctx "r" dependent-type))
             (proj (kt-projection (kt-var 0) "x"))
             (proj-type (castam::infer-core-term env ctx-dep proj)))
        (is (castam::sem-neutral-p proj-type))
        (let ((spine (castam::sem-neutral-spine proj-type)))
          (is (= 1 (length spine)))
          (is (castam::sem-neutral-projection-p (first spine)))
          (is (equal "A"
                     (castam::sem-neutral-projection-key
                      (first spine))))))
      (let ((value
              (kt-record-value
               (list (kt-entry "A" (kt-global "std:Int"))
                     (kt-entry "x" (kt-literal :integer 5))))))
        (is (eq value
                (castam::check-core-term
                 env ctx value dependent-type)))))))

(test kernel-case-and-let
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int (kt-global "std:Int"))
         (case-term
           (castam::make-core-case
            :scrutinee (kt-bool t)
            :scrutinee-type (kt-global "std:Bool")
            :result-type int
            :motive nil
            :alternatives
            (list
             (castam::make-core-case-alternative
              :constructor-name "True"
              :constructor-unique-id "std:True"
              :binders nil
              :body (kt-literal :integer 1))
             (castam::make-core-case-alternative
              :constructor-name "False"
              :constructor-unique-id "std:False"
              :binders nil
              :body (kt-literal :integer 2))))))
    (let ((type (castam::infer-core-term env ctx case-term)))
      (is (castam::sem-neutral-p type))
      (is (equal "std:Int"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head type)))))
    (is (eq case-term
            (castam::check-core-term
             env ctx case-term
             (kt-type-value env ctx int))))
    (is (eq :not-a-choice
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (castam::make-core-case
                 :scrutinee (kt-literal :integer 1)
                 :scrutinee-type (kt-global "std:Bool")
                 :result-type int
                 :motive nil
                 :alternatives
                 (list
                  (castam::make-core-case-alternative
                   :constructor-name "True"
                   :constructor-unique-id "std:True"
                   :binders nil
                   :body (kt-literal :integer 1))
                  (castam::make-core-case-alternative
                   :constructor-name "False"
                   :constructor-unique-id "std:False"
                   :binders nil
                   :body (kt-literal :integer 2))))))))))
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int-type (kt-type-value env ctx (kt-global "std:Int")))
         (let-term
           (kt-let (kt-binder "x" (kt-global "std:Int"))
                   (kt-literal :integer 42)
                   (kt-var 0))))
    (let ((type (castam::infer-core-term env ctx let-term)))
      (multiple-value-bind (ok reason)
          (castam::convert-type type
                                (castam::make-sem-neutral-global "std:Int"))
        (is (not (null ok)))
        (is (eq :equal reason))))
    (is (eq let-term
            (castam::check-core-term env ctx let-term int-type)))
    (is (eq :type-mismatch
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-let (kt-binder "x" (kt-global "std:Int"))
                        (kt-literal :string "no")
                        (kt-var 0)))))))
    (is (eq :unbound-variable
            (kt-error-code
             (lambda ()
               (castam::infer-core-term
                env ctx
                (kt-let (kt-binder "x" (kt-global "std:Int"))
                        (kt-literal :integer 1)
                        (kt-var 1))))))))
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (type-term (kt-universe (kt-global "std:Z")))
         (let-term
           (kt-let
            (kt-binder "A" type-term :multiplicity :erased)
            (kt-global "std:Int")
            (kt-lam (list (kt-binder "x" (kt-var 0)))
                    (kt-var 0))))
         (inferred (castam::infer-core-term env ctx let-term))
         (domain (castam::instantiate-pi-domain inferred nil)))
    (is (castam::sem-pi-group-p inferred))
    (is (castam::sem-neutral-p domain))
    (is (equal "std:Int"
               (castam::sem-neutral-head-value
                (castam::sem-neutral-head domain))))))

(test kernel-definitions-and-program
  (let* ((env (kt-env))
         (int-term (kt-global "std:Int"))
         (literal (kt-literal :integer 42))
         (span (castam::make-span
                :start-line 1 :start-column 1
                :end-line 1 :end-column 3))
         (definition
           (castam::make-core-definition
            :id "m:answer"
            :kind :alias
            :signature int-term
            :body literal
            :total-p t
            :pure-p t
            :span span)))
    (is (eq definition
            (castam::check-core-definition env definition)))
    (let ((condition
            (kt-error
             (lambda ()
               (castam::check-core-definition
                env
                (castam::make-core-definition
                 :id "m:bad"
                 :kind :alias
                 :signature int-term
                 :body (kt-literal :string "no")
                 :total-p t
                 :pure-p t))))))
      (is (not (null condition)))
      (is (eq :type-mismatch (castam::core-type-error-code condition))))
    (is (eq :not-a-type
            (kt-error-code
             (lambda ()
               (castam::check-core-definition
                env
                (castam::make-core-definition
                 :id "m:badSig"
                 :kind :alias
                 :signature (kt-literal :integer 1)
                 :body (kt-literal :integer 1)
                 :total-p t
                 :pure-p t))))))
    (is (eq :missing-body
            (kt-error-code
             (lambda ()
               (castam::check-core-definition
                env
                (castam::make-core-definition
                 :id "m:empty"
                 :kind :alias
                 :signature int-term
                 :body nil
                 :total-p t
                 :pure-p t))))))
    (is (eq :invalid-oracle-definition
            (kt-error-code
             (lambda ()
               (castam::check-core-definition
                env
                (castam::make-core-definition
                 :id "m:oracle"
                 :kind :oracle
                 :signature int-term
                 :body literal
                 :total-p t
                 :pure-p t))))))
    (is (eq :unknown-global
            (kt-error-code
             (lambda ()
               (castam::check-core-definition
                env
                (castam::make-core-definition
                 :id "m:self"
                 :kind :alias
                 :signature int-term
                 :body (kt-global "m:self")
                 :total-p t
                 :pure-p t))))))
    (let* ((first (castam::make-core-definition
                   :id "m:x"
                   :kind :alias
                   :signature int-term
                   :body literal
                   :total-p t
                   :pure-p t))
           (second (castam::make-core-definition
                    :id "m:y"
                    :kind :alias
                    :signature int-term
                    :body (kt-global "m:x")
                    :total-p t
                    :pure-p t))
           (program (castam::check-core-program env (list first second))))
      (is (castam::checked-program-p program))
      (is (= 2 (length (castam::checked-program-definitions program))))
      (is (castam::lookup-core-definition
           (castam::checked-program-global-env program) "m:y"))
      (is (= 42
             (castam::sem-literal-value
              (castam::eval-core
               (kt-global "m:y") nil
               (castam::checked-program-global-env program))))))
    (is (eq :duplicate-definition
            (kt-error-code
             (lambda ()
               (castam::check-core-program
                env
                (list
                 (castam::make-core-definition
                  :id "m:dup" :kind :alias
                  :signature int-term :body literal
                  :total-p t :pure-p t)
                 (castam::make-core-definition
                  :id "m:dup" :kind :alias
                  :signature int-term :body literal
                  :total-p t :pure-p t)))))))))

(test kernel-choice-constructor-case-and-iota
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int-term (kt-global "std:Int"))
         (type-term (kt-universe (kt-global "std:Z")))
         (some-spec
           (castam::make-core-constructor-spec
            :name "Some" :payload-types (list int-term)))
         (none-spec
           (castam::make-core-constructor-spec
            :name "None" :payload-types nil))
         (choice-term
           (castam::make-core-choice
            :constructors (list some-spec none-spec)
            :nominal-id nil))
         (choice-definition
           (castam::make-core-definition
            :id "m:maybe" :kind :alias
            :signature type-term :body choice-term
            :total-p t :pure-p t))
         (env (castam::register-core-definition
               env
               (castam::check-core-definition env choice-definition)))
         (some-value
           (castam::make-core-constructor
            :owner (kt-global "m:maybe")
            :name "Some"
            :arguments (list (kt-literal :integer 42))))
         (case-term
           (castam::make-core-case
            :scrutinee some-value
            :scrutinee-type (kt-global "m:maybe")
            :result-type int-term
            :alternatives
            (list
             (castam::make-core-case-alternative
              :constructor-name "Some"
              :binders (list (kt-binder "x" int-term))
              :body (kt-var 0))
             (castam::make-core-case-alternative
              :constructor-name "None"
              :binders nil
              :body (kt-literal :integer 0))))))
    (is (castam::sem-choice-type-p
         (castam::infer-core-term env ctx some-value)))
    (is (castam::sem-neutral-p
         (castam::infer-core-term env ctx case-term)))
    (let ((result (castam::eval-core case-term nil env)))
      (is (castam::sem-literal-p result))
      (is (= 42 (castam::sem-literal-value result))))
    (let* ((scrutinee-neutral (castam::make-sem-neutral-var 0))
           (blocked-term
             (castam::make-core-case
              :scrutinee (kt-var 0)
              :scrutinee-type (kt-global "m:maybe")
              :result-type int-term
              :alternatives (castam::core-case-alternatives case-term)))
           (blocked
             (castam::eval-core blocked-term (list scrutinee-neutral) env)))
      (is (castam::sem-blocked-case-p blocked))
      (is (castam::core-case-p
           (castam::readback-value blocked 1))))))

(test kernel-choice-structural-and-nominal-identity
  (let* ((int-term (kt-global "std:Int"))
         (some-spec
           (castam::make-core-constructor-spec
            :name "Some" :payload-types (list int-term)))
         (none-spec
           (castam::make-core-constructor-spec
            :name "None" :payload-types nil))
         (left (castam::eval-core
                (castam::make-core-choice
                 :constructors (list some-spec none-spec))
                nil nil))
         (right (castam::eval-core
                 (castam::make-core-choice
                  :constructors (list none-spec some-spec))
                 nil nil))
         (nominal-a (castam::eval-core
                     (castam::make-core-choice
                      :constructors (list some-spec)
                      :nominal-id "m:A")
                     nil nil))
         (nominal-b (castam::eval-core
                     (castam::make-core-choice
                      :constructors (list some-spec)
                      :nominal-id "m:B")
                     nil nil)))
    (is (castam::convert-type left right))
    (multiple-value-bind (ok reason)
        (castam::convert-type nominal-a nominal-b)
      (is (not ok))
      (is (eq :nominal-mismatch reason)))))

(test kernel-recursive-types-and-positivity
  (let* ((env (kt-env))
         (type-term (kt-universe (kt-global "std:Z")))
         (nat-choice
           (castam::make-core-choice
            :constructors
            (list
             (castam::make-core-constructor-spec
              :name "Z" :payload-types nil)
             (castam::make-core-constructor-spec
              :name "S"
              :payload-types (list (kt-global "m:nat"))))
            :nominal-id "m:nat"))
         (nat-definition
           (castam::make-core-definition
            :id "m:nat" :kind :inductive
            :signature type-term :body nat-choice
            :total-p t :pure-p t)))
    (is (eq nat-definition
            (castam::check-core-definition env nat-definition)))
    (let* ((bad-choice
             (castam::make-core-choice
              :constructors
              (list
               (castam::make-core-constructor-spec
                :name "Mk"
                :payload-types
                (list
                 (kt-pi (list (kt-binder "x" (kt-global "m:bad")))
                        (kt-global "std:Int")))))
              :nominal-id "m:bad"))
           (bad-definition
             (castam::make-core-definition
              :id "m:bad" :kind :inductive
              :signature type-term :body bad-choice
              :total-p t :pure-p t)))
      (is (eq :non-positive-recursive-type
              (kt-error-code
               (lambda ()
                 (castam::check-core-definition env bad-definition))))))))

(test kernel-recursive-function-and-rec-group
  (let* ((env (kt-env))
         (int-term (kt-global "std:Int"))
         (pi-term (kt-pi (list (kt-binder "x" int-term)) int-term))
         (rec-definition
           (castam::make-core-definition
            :id "m:loop" :kind :recursive-function
            :signature pi-term
            :body (kt-lam
                   (list (kt-binder "x" int-term))
                   (kt-app (kt-global "m:loop") (list (kt-var 0))))
            :total-p nil :pure-p t))
         (group
           (castam::make-core-rec-group
            :entries
            (list
             (castam::make-core-rec-entry
              :name "id" :type pi-term
              :body (kt-lam (list (kt-binder "x" int-term))
                            (kt-var 0)))
             (castam::make-core-rec-entry
              :name "call" :type pi-term
              :body (kt-lam (list (kt-binder "y" int-term))
                            (kt-app (kt-var 2) (list (kt-var 0)))))))))
    (is (eq rec-definition
            (castam::check-core-definition env rec-definition)))
    (let ((record-type (castam::infer-core-term env (kt-ctx) group)))
      (is (castam::sem-record-type-p record-type))
      (is (= 2 (length (castam::core-record-type-fields
                        (castam::sem-record-type-term record-type)))))
      (let* ((value (castam::eval-core group nil env))
             (call-closure (castam::sem-record-entry-value
                            (second (castam::sem-record-value-entries value))))
             (applied (castam::apply-semantic-function
                       call-closure
                       (list (castam::eval-core (kt-literal :integer 7)
                                                nil env)))))
        (is (castam::sem-literal-p applied))
        (is (= 7 (castam::sem-literal-value applied)))))))

(test kernel-error-metadata-preserves-span-and-term
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (span (castam::make-span
                :start-line 3 :start-column 2
                :end-line 3 :end-column 5))
         (term (kt-app (kt-literal :integer 1) nil :span span))
         (condition
           (kt-error
            (lambda ()
              (castam::infer-core-term env ctx term)))))
    (is (not (null condition)))
    (is (eq :not-a-function
            (castam::core-type-error-code condition)))
    (is (eq span (castam::core-type-error-span condition)))
    (is (eq term (castam::core-type-error-term condition)))))

(test kernel-case-rejects-duplicate-and-unknown-alternatives
  (let* ((env (kt-env))
         (ctx (kt-ctx))
         (int-term (kt-global "std:Int"))
         (type-term (kt-universe (kt-global "std:Z")))
         (choice-term
           (castam::make-core-choice
            :constructors
            (list (castam::make-core-constructor-spec
                   :name "A" :payload-types nil)
                  (castam::make-core-constructor-spec
                   :name "B" :payload-types nil))))
         (choice-def
           (castam::make-core-definition
            :id "m:c" :kind :alias
            :signature type-term :body choice-term
            :total-p t :pure-p t))
         (env (castam::register-core-definition
               env
               (castam::check-core-definition env choice-def)))
         (make-case
           (lambda (constructor-name)
             (castam::make-core-case
              :scrutinee (kt-var 0)
              :scrutinee-type (kt-global "m:c")
              :result-type int-term
              :alternatives
              (list (castam::make-core-case-alternative
                     :constructor-name constructor-name
                     :binders nil
                     :body (kt-literal :integer 1))))))
         (case-context
           (castam::kernel-context-extend
            ctx "x" (kt-type-value env ctx (kt-global "m:c")))))
    (is (eq :unknown-constructor
            (kt-error-code
             (lambda ()
               (castam::infer-core-term env case-context
                                        (funcall make-case "Missing"))))))
    (let ((duplicate
            (castam::make-core-case
             :scrutinee (kt-var 0)
             :scrutinee-type (kt-global "m:c")
             :result-type int-term
             :alternatives
             (list (castam::make-core-case-alternative
                    :constructor-name "A" :binders nil
                    :body (kt-literal :integer 1))
                   (castam::make-core-case-alternative
                    :constructor-name "A" :binders nil
                    :body (kt-literal :integer 2))))))
      (is (eq :duplicate-case-alternative
              (kt-error-code
               (lambda ()
                 (castam::infer-core-term env case-context duplicate))))))))

(test kernel-rejects-index-binders-on-non-family-case
  (let* ((env (kt-env))
         (ctx0 (kt-ctx))
         (ctx (castam::kernel-context-extend
               ctx0 "b" (kt-type-value env ctx0 (kt-global "std:Bool"))))
         (k-binder (kt-binder "k" (kt-global "std:Nat") :multiplicity :erased))
         (term (castam::make-core-case
                :scrutinee (kt-var 0)
                :scrutinee-type (kt-global "std:Bool")
                :result-type (kt-global "std:Int")
                :alternatives
                (list (castam::make-core-case-alternative
                       :constructor-name "True" :binders nil
                       :index-binders (list k-binder)
                       :body (kt-literal :integer 1))))))
    (is (eq :invalid-case-index-binders
            (kt-error-code
             (lambda () (castam::infer-core-term env ctx term)))))))

(test kernel-wf-rec-soundness-and-multi-arg
  (let* ((env (kt-env))
         (ctx0 (kt-ctx))
         (nat (kt-global "std:Nat"))
         (int (kt-global "std:Int"))
         (bool-t (kt-global "std:Bool"))
         (rel1 (kt-lam (list (kt-binder "y" nat) (kt-binder "x" nat))
                       (castam::make-equal-type-application
                        nat (kt-var 1) (kt-var 0))))
         (rel2 (kt-lam (list (kt-binder "y1" nat) (kt-binder "y2" nat)
                             (kt-binder "x1" nat) (kt-binder "x2" nat))
                       (castam::make-equal-type-application
                        nat (kt-var 3) (kt-var 1))))
         (acc1-type (castam::make-core-acc
                     :types (list nat) :relation rel1 :indices (list (kt-var 0))))
         (acc2-type (castam::make-core-acc
                     :types (list nat nat)
                     :relation rel2
                     :indices (list (kt-var 1) (kt-var 0)))))
    ;; 1. Rejects step whose rec result type differs from step result type (Int vs Bool)
    (let* ((ctx (castam::kernel-context-extend
                 ctx0 "n" (kt-type-value env ctx0 nat)))
           (ctx (castam::kernel-context-extend
                 ctx "ev" (kt-type-value env ctx acc1-type)))
           (bad-rec-pi
             (kt-pi (list (kt-binder "y" nat)
                          (kt-binder "p"
                                     (castam::make-equal-type-application
                                      nat (kt-var 0) (kt-var 1))
                                     :multiplicity :erased))
                    bool-t))
           (bad-step (kt-lam (list (kt-binder "x" nat)
                                   (kt-binder "rec" bad-rec-pi))
                             (kt-literal :integer 0)))
           (bad-wf (castam::make-core-wf-rec
                    :evidence (kt-var 0)
                    :step bad-step
                    :indices (list (kt-var 1)))))
      (is (eq :invalid-wf-rec-step
              (kt-error-code
               (lambda () (castam::infer-core-term env ctx bad-wf))))))
    ;; 2. Rejects non-erased proof binder with non-erased relation type (Int)
    (let* ((int-rel (kt-lam (list (kt-binder "y" nat) (kt-binder "x" nat)) int))
           (acc-int (castam::make-core-acc
                     :types (list nat) :relation int-rel :indices (list (kt-var 0))))
           (ctx (castam::kernel-context-extend
                 ctx0 "n" (kt-type-value env ctx0 nat)))
           (ctx (castam::kernel-context-extend
                 ctx "ev" (kt-type-value env ctx acc-int)))
           (non-erased-rec-pi
             (kt-pi (list (kt-binder "y" nat)
                          (kt-binder "p" int :multiplicity :default))
                    int))
           (bad-step (kt-lam (list (kt-binder "x" nat)
                                   (kt-binder "rec" non-erased-rec-pi))
                             (kt-literal :integer 0)))
           (bad-wf (castam::make-core-wf-rec
                    :evidence (kt-var 0)
                    :step bad-step
                    :indices (list (kt-var 1)))))
      (is (eq :invalid-wf-rec-step
              (kt-error-code
               (lambda () (castam::infer-core-term env ctx bad-wf))))))
    ;; 3. Accepts well-typed 2-argument core-acc and core-wf-rec, rejects arity mismatch
    (let* ((ctx (castam::kernel-context-extend
                 ctx0 "m" (kt-type-value env ctx0 nat)))
           (ctx (castam::kernel-context-extend
                 ctx "n" (kt-type-value env ctx nat)))
           (ctx (castam::kernel-context-extend
                 ctx "ev" (kt-type-value env ctx acc2-type)))
           (rec2-pi
             (kt-pi (list (kt-binder "y1" nat)
                          (kt-binder "y2" nat)
                          (kt-binder "p"
                                     (castam::make-equal-type-application
                                      nat (kt-var 1) (kt-var 3))
                                     :multiplicity :erased))
                    int))
           (good-step2 (kt-lam (list (kt-binder "x1" nat)
                                     (kt-binder "x2" nat)
                                     (kt-binder "rec" rec2-pi))
                               (kt-literal :integer 7)))
           (good-wf2 (castam::make-core-wf-rec
                      :evidence (kt-var 0)
                      :step good-step2
                      :indices (list (kt-var 2) (kt-var 1))))
           (bad-arity-wf2 (castam::make-core-wf-rec
                           :evidence (kt-var 0)
                           :step good-step2
                           :indices (list (kt-var 2)))))
      (is (eq t (castam::convert-type
                 (castam::infer-core-term env ctx good-wf2)
                 (kt-type-value env ctx int))))
      (is (eq :wf-rec-arity-mismatch
              (kt-error-code
               (lambda () (castam::infer-core-term env ctx bad-arity-wf2))))))))

(test kernel-mutual-definitions-positivity-and-cycle-guards
  (let* ((env (castam::standard-core-environment))
         (type0 (castam::make-core-universe :level (kt-global "std:Z")))
         (int (kt-global "std:Int"))
         (list-global (kt-global "std:List"))
         (maybe-global (kt-global "std:Maybe"))
         ;; Helper to register std:List and std:Maybe into env if needed
         (prelude-env
           (castam::elaboration-state-snapshot-global-env
            (castam::prelude-snapshot-state
             (castam::prelude-snapshot-for-source castam::*prelude-source*)))))
    ;; 1. Valid mutual group: Binder (record alias) + CoreTerm (:inductive) through List, Maybe, affine
    (let* ((binder-def
             (castam::make-core-definition
              :id "m:Binder" :kind :alias
              :signature type0
              :body (castam::make-core-record-type
                     :fields (list (castam::make-core-field
                                    :name "ty"
                                    :type (kt-global "m:CoreTerm"))
                                   (castam::make-core-field
                                    :name "opt"
                                    :type (kt-app maybe-global
                                                  (list (kt-global "m:CoreTerm"))))
                                   (castam::make-core-field
                                    :name "aff"
                                    :type (castam::make-core-multiplicity
                                           :kind :affine
                                           :type (kt-global "m:CoreTerm")))))
              :total-p t :pure-p t :mutual-group-id "g1"))
           (core-def
             (castam::make-core-definition
              :id "m:CoreTerm" :kind :inductive
              :signature type0
              :body (castam::make-core-choice
                     :nominal-id "m:CoreTerm"
                     :constructors
                     (list (castam::make-core-constructor-spec
                            :name "Leaf" :payload-types (list int))
                           (castam::make-core-constructor-spec
                            :name "Pi"
                            :payload-types
                            (list (kt-app list-global
                                          (list (kt-global "m:Binder")))))))
              :total-p t :pure-p t :mutual-group-id "g1")))
      (is (= 2 (length (castam::check-core-mutual-definitions
                        prelude-env (list binder-def core-def)))))
      (let ((checked (castam::check-core-program
                      prelude-env (list binder-def core-def))))
        (is (= 2 (length (castam::checked-program-definitions checked))))))
    ;; 2. Parameterized container MyList + Expr in the same mutual group (type SCC decomposition)
    (let* ((mylist-sig (kt-pi (list (kt-binder "A" type0)) type0))
           (mylist-def
             (castam::make-core-definition
              :id "m:MyList" :kind :inductive
              :signature mylist-sig
              :body (kt-lam
                     (list (kt-binder "A" type0))
                     (castam::make-core-choice
                      :nominal-id "m:MyList"
                      :constructors
                      (list (castam::make-core-constructor-spec :name "MyNil" :payload-types nil)
                            (castam::make-core-constructor-spec
                             :name "MyCons"
                             :payload-types (list (kt-var 0)
                                                  (kt-app (kt-global "m:MyList")
                                                          (list (kt-var 0))))))))
              :total-p t :pure-p t :mutual-group-id "g2"))
           (expr-def
             (castam::make-core-definition
              :id "m:Expr" :kind :inductive
              :signature type0
              :body (castam::make-core-choice
                     :nominal-id "m:Expr"
                     :constructors
                     (list (castam::make-core-constructor-spec
                            :name "Block"
                            :payload-types (list (kt-app (kt-global "m:MyList")
                                                         (list (kt-global "m:Expr")))))))
              :total-p t :pure-p t :mutual-group-id "g2")))
      (is (= 2 (length (castam::check-core-mutual-definitions
                        env (list expr-def mylist-def))))))
    ;; 3. Cross-arity mutual SCC: Expr <-> Box(Int)
    (let* ((box-sig (kt-pi (list (kt-binder "A" type0)) type0))
           (box-def
             (castam::make-core-definition
              :id "m:Box" :kind :inductive
              :signature box-sig
              :body (kt-lam
                     (list (kt-binder "A" type0))
                     (castam::make-core-choice
                      :nominal-id "m:Box"
                      :constructors
                      (list (castam::make-core-constructor-spec
                             :name "Wrap"
                             :payload-types (list (kt-var 0) (kt-global "m:Expr"))))))
              :total-p t :pure-p t :mutual-group-id "g3"))
           (expr-def
             (castam::make-core-definition
              :id "m:Expr" :kind :inductive
              :signature type0
              :body (castam::make-core-choice
                     :nominal-id "m:Expr"
                     :constructors
                     (list (castam::make-core-constructor-spec
                            :name "Mk"
                            :payload-types (list (kt-app (kt-global "m:Box")
                                                         (list int))))))
              :total-p t :pure-p t :mutual-group-id "g3")))
      (is (= 2 (length (castam::check-core-mutual-definitions
                        env (list expr-def box-def))))))
    ;; 4. Negative occurrence through record alias Binder = { f: CoreTerm -> Int }
    (let* ((bad-binder
             (castam::make-core-definition
              :id "m:BadBinder" :kind :alias
              :signature type0
              :body (castam::make-core-record-type
                     :fields (list (castam::make-core-field
                                    :name "f"
                                    :type (kt-pi (list (kt-binder "x" (kt-global "m:BadTerm")))
                                                 int))))
              :total-p t :pure-p t :mutual-group-id "g4"))
           (bad-term
             (castam::make-core-definition
              :id "m:BadTerm" :kind :inductive
              :signature type0
              :body (castam::make-core-choice
                     :nominal-id "m:BadTerm"
                     :constructors
                     (list (castam::make-core-constructor-spec
                            :name "Pi"
                            :payload-types (list (kt-global "m:BadBinder")))))
              :total-p t :pure-p t :mutual-group-id "g4")))
      (is (eq :non-positive-recursive-type
              (kt-error-code
               (lambda ()
                 (castam::check-core-mutual-definitions
                  env (list bad-binder bad-term)))))))
    ;; 5a. Pure record alias cycle rejected
    (let* ((a-def (castam::make-core-definition
                   :id "m:RecA" :kind :alias :signature type0
                   :body (castam::make-core-record-type
                          :fields (list (castam::make-core-field
                                         :name "b" :type (kt-global "m:RecB"))))
                   :total-p t :pure-p t :mutual-group-id "g5a"))
           (b-def (castam::make-core-definition
                   :id "m:RecB" :kind :alias :signature type0
                   :body (castam::make-core-record-type
                          :fields (list (castam::make-core-field
                                         :name "a" :type (kt-global "m:RecA"))))
                   :total-p t :pure-p t :mutual-group-id "g5a")))
      (is (eq :non-positive-recursive-type
              (kt-error-code
               (lambda ()
                 (castam::check-core-mutual-definitions env (list a-def b-def)))))))
    ;; 5b. Pure structural (=) choice cycle rejected
    (let* ((a-def (castam::make-core-definition
                   :id "m:ChA" :kind :alias :signature type0
                   :body (castam::make-core-choice
                          :nominal-id nil
                          :constructors
                          (list (castam::make-core-constructor-spec
                                 :name "MkA" :payload-types (list (kt-global "m:ChB")))))
                   :total-p t :pure-p t :mutual-group-id "g5b"))
           (b-def (castam::make-core-definition
                   :id "m:ChB" :kind :alias :signature type0
                   :body (castam::make-core-choice
                          :nominal-id nil
                          :constructors
                          (list (castam::make-core-constructor-spec
                                 :name "MkB" :payload-types (list (kt-global "m:ChA")))))
                   :total-p t :pure-p t :mutual-group-id "g5b")))
      (is (eq :non-positive-recursive-type
              (kt-error-code
               (lambda ()
                 (castam::check-core-mutual-definitions env (list a-def b-def)))))))
    ;; 5c. Non-choice newtype cycle rejected
    (let* ((a-def (castam::make-core-definition
                   :id "m:NtA" :kind :nominal :signature type0
                   :body (castam::make-core-newtype
                          :nominal-id "m:NtA"
                          :underlying (castam::make-core-record-type
                                       :fields (list (castam::make-core-field
                                                      :name "b" :type (kt-global "m:NtB")))))
                   :total-p t :pure-p t :mutual-group-id "g5c"))
           (b-def (castam::make-core-definition
                   :id "m:NtB" :kind :nominal :signature type0
                   :body (castam::make-core-newtype
                          :nominal-id "m:NtB"
                          :underlying (castam::make-core-record-type
                                       :fields (list (castam::make-core-field
                                                      :name "a" :type (kt-global "m:NtA")))))
                   :total-p t :pure-p t :mutual-group-id "g5c")))
      (is (eq :non-positive-recursive-type
              (kt-error-code
               (lambda ()
                 (castam::check-core-mutual-definitions env (list a-def b-def)))))))
    ;; 6. Expression core-rec-group positivity through List + negative record check
    (let* ((good-group
             (castam::make-core-rec-group
              :entries
              (list
               (castam::make-core-rec-entry
                :name "Binder" :type type0
                :body (castam::make-core-record-type
                       :fields (list (castam::make-core-field
                                      :name "ty" :type (kt-var 0)))))
               (castam::make-core-rec-entry
                :name "CoreTerm" :type type0
                :body (castam::make-core-choice
                       :constructors
                       (list (castam::make-core-constructor-spec
                              :name "Pi"
                              :payload-types
                              (list (kt-app list-global (list (kt-var 1)))))))))))
           (bad-group
             (castam::make-core-rec-group
              :entries
              (list
               (castam::make-core-rec-entry
                :name "Binder" :type type0
                :body (castam::make-core-record-type
                       :fields (list (castam::make-core-field
                                      :name "f"
                                      :type (kt-pi (list (kt-binder "x" (kt-var 0)))
                                                   int)))))
               (castam::make-core-rec-entry
                :name "CoreTerm" :type type0
                :body (castam::make-core-choice
                       :constructors
                       (list (castam::make-core-constructor-spec
                              :name "Pi"
                              :payload-types (list (kt-var 1))))))))))
      (is (castam::sem-record-type-p
           (castam::infer-core-term prelude-env (castam::empty-kernel-context) good-group)))
      (is (eq :non-positive-recursive-type
              (kt-error-code
               (lambda ()
                 (castam::infer-core-term prelude-env
                                          (castam::empty-kernel-context)
                                          bad-group))))))))

(test kernel-mutual-soundness-and-conversion-fixes
  (let* ((env (castam::standard-core-environment))
         (type0 (castam::make-core-universe :level (kt-global "std:Z"))))
    ;; #3: Impure definition in mutual group cannot be referenced in sibling type signature
    (let* ((impure-def
             (castam::make-core-definition
              :id "m:imp"
              :kind :alias
              :signature type0
              :body (kt-global "std:Int")
              :total-p t
              :pure-p nil))
           (sib-def
             (castam::make-core-definition
              :id "m:sib"
              :kind :alias
              :signature (kt-global "m:imp")
              :body (kt-global "std:Int")
              :total-p t
              :pure-p t)))
      (is (eq :impure-in-type
              (kt-error-code
               (lambda ()
                 (castam::check-core-mutual-definitions env (list impure-def sib-def)))))))
    ;; #4: Active structural choice cycle guard rejects differing env lengths
    (let* ((choice-term
             (castam::make-core-choice
              :nominal-id nil
              :constructors (list (castam::make-core-constructor-spec
                                   :name "Mk"
                                   :payload-types nil
                                   :payload-multiplicities nil))))
           (c1 (castam::make-sem-choice-type
                :term choice-term
                :env (list (castam::make-sem-neutral-global "std:Int"))
                :global-env env
                :nominal-id nil))
           (c2 (castam::make-sem-choice-type
                :term choice-term
                :env nil
                :global-env env
                :nominal-id nil))
           (ctx (castam::make-compare-context)))
      (setf (castam::compare-context-active-nominal-choices ctx)
            (list (list :structural choice-term choice-term)))
      (multiple-value-bind (ok reason)
          (castam::%convert-type c1 c2 ctx)
        (is (null ok))
        (is (eq :source-argument-mismatch reason))))))

(test kernel-core-term-traversal-and-global-checks
  (let* ((env (castam::standard-core-environment))
         (int (kt-global "std:Int"))
         (type0 (kt-universe (kt-global "std:Z"))))
    ;; Bug #4a: core-term-contains-global-p checks core-case-motive
    (let* ((motive (kt-lam (list (kt-binder "b" (kt-global "std:Bool")))
                           (kt-global "m:impure")))
           (case-term (castam::make-core-case
                       :scrutinee (kt-global "std:True")
                       :scrutinee-type (kt-global "std:Bool")
                       :result-type type0
                       :motive motive
                       :alternatives nil)))
      (is-true (castam::core-term-contains-global-p case-term "m:impure"))
      ;; Bug #5: kernel-check-type-term-globals rejects impure global inside motive
      (let* ((impure-def (castam::make-core-definition
                          :id "m:impure" :kind :alias
                          :signature type0 :body int
                          :total-p t :pure-p nil))
             (env2 (castam::register-core-definition env impure-def)))
        (is (eq :impure-in-type
                (kt-error-code
                 (lambda ()
                   (castam::kernel-check-type-term-globals case-term env2)))))))
    ;; Bug #4b: core-parameter-positive-p handles core-multiplicity positively
    (let ((affine-param (castam::make-core-multiplicity
                         :kind :affine
                         :type (kt-var 0))))
      (is-true (castam::core-parameter-positive-p
                affine-param 0 1 "m:Wrap" env nil)))
    ;; Bug #4c: core-rec-group shifts all entry bodies by (length entries)
    (let* ((rec-group
             (castam::make-core-rec-group
              :entries
              (list (castam::make-core-rec-entry
                     :name "a" :type int :body (kt-var 2))
                    (castam::make-core-rec-entry
                     :name "b" :type int :body (kt-literal :integer 0))))))
      ;; At depth=1, param-index=0 lives at index 0 outside rec-group,
      ;; so inside a 2-entry rec-group body it is at de Bruijn index 2.
      (is-true (castam::core-term-contains-parameter-index-p rec-group 0 1))
      (is-true (castam::core-term-target-var-occurs-p rec-group '(0) 0)))
    ;; Bug #4d: core-let checks binder-type in occurrence checks
    (let* ((let-term (castam::make-core-let
                      :binder (kt-binder "x" (kt-var 0))
                      :value (kt-literal :integer 1)
                      :body (kt-literal :integer 2))))
      (is-true (castam::core-term-contains-parameter-index-p let-term 0 1))
      (is-true (castam::core-term-target-var-occurs-p let-term '(0) 0)))))

(test kernel-refl-rejects-higher-universe-domain
  (let* ((env (castam::standard-core-environment))
         (ctx (kt-ctx))
         (type0 (kt-universe (kt-global "std:Z")))
         (int (kt-global "std:Int"))
         (bad-refl (castam::make-core-refl :type type0 :value int))
         (good-refl (castam::make-core-refl :type int :value (kt-literal :integer 7))))
    (is (castam::sem-equal-type-p
         (castam::infer-core-term env ctx good-refl)))
    (is (eq :type-mismatch
            (kt-error-code
             (lambda ()
               (castam::infer-core-term env ctx bad-refl)))))))

(test kernel-dependent-universe-does-not-escape-binder-scope
  (let* ((env (castam::standard-core-environment))
         (nat (kt-global "std:Nat"))
         (type0 (kt-universe (kt-global "std:Z")))
         (type1 (kt-universe (kt-app (kt-global "std:S") (list (kt-global "std:Z")))))
         ;; T = (i: Nat, A: TypeUniverse(i)) -> A
         (uid-type
           (kt-pi (list (kt-binder "i" nat :multiplicity :erased)
                        (kt-binder "A" (kt-universe (kt-var 0)) :multiplicity :erased))
                  (kt-pi (list (kt-binder "x" (kt-var 0)))
                         (kt-var 1))))
         ;; R = { i: Nat, A: TypeUniverse(i) }
         (urec-type
           (kt-record-type
            (list (kt-field "i" nat :multiplicity :erased)
                  (kt-field "A" (kt-universe (kt-var 0)) :multiplicity :erased))))
         ;; C = choice { Pack(i: Nat, proof p: TypeUniverse(i)) }
         (uchoice-type
           (castam::make-core-choice
            :constructors
            (list (castam::make-core-constructor-spec
                   :name "Pack"
                   :payload-names (list "i")
                   :payload-types (list nat)
                   :payload-multiplicities (list :erased)
                   :proof-binders
                   (list (kt-binder "p" (kt-universe (kt-var 0))
                                    :multiplicity :erased
                                    :visibility :implicit))))))
         (outer-ctx (castam::kernel-context-extend
                     (kt-ctx) "y" (kt-type-value env (kt-ctx) nat)))
         ;; TypeUniverse(S(y)) in outer-ctx (y is var 0)
         (type-sy (kt-type-value env outer-ctx
                                 (kt-universe
                                  (kt-app (kt-global "std:S") (list (kt-var 0))))))
         (inferred-pi-at-zero (castam::infer-core-term env (kt-ctx) uid-type))
         (inferred-pi (castam::infer-core-term env outer-ctx uid-type))
         (inferred-rec (castam::infer-core-term env outer-ctx urec-type))
         (inferred-choice (castam::infer-core-term env outer-ctx uchoice-type)))
    (is (castam::sem-universe-p inferred-pi-at-zero))
    (is (castam::sem-universe-p inferred-pi))
    (is (castam::sem-universe-p inferred-rec))
    (is (castam::sem-universe-p inferred-choice))
    ;; Neither Pi, Record, nor Choice may escape its local Nat binder into a
    ;; finite universe or accidentally match an unrelated outer Nat variable y
    ;; (even when local i and outer y share de Bruijn level 0).
    (is (eq :no (castam::type-compatible inferred-pi-at-zero type-sy)))
    (is (eq :no (castam::type-compatible
                 inferred-pi (kt-type-value env (kt-ctx) type0))))
    (is (eq :no (castam::type-compatible
                 inferred-pi (kt-type-value env (kt-ctx) type1))))
    (is (eq :no (castam::type-compatible inferred-pi type-sy)))
    (is (eq :no (castam::type-compatible inferred-rec type-sy)))
    (is (eq :no (castam::type-compatible inferred-choice type-sy)))))
