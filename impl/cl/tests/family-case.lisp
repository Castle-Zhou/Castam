(in-package #:castam-tests)

(defun fc-global (id)
  (castam::make-core-global :id id))

(test family-case-schema-extraction-on-vect
  (let* ((ge (castam::prelude-oracle-environment))
         (n-neutral (castam::make-sem-neutral-var 0))
         (vect-core (castam::make-core-app-group
                     :function (fc-global "std:Vect")
                     :arguments (list (castam::make-core-var :index 0)
                                      (fc-global "std:Int"))))
         (vtype (castam::eval-core vect-core (list n-neutral) ge))
         (info (castam::family-case-schemas ge vtype)))
    (is (not (null info)))
    (is (= 2 (length (castam::core-family-info-schemas info))))
    (is (= 2 (length (castam::family-case-all-candidates info))))
    (let* ((nil-plan (castam::family-case-branch-plan info "Nil" nil 10))
           (cons-plan (castam::family-case-branch-plan info "Cons" nil 10))
           (s-n (castam::make-sem-constructor
                 :owner (castam::eval-core (fc-global "std:Nat") nil ge)
                 :owner-term nil :name "S" :unique-id "std:Nat:ctor:S"
                 :arguments (list n-neutral) :term nil :span nil)))
      (is (not (null nil-plan)))
      (is (not (null cons-plan)))
      (is (= 0 (length (castam::core-family-branch-plan-index-binder-types nil-plan))))
      (is (= 1 (length (castam::core-family-branch-plan-index-binder-types cons-plan))))
      (multiple-value-bind (st ctx-subs all-subs idx-vals)
          (castam::family-case-unify-branch cons-plan (list n-neutral) 10)
        (declare (ignore all-subs idx-vals))
        (is (eq :ok st))
        (is (= 1 (length ctx-subs)))
        (is (= 0 (caar ctx-subs))))
      (multiple-value-bind (st ctx-subs all-subs idx-vals)
          (castam::family-case-unify-branch nil-plan (list s-n) 10)
        (declare (ignore ctx-subs all-subs))
        (is (eq :impossible st))
        (is (null idx-vals)))
      (let* ((s-z (castam::make-sem-constructor
                   :owner (castam::eval-core (fc-global "std:Nat") nil ge)
                   :owner-term nil :name "S" :unique-id "std:Nat:ctor:S"
                   :arguments (list (castam::make-sem-constructor
                                     :owner (castam::eval-core (fc-global "std:Nat") nil ge)
                                     :owner-term nil :name "Z" :unique-id "std:Nat:ctor:Z"
                                     :arguments nil :term nil :span nil))
                   :term nil :span nil)))
        (multiple-value-bind (st ctx-subs all-subs idx-vals)
            (castam::family-case-unify-branch cons-plan (list s-z) 10)
          (declare (ignore ctx-subs all-subs))
          (is (eq :ok st))
          (is (= 1 (length idx-vals)))
          (is (castam::sem-constructor-p (first idx-vals)))
          (is (string= "Z" (castam::sem-constructor-name (first idx-vals)))))))))

(defun fc-nat-constructor (name uid &optional args)
  (castam::make-core-constructor
   :owner (fc-global "std:Nat")
   :name name :unique-id uid :arguments (or args nil)))

(test kernel-checks-family-case-core
  (let* ((ge (castam::prelude-oracle-environment))
         (ctx1 (castam::kernel-context-extend
                (castam::empty-kernel-context) "n"
                (castam::kernel-evaluate-type ge (castam::empty-kernel-context)
                                              (fc-global "std:Nat"))))
         (nat-ty (castam::kernel-evaluate-type ge ctx1 (fc-global "std:Nat")))
         (uni-ty (castam::kernel-evaluate-type
                  ge ctx1
                  (castam::make-core-universe
                   :level (fc-global "std:Z"))))
         (ctx2 (castam::kernel-context-extend ctx1 "A" uni-ty))
         (vect-ty-core (castam::make-core-app-group
                        :function (fc-global "std:Vect")
                        :arguments (list (castam::make-core-var :index 1)
                                         (castam::make-core-var :index 0))))
         (vect-ty (castam::kernel-evaluate-type ge ctx2 vect-ty-core))
         (ctx3 (castam::kernel-context-extend ctx2 "xs" vect-ty))
         (info (castam::family-case-schemas ge vect-ty))
         (cons-plan (castam::family-case-branch-plan info "Cons" nil 3))
         (k-binder (kt-binder "$k" (fc-global "std:Nat") :relevance :erased))
         (payload-types (castam::family-case-plan-payload-types
                         cons-plan
                         (nth-value 2 (castam::family-case-unify-branch cons-plan (list (castam::make-sem-neutral-var 0)) 3))))
         (x-binder (kt-binder "$x" (castam::readback-value (first payload-types) 4)))
         (rest-binder (kt-binder "$rest" (castam::readback-value (second payload-types) 5)))
         (z-core (fc-nat-constructor "Z" "std:Nat:ctor:Z"))
         (sz-core (fc-nat-constructor "S" "std:Nat:ctor:S" (list z-core)))
         (nil-alt (castam::make-core-case-alternative
                   :constructor-name "Nil" :constructor-unique-id nil
                   :binders nil :index-binders nil :body z-core))
         (cons-alt (castam::make-core-case-alternative
                    :constructor-name "Cons" :constructor-unique-id nil
                    :binders (list x-binder rest-binder)
                    :index-binders (list k-binder)
                    :body sz-core))
         (make-case (lambda (alts)
                      (castam::make-core-case
                       :scrutinee (kt-var 0)
                       :scrutinee-type (castam::readback-value vect-ty 3)
                       :result-type (fc-global "std:Nat")
                       :motive (kt-lam (list (kt-binder "v" (castam::readback-value vect-ty 3))) (fc-global "std:Nat"))
                       :alternatives alts))))
    (is (not (null info)))
    (multiple-value-bind (ok reason)
        (castam::convert-type
         (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt cons-alt)))
         nat-ty)
      (declare (ignore reason))
      (is (eq t ok)))
    ;; 正常分支替换成错误类型体必须被内核拒绝
    (let ((bad-cons (castam::make-core-case-alternative
                     :constructor-name "Cons" :constructor-unique-id nil
                     :binders (list x-binder rest-binder)
                     :index-binders (list k-binder)
                     :body (kt-literal :integer 7))))
      (is (not (null (kt-error-code
                      (lambda ()
                        (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt bad-cons))))))))
    ;; 未知构造子必须被内核拒绝
    (let ((bad-alt (castam::make-core-case-alternative
                    :constructor-name "Bogus" :constructor-unique-id nil
                    :binders nil :index-binders nil :body z-core)))
      (is (eq :unknown-constructor
              (kt-error-code
               (lambda ()
                 (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt bad-alt))))))))
    ;; index-binder 个数不符必须被内核拒绝
    (let ((bad-alt (castam::make-core-case-alternative
                    :constructor-name "Cons" :constructor-unique-id nil
                    :binders (list x-binder rest-binder)
                    :index-binders nil
                    :body sz-core)))
      (is (not (null (kt-error-code
                      (lambda ()
                        (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt bad-alt))))))))))))
