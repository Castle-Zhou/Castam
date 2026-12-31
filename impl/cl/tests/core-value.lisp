(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun cv-span (&optional (line 1))
  (castam::make-span :start-line line
                     :start-column 1
                     :end-line line
                     :end-column 2))

(defun cv-global-term (id)
  (castam::make-core-global :id id))

(defun cv-app-term (function arguments)
  (castam::make-core-app-group
   :function function
   :arguments arguments))

(defun cv-level-z ()
  (cv-global-term "std:Z"))

(defun cv-level-s (argument)
  (cv-app-term (cv-global-term "std:S") (list argument)))

(defun cv-level-max (left right)
  (cv-app-term (cv-global-term "std:levelMax") (list left right)))

(defun cv-definition (id kind body &key (pure-p t) (total-p t))
  (castam::make-core-definition
   :id id
   :kind kind
   :signature nil
   :body body
   :total-p total-p
   :pure-p pure-p))

(defun cv-global-env (&rest definitions)
  (reduce #'castam::register-core-definition
          definitions
          :initial-value (castam::empty-core-environment)))

(defun cv-neutral-level (level)
  (castam::make-sem-level-neutral
   (castam::make-sem-neutral-var level)))

(defun cv-var (index)
  (castam::make-core-var :index index))

(defun cv-binder (name type &key
                              (multiplicity :default)
                              (visibility :explicit)
                              span)
  (castam::make-core-binder
   :name name
   :type type
   :multiplicity multiplicity
   :visibility visibility
   :span span))

(defun cv-lam (binders body &key span)
  (castam::make-core-lam-group :binders binders :body body :span span))

(defun cv-pi (binders result &key total-p span)
  (castam::make-core-pi-group
   :binders binders
   :result result
   :total-p total-p
   :span span))

(defun cv-field (name type &key span)
  (castam::make-core-field :name name :type type :span span))

(defun cv-record-type (fields &key span)
  (castam::make-core-record-type :fields fields :span span))

(defun cv-entry (name value &key span)
  (castam::make-core-record-entry :name name :value value :span span))

(defun cv-record-value (entries &key span)
  (castam::make-core-record-value :entries entries :span span))

(defun cv-projection (object key &key span)
  (castam::make-core-projection :object object :key key :span span))

(defun cv-let (binder value body &key span)
  (castam::make-core-let
   :binder binder :value value :body body :span span))

(defun cv-universe (level &key span)
  (castam::make-core-universe :level level :span span))

(defun cv-error-kind (thunk)
  (handler-case
      (progn
        (funcall thunk)
        nil)
    (castam::core-eval-error (condition)
      (castam::core-eval-error-kind condition))))

(test core-value-neutral-var-head-and-spine
  (let ((neutral (castam::make-sem-neutral-var 2)))
    (is (castam::sem-neutral-p neutral))
    (is (eq :var (castam::sem-neutral-head-kind
                  (castam::sem-neutral-head neutral))))
    (is (= 2 (castam::sem-neutral-head-value
              (castam::sem-neutral-head neutral))))
    (is (null (castam::sem-neutral-spine neutral))))
  (let ((neutral (castam::make-sem-neutral-global "std:f")))
    (is (eq :global (castam::sem-neutral-head-kind
                     (castam::sem-neutral-head neutral))))
    (is (string= "std:f" (castam::sem-neutral-head-value
                          (castam::sem-neutral-head neutral))))
    (is (null (castam::sem-neutral-spine neutral)))))

(test core-value-env-extend-uses-nearest-binder-first-order
  (let* ((a (castam::make-sem-neutral-global "std:a"))
         (b (castam::make-sem-neutral-global "std:b"))
         (outer (castam::make-sem-neutral-global "std:outer"))
         (extended (castam::semantic-env-extend (list outer) (list a b))))
    (is (= 3 (length extended)))
    (is (eq b (castam::semantic-env-lookup extended 0)))
    (is (eq a (castam::semantic-env-lookup extended 1)))
    (is (eq outer (castam::semantic-env-lookup extended 2)))))

(test core-value-env-lookup-rejects-out-of-range
  (let* ((a (castam::make-sem-neutral-global "std:a"))
         (env (list a)))
    (is (eq a (castam::semantic-env-lookup env 0)))
    (signals castam::core-eval-error
      (castam::semantic-env-lookup env 1))
    (signals castam::core-eval-error
      (castam::semantic-env-lookup env -1))
    (signals castam::core-eval-error
      (castam::semantic-env-lookup nil 0))))

(test core-value-env-for-neutrals-preserves-order
  (let* ((env (castam::semantic-env-for-neutrals '(2 5)))
         (first-neutral (castam::semantic-env-lookup env 0))
         (second-neutral (castam::semantic-env-lookup env 1)))
    (is (= 2 (castam::sem-neutral-head-value
              (castam::sem-neutral-head first-neutral))))
    (is (= 5 (castam::sem-neutral-head-value
              (castam::sem-neutral-head second-neutral))))))

(test core-value-preserves-core-term-and-span
  (let* ((span (cv-span 4))
         (universe-term (castam::make-core-universe
                         :level (core-test-global "std:Z")
                         :span span))
         (pi-term (castam::make-core-pi-group
                   :binders (list (core-test-binder))
                   :result (core-test-global "std:Nat")
                   :span span))
         (record-term (castam::make-core-record-value
                       :entries (list (castam::make-core-record-entry
                                       :name "n"
                                       :value (core-test-global "std:Z")
                                       :span span))
                       :span span))
         (env (list (castam::make-sem-neutral-var 0)))
         (universe (castam::make-sem-universe
                    :level :zero
                    :term universe-term
                    :span span))
         (pi-value (castam::make-sem-pi-group
                    :term pi-term
                    :env env
                    :span span))
         (record (castam::make-sem-record-value
                  :entries (list (castam::make-sem-record-entry
                                  :name "n"
                                  :value (castam::make-sem-neutral-var 0)
                                  :span span))
                  :term record-term
                  :span span)))
    (is (eq universe-term (castam::sem-universe-term universe)))
    (is (eq span (castam::sem-universe-span universe)))
    (is (eq pi-term (castam::sem-pi-group-term pi-value)))
    (is (eq env (castam::sem-pi-group-env pi-value)))
    (is (eq span (castam::sem-pi-group-span pi-value)))
    (is (eq record-term (castam::sem-record-value-term record)))
    (is (eq span (castam::sem-record-value-span record)))
    (is (= 1 (length (castam::sem-record-value-entries record))))
    (is (string= "n" (castam::sem-record-entry-name
                      (first (castam::sem-record-value-entries record)))))
    (is (eq span (castam::sem-record-entry-span
                  (first (castam::sem-record-value-entries record)))))))

(test core-level-eval-primitives-and-roundtrip
  (let ((zero (castam::eval-level (cv-level-z) nil nil))
        (succ (castam::eval-level (cv-level-s (cv-level-z)) nil nil))
        (maximum (castam::eval-level
                  (cv-level-max (cv-level-s (cv-level-z)) (cv-level-z))
                  nil nil)))
    (is (castam::sem-level-zero-p zero))
    (is (castam::sem-level-succ-p succ))
    (is (castam::sem-level-zero-p
         (castam::sem-level-succ-argument succ)))
    (is (castam::sem-level-max-p maximum))
    (is (castam::sem-level-succ-p
         (castam::sem-level-max-left maximum)))
    (is (castam::sem-level-zero-p
         (castam::sem-level-max-right maximum)))
    (is (equal '(:global "std:Z")
               (castam::core-term->s-expression
                (castam::level->core zero))))
    (is (equal '(:app-group (:global "std:S") ((:global "std:Z")))
               (castam::core-term->s-expression
                (castam::level->core succ))))
    (is (equal '(:app-group
                 (:global "std:levelMax")
                 ((:app-group (:global "std:S") ((:global "std:Z")))
                  (:global "std:Z")))
               (castam::core-term->s-expression
                (castam::level->core maximum))))))

(test core-level-eval-expands-transparent-alias
  (let* ((definition (cv-definition
                      "user:one"
                      :alias
                      (cv-level-s (cv-level-z))))
         (global-env (cv-global-env definition))
         (level (castam::eval-level
                 (cv-global-term "user:one")
                 nil
                 global-env)))
    (is (castam::sem-level-succ-p level))
    (is (castam::sem-level-zero-p
         (castam::sem-level-succ-argument level)))))

(test core-level-leq-recursive-rules
  (let* ((zero (castam::make-sem-level-zero))
         (one (castam::make-sem-level-succ zero))
         (neutral-a (cv-neutral-level 0))
         (neutral-b (cv-neutral-level 1)))
    (is (eq :yes (castam::level-leq zero neutral-a)))
    (is (eq :yes (castam::level-leq one
                                   (castam::make-sem-level-succ
                                    (castam::make-sem-level-zero)))))
    (is (eq :yes (castam::level-leq
                  neutral-a
                  (castam::make-sem-level-max neutral-a neutral-b))))
    (is (eq :yes (castam::level-leq
                  (castam::make-sem-level-max zero zero)
                  zero)))
    (is (eq :yes (castam::level-leq
                  (castam::make-sem-level-max one zero)
                  one)))
    (is (eq :yes (castam::level-leq
                  neutral-a
                  (castam::make-sem-level-succ neutral-a))))
    (is (eq :yes (castam::level-leq
                  (castam::make-sem-level-max one zero)
                  (castam::make-sem-level-succ one))))
    (is (eq :no (castam::level-leq one zero)))))

(test core-level-leq-max-commutativity-and-succ-distributivity
  (let* ((neutral-a (cv-neutral-level 0))
         (neutral-b (cv-neutral-level 1))
         (neutral-c (cv-neutral-level 2))
         (max-ab (castam::make-sem-level-max neutral-a neutral-b))
         (max-ba (castam::make-sem-level-max neutral-b neutral-a))
         (succ-a (castam::make-sem-level-succ neutral-a))
         (succ-b (castam::make-sem-level-succ neutral-b))
         (succ-max-ab (castam::make-sem-level-succ max-ab))
         (max-sa-sb (castam::make-sem-level-max succ-a succ-b)))
    ;; Commutativity of max
    (is (eq :yes (castam::level-leq max-ab max-ba)))
    (is (eq :yes (castam::level-leq max-ba max-ab)))
    ;; Associativity + commutativity across 3 neutral levels
    (is (eq :yes (castam::level-leq
                  (castam::make-sem-level-max max-ab neutral-c)
                  (castam::make-sem-level-max neutral-c max-ba))))
    ;; Distributivity of succ over max in both directions
    (is (eq :yes (castam::level-leq succ-max-ab max-sa-sb)))
    (is (eq :yes (castam::level-leq max-sa-sb succ-max-ab)))
    ;; Succ monotonicity into max
    (is (eq :yes (castam::level-leq succ-a succ-max-ab)))))

(test core-level-leq-open-unknown
  (let ((neutral-a (cv-neutral-level 0))
        (neutral-b (cv-neutral-level 1))
        (zero (castam::make-sem-level-zero))
        (one (castam::make-sem-level-succ
              (castam::make-sem-level-zero))))
    (is (eq :unknown (castam::level-leq neutral-a neutral-b)))
    (is (eq :unknown (castam::level-leq neutral-a zero)))
    (is (eq :unknown (castam::level-leq
                      (castam::make-sem-level-succ neutral-a)
                      zero)))
    (is (eq :unknown (castam::level-leq
                      (castam::make-sem-level-succ neutral-a)
                      (castam::make-sem-level-succ neutral-b))))
    (is (eq :unknown (castam::level-leq neutral-a one)))
    (is (eq :unknown (castam::level-leq
                      (castam::make-sem-level-max neutral-a zero)
                      zero)))))

(test core-level-equal-p-is-definitional-structure
  (let* ((zero (castam::make-sem-level-zero))
         (one (castam::make-sem-level-succ zero))
         (neutral-a (cv-neutral-level 0))
         (neutral-a-copy (cv-neutral-level 0))
         (neutral-b (cv-neutral-level 1)))
    (is (castam::level-equal-p zero zero))
    (is (castam::level-equal-p one one))
    (is (castam::level-equal-p neutral-a neutral-a-copy))
    (is (not (castam::level-equal-p neutral-a neutral-b)))
    (is (not (castam::level-equal-p
              (castam::make-sem-level-max neutral-a neutral-a)
              neutral-a)))
    (is (not (castam::level-equal-p
              (castam::make-sem-level-max zero one)
              (castam::make-sem-level-max one zero))))
    (is (castam::level-equal-p
         (castam::make-sem-level-max zero one)
         (castam::make-sem-level-max zero one)))
    (is (eq :yes (castam::level-leq
                  (castam::make-sem-level-max neutral-a neutral-a)
                  neutral-a)))
    (is (eq :yes (castam::level-leq
                  neutral-a
                  (castam::make-sem-level-max neutral-a neutral-a))))))

(defun cv-level-of-neutral-application (function-term arguments)
  (castam::make-sem-level-neutral
   (castam::eval-core
    (cv-app-term function-term arguments)
    nil nil)))

(defun cv-neutral-level-application-of-values (argument-values)
  (castam::make-sem-level-neutral
   (castam::make-sem-neutral
    :head (castam::make-sem-neutral-head :kind :global :value "std:F")
    :spine (list (castam::make-sem-neutral-app
                  :arguments argument-values)))))

(test core-level-equal-p-uses-semantic-comparison-for-neutral-arguments
  (let* ((span-a (cv-span 1))
         (span-b (cv-span 2))
         (lambda-x-term
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")
                                    :span span-a))
                   (cv-var 0)
                   :span span-a))
         (lambda-y-term
           (cv-lam (list (cv-binder "y" (cv-global-term "std:Nat")
                                    :span span-b))
                   (cv-var 0)
                   :span span-b))
         (lambda-other-term
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")
                                    :span span-a))
                   (cv-global-term "std:a")
                   :span span-a))
         (v1 (castam::eval-core lambda-x-term nil nil))
         (v2 (castam::eval-core lambda-y-term nil nil))
         (v-other (castam::eval-core lambda-other-term nil nil))
         (n1 (cv-neutral-level-application-of-values (list v1)))
         (n2 (cv-neutral-level-application-of-values (list v2)))
         (n-other (cv-neutral-level-application-of-values (list v-other))))
    (is (castam::level-equal-p n1 n2))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical v1 v2)
          (and ok (eq :equal reason))))
    (is (eq :yes (castam::level-leq n1 n2)))
    (is (not (castam::level-equal-p n1 n-other)))
    (is (not (castam::level-equal-p n-other n1)))
    (is (eq :unknown (castam::level-leq n1 n-other)))
    (is (not (eq :yes (castam::level-leq n1 n-other))))
    (is (not (eq :yes (castam::level-leq n-other n1))))
    (is (not (castam::convert-canonical v1 v-other)))))

(test core-level-equal-p-semantic-arguments-match-conversion
  (let* ((record-term-a
           (cv-record-value
            (list (cv-entry "a" (cv-global-term "std:a"))
                  (cv-entry "b" (cv-global-term "std:b")))))
         (record-term-b
           (cv-record-value
            (list (cv-entry "a" (cv-global-term "std:a") :span (cv-span 5))
                  (cv-entry "b" (cv-global-term "std:b") :span (cv-span 6)))))
         (record-term-other
           (cv-record-value
            (list (cv-entry "a" (cv-global-term "std:a"))
                  (cv-entry "b" (cv-global-term "std:c")))))
         (projection-record-term
           (cv-record-value
            (list (cv-entry
                   "a"
                   (cv-projection (cv-global-term "user:r") "a"))
                  (cv-entry
                   "b"
                   (cv-projection (cv-global-term "user:r") "b")))))
         (pi-term-a
           (cv-pi (list (cv-binder "x" (cv-global-term "std:Nat")))
                  (cv-global-term "std:Nat")
                  :span (cv-span 7)))
         (pi-term-b
           (cv-pi (list (cv-binder "y" (cv-global-term "std:Nat")))
                  (cv-global-term "std:Nat")
                  :span (cv-span 8)))
         (record-type-term-a
           (cv-record-type
            (list (cv-field "a" (cv-global-term "std:Nat")))
            :span (cv-span 9)))
         (record-type-term-b
           (cv-record-type
            (list (cv-field "a" (cv-global-term "std:Nat"))
                  (cv-field "b" (cv-global-term "std:Nat")))))
         (record-a (castam::eval-core record-term-a nil nil))
         (record-b (castam::eval-core record-term-b nil nil))
         (record-other (castam::eval-core record-term-other nil nil))
         (projection-record (castam::eval-core
                             projection-record-term nil nil))
         (neutral-r (castam::make-sem-neutral-global "user:r"))
         (pi-a (castam::eval-core pi-term-a nil nil))
         (pi-b (castam::eval-core pi-term-b nil nil))
         (record-type-a (castam::eval-core record-type-term-a nil nil))
         (record-type-b (castam::eval-core record-type-term-b nil nil)))
    (labels ((level-equal-for (left right)
               (castam::level-equal-p
                (cv-neutral-level-application-of-values (list left))
                (cv-neutral-level-application-of-values (list right))))
             (conversion-equal-for (left right)
               (multiple-value-bind (ok reason)
                   (castam::convert-canonical left right)
                 (declare (ignore reason))
                 ok)))
      (dolist (pair (list (list record-a record-b)
                          (list neutral-r projection-record)
                          (list pi-a pi-b)
                          (list record-type-a record-type-b)))
        (is (eq (conversion-equal-for (first pair) (second pair))
                (level-equal-for (first pair) (second pair)))))
      (is (level-equal-for record-a record-b))
      (is (level-equal-for neutral-r projection-record))
      (is (level-equal-for pi-a pi-b))
      (is (level-equal-for record-type-a
                           (castam::eval-core
                            (cv-record-type
                             (list (cv-field "a"
                                             (cv-global-term "std:Nat")))
                             :span (cv-span 10))
                            nil nil)))
      (is (not (level-equal-for record-a record-other)))
      (is (not (level-equal-for pi-a record-type-a))))))

(test core-level-equal-p-terminates-through-nested-universe-levels
  (let* ((lambda-x-term
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                   (cv-var 0)))
         (lambda-y-term
           (cv-lam (list (cv-binder "y" (cv-global-term "std:Nat")))
                   (cv-var 0)))
         (lambda-z-term
           (cv-lam (list (cv-binder "z" (cv-global-term "std:Nat")))
                   (cv-global-term "std:a")))
         (v1 (castam::eval-core lambda-x-term nil nil))
         (v2 (castam::eval-core lambda-y-term nil nil))
         (v3 (castam::eval-core lambda-z-term nil nil))
         (level1 (cv-neutral-level-application-of-values (list v1)))
         (level2 (cv-neutral-level-application-of-values (list v2)))
         (level3 (cv-neutral-level-application-of-values (list v3)))
         (universe1 (castam::make-sem-universe :level level1))
         (universe2 (castam::make-sem-universe :level level2))
         (universe3 (castam::make-sem-universe :level level3))
         (outer1 (cv-neutral-level-application-of-values (list universe1)))
         (outer2 (cv-neutral-level-application-of-values (list universe2)))
         (outer3 (cv-neutral-level-application-of-values (list universe3))))
    (is (castam::level-equal-p level1 level2))
    (is (castam::level-equal-p outer1 outer2))
    (is (not (castam::level-equal-p outer1 outer3)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical universe1 universe2)
          (and ok (eq :equal reason))))
    (is (not (castam::convert-canonical universe1 universe3)))
    (is (eq :unknown (castam::level-leq outer1 outer3)))
    (is (not (eq :yes (castam::level-leq outer1 outer3))))))

(test core-eval-lambda-beta-single-and-multi-group
  (let* ((a-term (cv-global-term "std:a"))
         (single (cv-lam
                  (list (cv-binder "x" (cv-global-term "std:Nat")))
                  (cv-app-term (cv-global-term "std:f")
                               (list (cv-var 0)))))
         (single-result
           (castam::eval-core
            (cv-app-term single (list a-term))
            nil nil)))
    (is (castam::sem-neutral-p single-result))
    (is (string= "std:f"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head single-result))))
    (is (string= "std:a"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head
                   (first (castam::sem-neutral-app-arguments
                           (first (castam::sem-neutral-spine
                                   single-result)))))))))
  (let* ((multi (cv-lam
                 (list (cv-binder "x" (cv-global-term "std:Nat"))
                       (cv-binder "y" (cv-global-term "std:Nat")))
                 (cv-app-term (cv-global-term "std:pair")
                              (list (cv-var 1) (cv-var 0)))))
         (result (castam::eval-core
                  (cv-app-term multi
                               (list (cv-global-term "std:a")
                                     (cv-global-term "std:b")))
                  nil nil))
         (arguments (castam::sem-neutral-app-arguments
                     (first (castam::sem-neutral-spine result)))))
    (is (= 2 (length arguments)))
    (is (string= "std:a"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head (first arguments)))))
    (is (string= "std:b"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head (second arguments)))))))

(test core-eval-lambda-beta-avoids-capture
  (let* ((inner (cv-lam
                 (list (cv-binder "x" (cv-global-term "std:Nat")))
                 (cv-var 1)))
         (outer (cv-lam
                 (list (cv-binder "y" (cv-global-term "std:Nat")))
                 inner))
         (partial (castam::eval-core
                   (cv-app-term outer (list (cv-global-term "std:a")))
                   nil nil)))
    (is (castam::sem-lam-group-p partial))
    (let ((result (castam::apply-semantic-function
                   partial
                   (list (castam::make-sem-neutral-global "std:b")))))
      (is (string= "std:a"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head result)))))))

(test core-eval-let-zeta-uses-outer-and-extended-environments
  (let* ((outer (castam::make-sem-neutral-global "std:outer"))
         (value-term (cv-app-term (cv-global-term "std:g")
                                  (list (cv-var 0))))
         (body-term (cv-app-term (cv-global-term "std:f")
                                 (list (cv-var 0) (cv-var 1))))
         (term (cv-let (cv-binder "x" (cv-global-term "std:Nat"))
                       value-term
                       body-term))
         (result (castam::eval-core term (list outer) nil))
         (arguments (castam::sem-neutral-app-arguments
                     (first (castam::sem-neutral-spine result)))))
    (is (= 2 (length arguments)))
    (is (string= "std:g"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head (first arguments)))))
    (is (string= "std:outer"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head
                   (first (castam::sem-neutral-app-arguments
                           (first (castam::sem-neutral-spine
                                   (first arguments)))))))))
    (is (string= "std:outer"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head (second arguments)))))))

(test core-eval-delta-alias-and-transparent-function
  (let* ((alias-definition
           (cv-definition "user:Alias" :alias (cv-global-term "std:Nat")))
         (function-definition
           (cv-definition
            "user:callF"
            :function
            (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-app-term (cv-global-term "std:f")
                                 (list (cv-var 0))))))
         (global-env (cv-global-env alias-definition function-definition))
         (outer (castam::make-sem-neutral-global "std:outer"))
         (alias-value (castam::eval-core
                       (cv-global-term "user:Alias")
                       (list outer)
                       global-env))
         (call-value (castam::eval-core
                      (cv-app-term (cv-global-term "user:callF")
                                   (list (cv-global-term "std:a")))
                      nil
                      global-env)))
    (is (castam::sem-neutral-p alias-value))
    (is (string= "std:Nat"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head alias-value))))
    (is (null (castam::sem-neutral-spine alias-value)))
    (is (string= "std:f"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head call-value))))
    (is (string= "std:a"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head
                   (first (castam::sem-neutral-app-arguments
                           (first (castam::sem-neutral-spine call-value))))))))))

(test core-eval-recursive-function-unfolds-one-layer-on-application
  (let* ((definition
           (cv-definition
            "user:rec"
            :recursive-function
            (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-var 0))))
         (global-env (cv-global-env definition))
         (expanded (castam::eval-core
                    (cv-global-term "user:rec")
                    nil global-env))
         (applied (castam::eval-core
                   (cv-app-term (cv-global-term "user:rec")
                                (list (cv-global-term "std:a")))
                   nil global-env)))
    (is (castam::sem-lam-group-p expanded))
    (is (= 1 (length (castam::sem-lam-group-binders expanded))))
    (is (string= "std:a"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head applied))))))

(test core-eval-opaque-definitions-are-not-unfolded
  (dolist (kind '(:inductive :nominal :oracle))
    (let* ((definition
             (cv-definition "user:opaque" kind
                            (cv-global-term "std:Hidden")))
           (global-env (cv-global-env definition))
           (value (castam::eval-core
                   (cv-global-term "user:opaque") nil global-env)))
      (is (castam::sem-neutral-p value))
      (is (string= "user:opaque"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head value))))
      (is (null (castam::sem-neutral-spine value)))))
  (dolist (case (list
                 (list :alias nil t)
                 (list :function t nil)
                 (list :recursive-function t nil)
                 (list :type-family nil t)))
    (let* ((kind (first case))
           (pure-p (second case))
           (total-p (third case))
           (definition
             (cv-definition "user:blocked" kind
                            (cv-global-term "std:Hidden")
                            :pure-p pure-p
                            :total-p total-p))
           (global-env (cv-global-env definition))
           (value (castam::eval-core
                   (cv-global-term "user:blocked") nil global-env)))
      (is (castam::sem-neutral-p value))
      (is (string= "user:blocked"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head value))))
      (is (null (castam::sem-neutral-spine value))))))

(test core-unfold-definition-policy
  (let ((body (cv-global-term "std:Hidden")))
    (dolist (kind '(:alias :function :recursive-function :type-family))
      (is (castam::unfold-definition-p
           (cv-definition "user:yes" kind body)))
      (is (not (castam::unfold-definition-p
                (cv-definition "user:no-pure" kind body :pure-p nil))))
      (is (not (castam::unfold-definition-p
                (cv-definition "user:no-total" kind body :total-p nil))))
      (is (not (castam::unfold-definition-p
                (cv-definition "user:no-body" kind nil)))))
    (dolist (kind '(:inductive :nominal :oracle))
      (is (not (castam::unfold-definition-p
                (cv-definition "user:opaque" kind body)))))))

(test core-eval-does-not-force-pi-record-or-lambda
  (let* ((bad-type (cv-app-term (cv-var 42) nil))
         (span (cv-span 7))
         (env (list (castam::make-sem-neutral-global "std:outer")))
         (pi-term (cv-pi (list (cv-binder "x" bad-type))
                         (cv-global-term "std:Result")
                         :span span))
         (record-term (cv-record-type
                       (list (cv-field "f" bad-type))
                       :span span))
         (lambda-term (cv-lam (list (cv-binder "x" bad-type))
                              (cv-app-term (cv-global-term "std:would-redex")
                                           (list (cv-var 99)))
                              :span span))
         (pi-value (castam::eval-core pi-term env nil))
         (record-value (castam::eval-core record-term env nil))
         (lambda-value (castam::eval-core lambda-term env nil)))
    (is (castam::sem-pi-group-p pi-value))
    (is (eq pi-term (castam::sem-pi-group-term pi-value)))
    (is (eq env (castam::sem-pi-group-env pi-value)))
    (is (eq span (castam::sem-pi-group-span pi-value)))
    (is (castam::sem-record-type-p record-value))
    (is (eq record-term (castam::sem-record-type-term record-value)))
    (is (eq env (castam::sem-record-type-env record-value)))
    (is (castam::sem-lam-group-p lambda-value))
    (is (eq (castam::core-lam-group-body lambda-term)
            (castam::sem-lam-group-body lambda-value)))
    (is (eq env (castam::sem-lam-group-env lambda-value)))
    (is (eq span (castam::sem-lam-group-span lambda-value)))))

(test core-eval-record-values-and-projections
  (let* ((entry-span (cv-span 5))
         (record-term
           (cv-record-value
            (list (cv-entry "n"
                            (cv-app-term (cv-global-term "std:g")
                                         (list (cv-global-term "std:a")))
                            :span entry-span)
                  (cv-entry "m" (cv-global-term "std:b")))
            :span entry-span))
         (record (castam::eval-core record-term nil nil))
         (entries (castam::sem-record-value-entries record)))
    (is (castam::sem-record-value-p record))
    (is (eq record-term (castam::sem-record-value-term record)))
    (is (eq entry-span (castam::sem-record-value-span record)))
    (is (= 2 (length entries)))
    (is (string= "n" (castam::sem-record-entry-name (first entries))))
    (is (string= "m" (castam::sem-record-entry-name (second entries))))
    (is (eq entry-span (castam::sem-record-entry-span (first entries))))
    (let ((projected (castam::project-semantic-record record "m")))
      (is (string= "std:b"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head projected)))))
    (let ((evaluated (castam::eval-core
                      (cv-projection record-term "n") nil nil)))
      (is (string= "std:g"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head evaluated)))))
    (is (eq :missing-field
            (cv-error-kind
             (lambda ()
               (castam::project-semantic-record record "missing")))))
    (let* ((neutral (castam::make-sem-neutral-var 0))
           (projected (castam::project-semantic-record neutral "n")))
      (is (= 1 (length (castam::sem-neutral-spine projected))))
      (is (castam::sem-neutral-projection-p
           (first (castam::sem-neutral-spine projected))))
      (is (string= "n"
                   (castam::sem-neutral-projection-key
                    (first (castam::sem-neutral-spine projected))))))
    (let ((neutral-projection
            (castam::eval-core
             (cv-projection (cv-global-term "std:r") "n")
             nil nil)))
      (is (string= "std:r"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head neutral-projection))))
      (is (= 1 (length (castam::sem-neutral-spine neutral-projection))))
      (is (string= "n"
                   (castam::sem-neutral-projection-key
                    (first (castam::sem-neutral-spine
                            neutral-projection))))))
    (is (eq :not-a-record
            (cv-error-kind
             (lambda ()
               (castam::project-semantic-record
                (castam::make-sem-universe
                 :level (castam::make-sem-level-zero))
                "n")))))))

(test core-eval-universe-evaluates-level
  (let* ((span (cv-span 9))
         (level-term (cv-level-max (cv-level-s (cv-level-z))
                                   (cv-level-z)))
         (term (cv-universe level-term :span span))
         (value (castam::eval-core term nil nil)))
    (is (castam::sem-universe-p value))
    (is (castam::sem-level-max-p (castam::sem-universe-level value)))
    (is (eq term (castam::sem-universe-term value)))
    (is (eq span (castam::sem-universe-span value))))
  (let* ((definition (cv-definition
                      "user:one" :alias (cv-level-s (cv-level-z))))
         (global-env (cv-global-env definition))
         (value (castam::eval-core
                 (cv-universe (cv-global-term "user:one"))
                 nil global-env)))
    (is (castam::sem-level-succ-p (castam::sem-universe-level value)))
    (is (castam::sem-level-zero-p
         (castam::sem-level-succ-argument
          (castam::sem-universe-level value))))))

(test core-eval-neutral-application-spine-order
  (let* ((a-term (cv-global-term "std:a"))
         (b-term (cv-global-term "std:b"))
         (once (castam::eval-core
                (cv-app-term (cv-global-term "user:f")
                             (list a-term b-term))
                nil nil)))
    (is (castam::sem-neutral-p once))
    (is (string= "user:f"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head once))))
    (is (= 1 (length (castam::sem-neutral-spine once))))
    (let ((arguments (castam::sem-neutral-app-arguments
                      (first (castam::sem-neutral-spine once)))))
      (is (= 2 (length arguments)))
      (is (string= "std:a"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head (first arguments)))))
      (is (string= "std:b"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head (second arguments))))))
    (let* ((twice (castam::eval-core
                   (cv-app-term
                    (cv-app-term (cv-global-term "user:f") (list a-term))
                    (list b-term))
                   nil nil))
           (spine (castam::sem-neutral-spine twice)))
      (is (= 2 (length spine)))
      (is (string= "std:a"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head
                     (first (castam::sem-neutral-app-arguments
                             (first spine)))))))
      (is (string= "std:b"
                   (castam::sem-neutral-head-value
                    (castam::sem-neutral-head
                     (first (castam::sem-neutral-app-arguments
                             (second spine))))))))))

(test core-eval-rejects-arity-mismatch-and-non-functions
  (let* ((function (cv-lam
                    (list (cv-binder "x" (cv-global-term "std:Nat"))
                          (cv-binder "y" (cv-global-term "std:Nat")))
                    (cv-var 0)))
         (missing (cv-app-term function
                               (list (cv-global-term "std:a"))))
         (extra (cv-app-term function
                             (list (cv-global-term "std:a")
                                   (cv-global-term "std:b")
                                   (cv-global-term "std:c")))))
    (is (eq :arity-mismatch
            (cv-error-kind
             (lambda () (castam::eval-core missing nil nil)))))
    (is (eq :arity-mismatch
            (cv-error-kind
             (lambda () (castam::eval-core extra nil nil)))))
    (is (eq :arity-mismatch
            (cv-error-kind
             (lambda ()
               (castam::apply-semantic-function
                (castam::make-sem-lam-group
                 :binders (list (cv-binder "x" (cv-global-term "std:Nat")))
                 :body (cv-var 0))
                nil)))))
    (let ((neutral (castam::make-sem-neutral-global "user:f")))
      (is (eq :not-a-function
              (cv-error-kind
               (lambda ()
                 (castam::apply-semantic-function
                  (castam::make-sem-record-value :entries nil)
                  (list neutral)))))))
    (let ((applied (castam::apply-semantic-function
                    (castam::make-sem-neutral-global "user:f")
                    (list (castam::make-sem-neutral-global "std:a")
                          (castam::make-sem-neutral-global "std:b")))))
      (is (= 1 (length (castam::sem-neutral-spine applied))))
      (is (= 2 (length (castam::sem-neutral-app-arguments
                        (first (castam::sem-neutral-spine applied)))))))))

(test core-eval-missing-global-is-neutral
  (let ((value (castam::eval-core
                (cv-global-term "user:missing") nil nil)))
    (is (castam::sem-neutral-p value))
    (is (string= "user:missing"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head value))))
    (is (null (castam::sem-neutral-spine value)))))

(test core-readback-normalizes-closed-redexes
  (let* ((a-term (cv-global-term "std:a"))
         (beta-term
           (cv-app-term
            (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-app-term (cv-global-term "std:f")
                                 (list (cv-var 0))))
            (list a-term)))
         (let-term
           (cv-let (cv-binder "x" (cv-global-term "std:Nat"))
                   a-term
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))))
         (alias-env
           (cv-global-env
            (cv-definition
             "user:Alias"
             :alias
             (cv-app-term (cv-global-term "std:g") (list a-term)))
            (cv-definition
             "user:callF"
             :function
             (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                     (cv-app-term (cv-global-term "std:f")
                                  (list (cv-var 0)))))))
         (expected-f-a
           '(:app-group (:global "std:f") ((:global "std:a")))))
    (is (equal expected-f-a
               (castam::core-term->s-expression
                (castam::normalize-core beta-term nil))))
    (is (equal expected-f-a
               (castam::core-term->s-expression
                (castam::normalize-core let-term nil))))
    (is (equal '(:app-group (:global "std:g") ((:global "std:a")))
               (castam::core-term->s-expression
                (castam::normalize-core
                 (cv-global-term "user:Alias")
                 alias-env))))
    (is (equal expected-f-a
               (castam::core-term->s-expression
                (castam::normalize-core
                 (cv-app-term (cv-global-term "user:callF")
                              (list a-term))
                 alias-env))))))

(test core-readback-neutral-variable-depth-indices
  (is (= 0 (castam::core-var-index
            (castam::readback-value
             (castam::make-sem-neutral-var 0) 1))))
  (is (= 1 (castam::core-var-index
            (castam::readback-value
             (castam::make-sem-neutral-var 1) 3))))
  (is (= 1 (castam::core-var-index
            (castam::readback-value
             (castam::make-sem-neutral-var 0) 2))))
  (is (eq :negative-debruijn
          (cv-error-kind
           (lambda ()
             (castam::readback-value
              (castam::make-sem-neutral-var 2) 2))))))

(test core-readback-free-variable-order-and-shadowing
  (let* ((env (castam::semantic-env-for-neutrals '(1 0)))
         (near (castam::normalize-core (cv-var 0) nil
                                       :env env :depth 2))
         (far (castam::normalize-core (cv-var 1) nil
                                      :env env :depth 2)))
    (is (= 0 (castam::core-var-index near)))
    (is (= 1 (castam::core-var-index far))))
  (let* ((free (castam::make-sem-neutral-var 0))
         (term (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                       (cv-app-term (cv-global-term "std:f")
                                    (list (cv-var 0) (cv-var 1)))))
         (normalized (castam::normalize-core
                      term nil :env (list free) :depth 1))
         (binder (first (castam::core-lam-group-binders normalized)))
         (arguments (castam::core-app-group-arguments
                     (castam::core-lam-group-body normalized))))
    (is (string= "x" (castam::core-binder-name binder)))
    (is (= 0 (castam::core-var-index (first arguments))))
    (is (= 1 (castam::core-var-index (second arguments))))))

(test core-readback-neutral-spine-preserves-order
  (let* ((a-term (cv-global-term "std:a"))
         (b-term (cv-global-term "std:b"))
         (term
           (cv-app-term
            (cv-projection
             (cv-app-term (cv-global-term "user:f") (list a-term))
             "n")
            (list b-term)))
         (normalized (castam::normalize-core term nil)))
    (is (equal
         '(:app-group
           (:projection
            (:app-group (:global "user:f") ((:global "std:a")))
            "n")
           ((:global "std:b")))
         (castam::core-term->s-expression normalized)))))

(test core-readback-normalizes-lambda-and-pi-binder-types
  (let* ((binder-span (cv-span 3))
         (pi-span (cv-span 8))
         (redex-type
           (cv-app-term
            (cv-lam (list (cv-binder "y" (cv-global-term "std:Nat")))
                    (cv-var 0))
            (list (cv-global-term "std:a"))))
         (result-redex
           (cv-app-term
            (cv-lam (list (cv-binder "z" (cv-global-term "std:Nat")))
                    (cv-var 0))
            (list (cv-global-term "std:b"))))
         (lambda-term
           (cv-lam
            (list (cv-binder "x"
                             redex-type
                             :multiplicity :erased
                             :visibility :implicit
                             :span binder-span))
            (cv-var 0)))
         (pi-term
           (cv-pi
            (list (cv-binder "x"
                             redex-type
                             :multiplicity :affine
                             :visibility :implicit
                             :span binder-span))
            result-redex
            :total-p t
            :span pi-span))
         (lambda-value (castam::eval-core lambda-term nil nil))
         (lambda-back (castam::readback-value lambda-value 0))
         (lambda-binder (first (castam::core-lam-group-binders lambda-back)))
         (pi-value (castam::eval-core pi-term nil nil))
         (pi-back (castam::readback-value pi-value 0))
         (pi-binder (first (castam::core-pi-group-binders pi-back))))
    (is (string= "x" (castam::core-binder-name lambda-binder)))
    (is (equal '(:global "std:a")
               (castam::core-term->s-expression
                (castam::core-binder-type lambda-binder))))
    (is (eq :erased (castam::core-binder-multiplicity lambda-binder)))
    (is (eq :implicit (castam::core-binder-visibility lambda-binder)))
    (is (eq binder-span (castam::core-binder-span lambda-binder)))
    (is (equal '(:var 0)
               (castam::core-term->s-expression
                (castam::core-lam-group-body lambda-back))))
    (is (string= "x" (castam::core-binder-name pi-binder)))
    (is (equal '(:global "std:a")
               (castam::core-term->s-expression
                (castam::core-binder-type pi-binder))))
    (is (eq :affine (castam::core-binder-multiplicity pi-binder)))
    (is (eq :implicit (castam::core-binder-visibility pi-binder)))
    (is (eq binder-span (castam::core-binder-span pi-binder)))
    (is (equal '(:global "std:b")
               (castam::core-term->s-expression
                (castam::core-pi-group-result pi-back))))
    (is (eq t (castam::core-pi-group-total-p pi-back)))
    (is (eq pi-span (castam::core-pi-group-span pi-back))))
  (let* ((pi-term
           (cv-pi
            (list (cv-binder "x" (cv-global-term "std:Nat"))
                  (cv-binder "y" (cv-var 0)))
            (cv-app-term (cv-global-term "std:f")
                         (list (cv-var 1) (cv-var 0)))))
         (back (castam::readback-value
                (castam::eval-core pi-term nil nil) 0))
         (binders (castam::core-pi-group-binders back)))
    (is (= 2 (length binders)))
    (is (equal '(:var 0)
               (castam::core-term->s-expression
                (castam::core-binder-type (second binders)))))
    (is (equal '(:app-group (:global "std:f") ((:var 1) (:var 0)))
               (castam::core-term->s-expression
                (castam::core-pi-group-result back))))))

(test core-readback-normalizes-record-field-types
  (let* ((field-span (cv-span 12))
         (redex-type
           (cv-app-term
            (cv-lam (list (cv-binder "y" (cv-global-term "std:Nat")))
                    (cv-var 0))
            (list (cv-global-term "std:a"))))
         (record-term
           (cv-record-type
            (list (cv-field "a" redex-type :span field-span)
                  (cv-field "b" (cv-var 0)))))
         (back (castam::readback-value
                (castam::eval-core record-term nil nil) 0))
         (fields (castam::core-record-type-fields back)))
    (is (= 2 (length fields)))
    (is (string= "a" (castam::core-field-name (first fields))))
    (is (equal '(:global "std:a")
               (castam::core-term->s-expression
                (castam::core-field-type (first fields)))))
    (is (eq field-span (castam::core-field-span (first fields))))
    (is (string= "b" (castam::core-field-name (second fields))))
    (is (equal '(:var 0)
               (castam::core-term->s-expression
                (castam::core-field-type (second fields)))))))

(test core-readback-at-pi-eta-long
  (let* ((binder-span (cv-span 11))
         (binder (cv-binder "x"
                            (cv-global-term "std:Nat")
                            :multiplicity :linear
                            :visibility :implicit
                            :span binder-span))
         (type-term (cv-pi (list binder)
                           (cv-global-term "std:Nat")
                           :total-p t))
         (type-value (castam::eval-core type-term nil nil))
         (neutral (castam::make-sem-neutral-global "user:f"))
         (eta (castam::readback-at type-value neutral 0))
         (eta-binder (first (castam::core-lam-group-binders eta))))
    (is (castam::core-lam-group-p eta))
    (is (= 1 (length (castam::core-lam-group-binders eta))))
    (is (string= "x" (castam::core-binder-name eta-binder)))
    (is (eq :linear (castam::core-binder-multiplicity eta-binder)))
    (is (eq :implicit (castam::core-binder-visibility eta-binder)))
    (is (eq binder-span (castam::core-binder-span eta-binder)))
    (is (equal '(:global "std:Nat")
               (castam::core-term->s-expression
                (castam::core-binder-type eta-binder))))
    (is (equal
         '(:app-group (:global "user:f") ((:var 0)))
         (castam::core-term->s-expression
          (castam::core-lam-group-body eta)))))
  (let* ((type-term
           (cv-pi
            (list (cv-binder "x" (cv-global-term "std:Nat"))
                  (cv-binder "y" (cv-global-term "std:Nat")))
            (cv-global-term "std:Nat")))
         (type-value (castam::eval-core type-term nil nil))
         (eta (castam::readback-at
               type-value
               (castam::make-sem-neutral-global "user:f")
               0)))
    (is (= 2 (length (castam::core-lam-group-binders eta))))
    (is (equal
         '(:app-group (:global "user:f") ((:var 1) (:var 0)))
         (castam::core-term->s-expression
          (castam::core-lam-group-body eta))))))

(test core-readback-at-record-eta-long
  (let* ((type-term
           (cv-record-type
            (list (cv-field "a" (cv-global-term "std:Nat"))
                  (cv-field "b" (cv-global-term "std:Nat")))))
         (type-value (castam::eval-core type-term nil nil))
         (neutral (castam::make-sem-neutral-global "user:r"))
         (eta (castam::readback-at type-value neutral 0)))
    (is (castam::core-record-value-p eta))
    (is (equal
         '(:record-value
           ((:entry "a" (:projection (:global "user:r") "a"))
            (:entry "b" (:projection (:global "user:r") "b"))))
         (castam::core-term->s-expression eta))))
  (let* ((type-term
           (cv-record-type
            (list (cv-field "a" (cv-universe (cv-level-z)))
                  (cv-field "b" (cv-var 0)))))
         (type-value (castam::eval-core type-term nil nil))
         (eta (castam::readback-at
               type-value
               (castam::make-sem-neutral-global "user:r")
               0)))
    (is (= 2 (length (castam::core-record-value-entries eta))))
    (is (equal
         '(:record-value
           ((:entry "a" (:projection (:global "user:r") "a"))
            (:entry "b" (:projection (:global "user:r") "b"))))
         (castam::core-term->s-expression eta))))
  (let* ((empty-type (castam::eval-core
                      (cv-record-type nil) nil nil))
         (eta (castam::readback-at
               empty-type
               (castam::make-sem-neutral-var 0)
               0)))
    (is (equal '(:record-value nil)
               (castam::core-term->s-expression eta))))
  (let ((empty-value (castam::make-sem-record-value :entries nil)))
    (is (equal '(:record-value nil)
               (castam::core-term->s-expression
                (castam::readback-value empty-value 0))))))

(test core-instantiate-telescope-helpers
  (let* ((alias-definition
           (cv-definition "user:NatAlias" :alias
                          (cv-global-term "std:Nat")))
         (global-env (cv-global-env alias-definition))
         (pi-term
           (cv-pi
            (list (cv-binder "x" (cv-global-term "user:NatAlias"))
                  (cv-binder "y" (cv-var 0)))
            (cv-app-term (cv-global-term "std:pair")
                         (list (cv-var 1) (cv-var 0)))))
         (pi-value (castam::eval-core pi-term nil global-env))
         (value-a (castam::make-sem-neutral-global "std:A"))
         (value-b (castam::make-sem-neutral-global "std:B"))
         (domain0 (castam::instantiate-pi-domain pi-value nil))
         (domain1 (castam::instantiate-pi-domain pi-value (list value-a)))
         (result (castam::instantiate-pi-result pi-value
                                                (list value-a value-b)))
         (arguments (castam::sem-neutral-app-arguments
                     (first (castam::sem-neutral-spine result)))))
    (is (castam::sem-neutral-p domain0))
    (is (string= "std:Nat"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head domain0))))
    (is (eq value-a domain1))
    (is (= 2 (length arguments)))
    (is (eq value-a (first arguments)))
    (is (eq value-b (second arguments))))
  (let* ((record-term
           (cv-record-type
            (list (cv-field "a" (cv-global-term "user:NatAlias"))
                  (cv-field "b" (cv-var 0))
                  (cv-field "c" (cv-var 1)))))
         (global-env (cv-global-env
                      (cv-definition "user:NatAlias" :alias
                                     (cv-global-term "std:Nat"))))
         (record-type (castam::eval-core record-term nil global-env))
         (value-a (castam::make-sem-neutral-global "std:A"))
         (value-b (castam::make-sem-neutral-global "std:B"))
         (field0 (castam::instantiate-record-field-type
                  record-type 0 nil))
         (field1 (castam::instantiate-record-field-type
                  record-type 1 (list value-a)))
         (field2 (castam::instantiate-record-field-type
                  record-type 2 (list value-a value-b))))
    (is (string= "std:Nat"
                 (castam::sem-neutral-head-value
                  (castam::sem-neutral-head field0))))
    (is (eq value-a field1))
    (is (eq value-a field2))))

(test core-normalize-at-and-span-insensitivity
  (let* ((binder (cv-binder "x" (cv-global-term "std:Nat")))
         (type-term (cv-pi (list binder) (cv-global-term "std:Nat")))
         (term (cv-global-term "user:f"))
         (normalized (castam::normalize-at type-term term nil)))
    (is (equal
         '(:lam-group
           ((:binder "x" (:global "std:Nat") :default :explicit))
           (:app-group (:global "user:f") ((:var 0))))
         (castam::core-term->s-expression normalized))))
  (let* ((record-type-term
           (cv-record-type
            (list (cv-field "a" (cv-global-term "std:Nat")))))
         (normalized (castam::normalize-at
                      record-type-term
                      (cv-global-term "user:r")
                      nil)))
    (is (equal
         '(:record-value
           ((:entry "a" (:projection (:global "user:r") "a"))))
         (castam::core-term->s-expression normalized))))
  (let* ((span (cv-span 2))
         (plain
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))))
         (spanned
           (cv-lam (list (cv-binder "x"
                                    (cv-global-term "std:Nat")
                                    :span span))
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))
                   :span span))
         (plain-normalized (castam::normalize-core plain nil))
         (spanned-normalized (castam::normalize-core spanned nil)))
    (is (equal (castam::core-term->s-expression plain-normalized)
               (castam::core-term->s-expression spanned-normalized)))
    (is (eq span (castam::core-lam-group-span spanned-normalized)))
    (is (eq span (castam::core-binder-span
                  (first (castam::core-lam-group-binders
                          spanned-normalized)))))))

(test core-conversion-alpha-beta-zeta-delta
  (let* ((type-value (castam::eval-core
                      (cv-global-term "std:Nat") nil nil))
         (a-value (castam::eval-core
                   (cv-global-term "std:a") nil nil))
         (beta-value
           (castam::eval-core
            (cv-app-term
             (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                     (cv-var 0))
             (list (cv-global-term "std:a")))
            nil nil))
         (zeta-value
           (castam::eval-core
            (cv-let (cv-binder "x" (cv-global-term "std:Nat"))
                    (cv-global-term "std:a")
                    (cv-var 0))
            nil nil))
         (alias-env
           (cv-global-env
            (cv-definition "user:Alias" :alias
                           (cv-global-term "std:a"))))
         (delta-value
           (castam::eval-core
            (cv-global-term "user:Alias") nil alias-env))
         (alpha-left
           (castam::eval-core
            (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-var 0))
            nil nil))
         (alpha-right
           (castam::eval-core
            (cv-lam (list (cv-binder "y" (cv-global-term "std:Nat")))
                    (cv-var 0))
            nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value type-value beta-value a-value)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value type-value zeta-value a-value)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value type-value delta-value a-value)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical alpha-left alpha-right)
          (and ok (eq :equal reason))))))

(test core-conversion-function-group-eta-preserves-arity
  (let* ((one-type-term
           (cv-pi (list (cv-binder "x" (cv-global-term "std:Nat")))
                  (cv-global-term "std:Nat")))
         (one-type (castam::eval-core one-type-term nil nil))
         (neutral (castam::make-sem-neutral-global "user:f"))
         (lambda-value
           (castam::eval-core
            (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-app-term (cv-global-term "user:f")
                                 (list (cv-var 0))))
            nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value one-type neutral lambda-value)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value one-type lambda-value neutral)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical neutral lambda-value)
          (and ok (eq :equal reason)))))
  (let* ((two-type-term
           (cv-pi
            (list (cv-binder "x" (cv-global-term "std:Nat"))
                  (cv-binder "y" (cv-global-term "std:Nat")))
            (cv-global-term "std:Nat")))
         (two-type (castam::eval-core two-type-term nil nil))
         (neutral (castam::make-sem-neutral-global "user:f"))
         (lambda-term
           (cv-lam
            (list (cv-binder "x" (cv-global-term "std:Nat"))
                  (cv-binder "y" (cv-global-term "std:Nat")))
            (cv-app-term (cv-global-term "user:f")
                         (list (cv-var 1) (cv-var 0)))))
         (lambda-value (castam::eval-core lambda-term nil nil)))
    (is (= 2 (length (castam::sem-lam-group-binders lambda-value))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value two-type neutral lambda-value)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical neutral lambda-value)
          (and ok (eq :equal reason))))))

(test core-conversion-rejects-arity-and-binder-metadata-mismatch
  (let* ((one-type (castam::eval-core
                    (cv-pi
                     (list (cv-binder "x" (cv-global-term "std:Nat")))
                     (cv-global-term "std:Nat"))
                    nil nil))
         (two-type (castam::eval-core
                    (cv-pi
                     (list (cv-binder "x" (cv-global-term "std:Nat"))
                           (cv-binder "y" (cv-global-term "std:Nat")))
                     (cv-global-term "std:Nat"))
                    nil nil))
         (linear-type (castam::eval-core
                       (cv-pi
                        (list (cv-binder "x" (cv-global-term "std:Nat")
                                         :multiplicity :linear))
                        (cv-global-term "std:Nat"))
                       nil nil))
         (implicit-type (castam::eval-core
                         (cv-pi
                          (list (cv-binder "x" (cv-global-term "std:Nat")
                                           :visibility :implicit))
                          (cv-global-term "std:Nat"))
                         nil nil))
         (erased-type (castam::eval-core
                       (cv-pi
                        (list (cv-binder "x" (cv-global-term "std:Nat")
                                         :multiplicity :erased))
                        (cv-global-term "std:Nat"))
                       nil nil)))
    (dolist (pair (list (list one-type two-type)
                        (list one-type linear-type)
                        (list one-type implicit-type)
                        (list one-type erased-type)))
      (is (multiple-value-bind (ok reason)
              (castam::convert-type (first pair) (second pair))
            (and (not ok)
                 (eq :binder-mismatch reason)))))
    (let* ((closure-one
             (castam::eval-core
              (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                      (cv-var 0))
              nil nil))
           (closure-two
             (castam::eval-core
              (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat"))
                            (cv-binder "y" (cv-global-term "std:Nat")))
                      (cv-var 0))
              nil nil))
           (closure-linear
             (castam::eval-core
              (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")
                                       :multiplicity :linear))
                      (cv-var 0))
              nil nil)))
      (is (multiple-value-bind (ok reason)
              (castam::convert-canonical closure-one closure-two)
            (and (not ok) (eq :binder-mismatch reason))))
      (is (multiple-value-bind (ok reason)
              (castam::convert-canonical closure-one closure-linear)
            (and (not ok) (eq :binder-mismatch reason))))
      (is (multiple-value-bind (ok reason)
              (castam::convert-value linear-type
                                     (castam::make-sem-neutral-global "user:f")
                                     closure-one)
            (and (not ok) (eq :binder-mismatch reason))))
      (let* ((curried-type
               (castam::eval-core
                (cv-pi
                 (list (cv-binder "x" (cv-global-term "std:Nat")))
                 (cv-pi
                  (list (cv-binder "y" (cv-global-term "std:Nat")))
                  (cv-global-term "std:Nat")))
                nil nil))
             (curried-closure
               (castam::eval-core
                (cv-lam
                 (list (cv-binder "x" (cv-global-term "std:Nat")))
                 (cv-lam
                  (list (cv-binder "y" (cv-global-term "std:Nat")))
                  (cv-app-term (cv-global-term "user:f")
                               (list (cv-var 0)))))
                nil nil)))
        (multiple-value-bind (ok reason)
            (castam::convert-canonical closure-one curried-closure)
          (is (not ok))
          (is (keywordp reason)))
        (multiple-value-bind (ok reason)
            (castam::convert-canonical closure-two curried-closure)
          (is (not ok))
          (is (eq :binder-mismatch reason)))
        (multiple-value-bind (ok reason)
            (castam::convert-value curried-type
                                   (castam::make-sem-neutral-global "user:f")
                                   (castam::make-sem-neutral-global "user:g"))
          (is (not ok))
          (is (keywordp reason)))))))

(test core-conversion-record-eta-and-unit-eta
  (let* ((record-type-term
           (cv-record-type
            (list (cv-field "a" (cv-global-term "std:Nat"))
                  (cv-field "b" (cv-global-term "std:Nat")))))
         (record-type (castam::eval-core record-type-term nil nil))
         (neutral (castam::make-sem-neutral-global "user:r"))
         (record-value
           (castam::eval-core
            (cv-record-value
             (list (cv-entry "a"
                             (cv-projection (cv-global-term "user:r") "a"))
                   (cv-entry "b"
                             (cv-projection (cv-global-term "user:r") "b"))))
            nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value record-type neutral record-value)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value record-type record-value neutral)
          (and ok (eq :equal reason)))))
  (let* ((empty-type (castam::eval-core
                      (cv-record-type nil) nil nil))
         (neutral (castam::make-sem-neutral-var 0))
         (empty-record (castam::make-sem-record-value :entries nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value empty-type neutral empty-record)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical neutral empty-record)
          (and ok (eq :equal reason))))))

(test core-conversion-record-mismatches
  (let* ((type-ab (castam::eval-core
                   (cv-record-type
                    (list (cv-field "a" (cv-global-term "std:Nat"))
                          (cv-field "b" (cv-global-term "std:Nat"))))
                   nil nil))
         (type-ba (castam::eval-core
                   (cv-record-type
                    (list (cv-field "b" (cv-global-term "std:Nat"))
                          (cv-field "a" (cv-global-term "std:Nat"))))
                   nil nil))
         (type-renamed (castam::eval-core
                        (cv-record-type
                         (list (cv-field "a" (cv-global-term "std:Nat"))
                               (cv-field "c" (cv-global-term "std:Nat"))))
                        nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type type-ab type-ba)
          (and (not ok) (eq :field-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type type-ab type-renamed)
          (and (not ok) (eq :field-mismatch reason))))
    (let* ((value-ab
             (castam::eval-core
              (cv-record-value
               (list (cv-entry "a" (cv-global-term "std:a"))
                     (cv-entry "b" (cv-global-term "std:b"))))
              nil nil))
           (value-ba
             (castam::eval-core
              (cv-record-value
               (list (cv-entry "b" (cv-global-term "std:b"))
                     (cv-entry "a" (cv-global-term "std:a"))))
              nil nil))
           (value-different
             (castam::eval-core
              (cv-record-value
               (list (cv-entry "a" (cv-global-term "std:a"))
                     (cv-entry "b" (cv-global-term "std:c"))))
              nil nil)))
      (is (multiple-value-bind (ok reason)
              (castam::convert-canonical value-ab value-ba)
            (and (not ok) (eq :field-mismatch reason))))
      (is (multiple-value-bind (ok reason)
              (castam::convert-canonical value-ab value-different)
            (and (not ok) (keywordp reason))))
      (is (multiple-value-bind (ok reason)
              (castam::convert-value type-ab value-ab value-different)
            (and (not ok) (keywordp reason)))))))

(test core-conversion-nested-eta-in-neutral-application-arguments
  (let* ((lambda-term
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                   (cv-app-term (cv-global-term "user:f")
                                (list (cv-var 0)))))
         (left (castam::eval-core
                (cv-app-term (cv-global-term "user:h")
                             (list (cv-global-term "user:f")))
                nil nil))
         (right (castam::eval-core
                 (cv-app-term (cv-global-term "user:h")
                              (list lambda-term))
                 nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral left right)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical left right)
          (and ok (eq :equal reason)))))
  (let* ((record-value-term
           (cv-record-value
            (list (cv-entry
                   "a"
                   (cv-projection (cv-global-term "user:r") "a")))))
         (left (castam::eval-core
                (cv-app-term (cv-global-term "user:h")
                             (list (cv-global-term "user:r")))
                nil nil))
         (right (castam::eval-core
                 (cv-app-term (cv-global-term "user:h")
                              (list record-value-term))
                 nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical left right)
          (and ok (eq :equal reason))))))

(test core-conversion-record-dependent-field-types
  (let* ((record-type-term
           (cv-record-type
            (list (cv-field "a" (cv-universe (cv-level-z)))
                  (cv-field "b" (cv-var 0)))))
         (record-type (castam::eval-core record-type-term nil nil))
         (left (castam::eval-core
                (cv-record-value
                 (list (cv-entry "a" (cv-global-term "std:Nat"))
                       (cv-entry "b" (cv-global-term "std:x"))))
                nil nil))
         (right-same (castam::eval-core
                      (cv-record-value
                       (list (cv-entry "a" (cv-global-term "std:Nat"))
                             (cv-entry "b" (cv-global-term "std:x"))))
                      nil nil))
         (right-different (castam::eval-core
                           (cv-record-value
                            (list (cv-entry "a" (cv-global-term "std:Nat"))
                                  (cv-entry "b" (cv-global-term "std:y"))))
                           nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value record-type left right-same)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value record-type left right-different)
          (and (not ok) (keywordp reason))))))

(test core-conversion-neutral-heads-and-spines
  (let* ((a-term (cv-global-term "std:a"))
         (b-term (cv-global-term "std:b"))
         (fa (castam::eval-core
              (cv-app-term (cv-global-term "user:f") (list a-term))
              nil nil))
         (fa-copy (castam::eval-core
                   (cv-app-term (cv-global-term "user:f") (list a-term))
                   nil nil))
         (fb (castam::eval-core
              (cv-app-term (cv-global-term "user:f") (list b-term))
              nil nil))
         (ga (castam::eval-core
              (cv-app-term (cv-global-term "user:g") (list a-term))
              nil nil))
         (projection-a (castam::eval-core
                        (cv-projection (cv-global-term "user:r") "a")
                        nil nil))
         (projection-b (castam::eval-core
                        (cv-projection (cv-global-term "user:r") "b")
                        nil nil)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral fa fa-copy)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral fa fb)
          (and (not ok) (eq :spine-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral fa ga)
          (and (not ok) (eq :head-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral projection-a projection-b)
          (and (not ok) (eq :spine-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral
             (castam::make-sem-neutral-var 0)
             (castam::make-sem-neutral-var 1))
          (and (not ok) (eq :head-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral
             (castam::make-sem-neutral-var 0)
             (castam::make-sem-neutral-global "user:x"))
          (and (not ok) (eq :head-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-neutral fa
             (castam::make-sem-neutral-global "user:f"))
          (and (not ok) (eq :spine-mismatch reason))))))

(test core-conversion-does-not-add-function-extensionality
  (let* ((pi-type (castam::eval-core
                   (cv-pi
                    (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-global-term "std:Nat"))
                   nil nil))
         (f (castam::make-sem-neutral-global "user:f"))
         (g (castam::make-sem-neutral-global "user:g")))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value pi-type f g)
          (and (not ok) (eq :head-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-canonical f g)
          (and (not ok) (eq :head-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-value pi-type f f)
          (and ok (eq :equal reason))))))

(test core-conversion-types-structure-and-heads
  (let* ((universe-zero (castam::eval-core
                         (cv-universe (cv-level-z)) nil nil))
         (universe-one (castam::eval-core
                        (cv-universe (cv-level-s (cv-level-z))) nil nil))
         (pi-nat (castam::eval-core
                  (cv-pi
                   (list (cv-binder "x" (cv-global-term "std:Nat")))
                   (cv-global-term "std:Nat"))
                  nil nil))
         (pi-nat-alpha (castam::eval-core
                        (cv-pi
                         (list (cv-binder "y" (cv-global-term "std:Nat")))
                         (cv-global-term "std:Nat"))
                        nil nil))
         (pi-bool (castam::eval-core
                   (cv-pi
                    (list (cv-binder "x" (cv-global-term "std:Bool")))
                    (cv-global-term "std:Nat"))
                   nil nil))
         (pi-total (castam::eval-core
                    (cv-pi
                     (list (cv-binder "x" (cv-global-term "std:Nat")))
                     (cv-global-term "std:Nat")
                     :total-p t)
                    nil nil))
         (record-one (castam::eval-core
                      (cv-record-type
                       (list (cv-field "a" (cv-global-term "std:Nat"))))
                      nil nil))
         (record-dependent (castam::eval-core
                            (cv-record-type
                             (list (cv-field "a" (cv-global-term "std:Nat"))
                                   (cv-field "b" (cv-var 0))))
                            nil nil))
         (record-dependent-copy
           (castam::eval-core
            (cv-record-type
             (list (cv-field "a" (cv-global-term "std:Nat"))
                   (cv-field "b" (cv-var 0))))
            nil nil))
         (neutral-type (castam::make-sem-neutral-var 0)))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type universe-zero universe-zero)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type universe-zero universe-one)
          (and (not ok) (eq :universe-level reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type pi-nat pi-nat-alpha)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type pi-nat pi-bool)
          (and (not ok) (keywordp reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type pi-nat pi-total)
          (and (not ok) (eq :total-mismatch reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type record-dependent record-dependent-copy)
          (and ok (eq :equal reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type
             record-one
             (castam::eval-core
              (cv-record-type
               (list (cv-field "a" (cv-global-term "std:Bool"))))
              nil nil))
          (and (not ok) (keywordp reason))))
    (is (multiple-value-bind (ok reason)
            (castam::convert-type neutral-type neutral-type)
          (and ok (eq :equal reason))))
    (dolist (pair (list (list pi-nat record-one)
                        (list record-one universe-zero)
                        (list pi-nat neutral-type)
                        (list universe-zero neutral-type)))
      (is (multiple-value-bind (ok reason)
              (castam::convert-type (first pair) (second pair))
            (and (not ok) (eq :type-head-mismatch reason)))))))

(test core-conversion-failures-return-keyword-reasons
  (let* ((pi-type (castam::eval-core
                   (cv-pi
                    (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-global-term "std:Nat"))
                   nil nil))
         (record-type (castam::eval-core
                       (cv-record-type
                        (list (cv-field "a" (cv-global-term "std:Nat"))))
                       nil nil))
         (record-value (castam::eval-core
                        (cv-record-value
                         (list (cv-entry "a" (cv-global-term "std:a"))))
                        nil nil))
         (neutral-f (castam::make-sem-neutral-global "user:f")))
    (multiple-value-bind (ok reason)
        (castam::convert-value pi-type record-value neutral-f)
      (is (not ok))
      (is (keywordp reason)))
    (multiple-value-bind (ok reason)
        (castam::convert-value record-type pi-type record-value)
      (is (not ok))
      (is (keywordp reason)))
    (multiple-value-bind (ok reason)
        (castam::convert-neutral pi-type record-type)
      (is (not ok))
      (is (keywordp reason)))))

(defun cv-literal (kind value &key span)
  (castam::make-core-literal :kind kind :value value :span span))

(defun cv-bool (value)
  (castam::make-core-constructor
   :owner (cv-global-term "std:Bool")
   :name (if value "True" "False")
   :unique-id (if value "std:True" "std:False")
   :arguments nil))

(defun cv-bool-case
    (condition then else &key (result-type (cv-global-term "std:Int")) span)
  (castam::make-core-case
   :scrutinee condition
   :scrutinee-type (cv-global-term "std:Bool")
   :result-type result-type
   :motive nil
   :alternatives
   (list
    (castam::make-core-case-alternative
     :constructor-name "True"
     :constructor-unique-id "std:True"
     :binders nil
     :body then
     :span span)
    (castam::make-core-case-alternative
     :constructor-name "False"
     :constructor-unique-id "std:False"
     :binders nil
     :body else
     :span span))
   :span span))

(test core-eval-literal-semantics
  (let ((value (castam::eval-core (cv-literal :integer 42) nil nil)))
    (is (castam::sem-literal-p value))
    (is (eq :integer (castam::sem-literal-kind value)))
    (is (= 42 (castam::sem-literal-value value))))
  (let ((value (castam::eval-core (cv-literal :string "yes") nil nil)))
    (is (equal "yes" (castam::sem-literal-value value))))
  (let ((value (castam::eval-core (cv-literal :float 1.5) nil nil)))
    (is (= 1.5 (castam::sem-literal-value value))))
  (let ((value (castam::eval-core (cv-literal :character #\x) nil nil)))
    (is (eq :character (castam::sem-literal-kind value)))
    (is (char= #\x (castam::sem-literal-value value)))))

(test core-eval-bool-case-selects-branch-lazily
  (let* ((bad-branch (cv-projection (cv-record-value nil) "missing"))
         (true-term (cv-bool-case (cv-bool t)
                                  (cv-literal :integer 7)
                                  bad-branch))
         (false-term (cv-bool-case (cv-bool nil)
                                   bad-branch
                                   (cv-literal :integer 8)))
         (true-value (castam::eval-core true-term nil nil))
         (false-value (castam::eval-core false-term nil nil)))
    (is (castam::sem-literal-p true-value))
    (is (= 7 (castam::sem-literal-value true-value)))
    (is (castam::sem-literal-p false-value))
    (is (= 8 (castam::sem-literal-value false-value)))))

(test core-eval-bool-case-with-blocked-condition-builds-neutral
  (let* ((condition (cv-global-term "user:c"))
         (term (cv-bool-case condition
                             (cv-literal :integer 1)
                             (cv-literal :integer 2)))
         (value (castam::eval-core term nil nil)))
    (is (castam::sem-blocked-case-p value))
    (is (castam::sem-neutral-p (castam::sem-blocked-case-scrutinee value)))
    (let* ((back (castam::readback-value value 0))
           (alternatives (castam::core-case-alternatives back)))
      (is (castam::core-case-p back))
      (is (equal '(:global "user:c")
                 (castam::core-term->s-expression
                  (castam::core-case-scrutinee back))))
      (is (equal '(:literal :integer 1)
                 (castam::core-term->s-expression
                  (castam::core-case-alternative-body
                   (first alternatives))))))))

(test core-readback-literal-values
  (let ((term (cv-literal :string "hello")))
    (let ((back (castam::readback-value
                 (castam::eval-core term nil nil) 0)))
      (is (castam::core-literal-p back))
      (is (eq :string (castam::core-literal-kind back)))
      (is (equal "hello" (castam::core-literal-value back))))))

(test core-conversion-literals-and-blocked-case
  (multiple-value-bind (ok reason)
      (castam::convert-canonical
       (castam::eval-core (cv-literal :integer 1) nil nil)
       (castam::eval-core (cv-literal :integer 1) nil nil))
    (is (not (null ok)))
    (is (eq :equal reason)))
  (multiple-value-bind (ok reason)
      (castam::convert-canonical
       (castam::eval-core (cv-literal :integer 1) nil nil)
       (castam::eval-core (cv-literal :integer 2) nil nil))
    (is (not ok))
    (is (keywordp reason)))
  (multiple-value-bind (ok reason)
      (castam::convert-canonical
       (castam::eval-core (cv-literal :character #\a) nil nil)
       (castam::eval-core (cv-literal :character #\a) nil nil))
    (is (not (null ok)))
    (is (eq :equal reason)))
  (multiple-value-bind (ok reason)
      (castam::convert-canonical
       (castam::eval-core (cv-literal :character #\a) nil nil)
       (castam::eval-core (cv-literal :character #\b) nil nil))
    (is (not ok))
    (is (eq :literal-mismatch reason)))
  (let* ((condition (cv-global-term "user:c"))
         (a (castam::eval-core
             (cv-bool-case condition
                           (cv-literal :integer 1)
                           (cv-literal :integer 2))
             nil nil))
         (b (castam::eval-core
             (cv-bool-case condition
                           (cv-literal :integer 1)
                           (cv-literal :integer 2))
             nil nil))
         (d (castam::eval-core
             (cv-bool-case condition
                           (cv-literal :integer 1)
                           (cv-literal :integer 3))
             nil nil)))
    (multiple-value-bind (ok reason)
        (castam::convert-canonical a b)
      (is (not (null ok)))
      (is (eq :equal reason)))
    (multiple-value-bind (ok reason)
        (castam::convert-canonical a d)
      (is (not ok))
      (is (keywordp reason)))))

(test core-level-strong-neutral-covers-blocked-case
  (let* ((condition (cv-global-term "user:c"))
         (a (castam::eval-core
             (cv-bool-case condition (cv-bool t) (cv-bool nil))
             nil nil))
         (b (castam::eval-core
             (cv-bool-case condition (cv-bool t) (cv-bool nil))
             nil nil))
         (c (castam::eval-core
             (cv-bool-case condition (cv-bool t) (cv-bool t))
             nil nil)))
    (is (castam::level-equal-p
         (castam::make-sem-level-neutral a)
         (castam::make-sem-level-neutral b)))
    (is (not (castam::level-equal-p
              (castam::make-sem-level-neutral a)
              (castam::make-sem-level-neutral c))))))

(test core-eval-project-and-apply-blocked-values
  (let* ((cond-var (castam::make-core-var :index 0))
         (rec-true (castam::make-core-record-value
                    :entries (list (castam::make-core-record-entry
                                    :name "x"
                                    :value (cv-literal :integer 1)))))
         (rec-false (castam::make-core-record-value
                     :entries (list (castam::make-core-record-entry
                                     :name "x"
                                     :value (cv-literal :integer 2)))))
         (blocked-rec (castam::eval-core
                       (cv-bool-case cond-var rec-true rec-false)
                       (list (castam::make-sem-neutral-var 0))
                       nil))
         (projected (castam::project-semantic-record blocked-rec "x"))
         (projected-copy (castam::project-semantic-record blocked-rec "x"))
         (projected-other (castam::project-semantic-record blocked-rec "y")))
    (is (castam::sem-blocked-case-p blocked-rec))
    (is (castam::sem-neutral-p projected))
    (is (eq :blocked
            (castam::sem-neutral-head-kind (castam::sem-neutral-head projected))))
    ;; Readback produces core-projection over core-case
    (let ((rb (castam::readback-value projected 1)))
      (is (castam::core-projection-p rb))
      (is (string= "x" (castam::core-projection-key rb)))
      (is (castam::core-case-p (castam::core-projection-object rb))))
    ;; Conversion compares blocked heads semantically
    (multiple-value-bind (ok reason)
        (castam::convert-canonical projected projected-copy)
      (is (not (null ok)))
      (is (eq :equal reason)))
    (multiple-value-bind (ok reason)
        (castam::convert-canonical projected projected-other)
      (declare (ignore reason))
      (is (not ok)))
    ;; Substitution unblocks the case and reduces the projection
    (let ((unblocked
            (castam::kernel-subst-semantic
             projected 0 (castam::eval-core (cv-bool t) nil nil))))
      (is (castam::sem-literal-p unblocked))
      (is (= 1 (castam::sem-literal-value unblocked)))))
  ;; Blocked case returning a function applied to an argument
  (let* ((cond-var (castam::make-core-var :index 0))
         (lam-true (castam::make-core-lam-group
                    :binders (list (castam::make-core-binder
                                    :name "n"
                                    :type (cv-global-term "std:Int")))
                    :body (castam::make-core-var :index 0)))
         (lam-false (castam::make-core-lam-group
                     :binders (list (castam::make-core-binder
                                     :name "n"
                                     :type (cv-global-term "std:Int")))
                     :body (cv-literal :integer 99)))
         (blocked-fn (castam::eval-core
                      (cv-bool-case cond-var lam-true lam-false)
                      (list (castam::make-sem-neutral-var 0))
                      nil))
         (applied (castam::apply-semantic-function
                   blocked-fn
                   (list (castam::eval-core (cv-literal :integer 7) nil nil)))))
    (is (castam::sem-neutral-p applied))
    (is (castam::core-app-group-p (castam::readback-value applied 1)))
    (let ((unblocked
            (castam::kernel-subst-semantic
             applied 0 (castam::eval-core (cv-bool t) nil nil))))
      (is (castam::sem-literal-p unblocked))
      (is (= 7 (castam::sem-literal-value unblocked)))))
  ;; Unsolved meta projected with .x reduces once solved
  (let* ((cell (castam::make-meta-cell :id 9999 :status :unsolved))
         (meta (castam::make-sem-meta :cell cell))
         (projected (castam::project-semantic-record meta "x")))
    (is (castam::sem-neutral-p projected))
    (is (eq projected (castam::force-semantic-value projected)))
    (setf (castam::meta-cell-status cell) :solved
          (castam::meta-cell-solution-value cell)
          (castam::make-sem-record-value
           :entries (list (castam::make-sem-record-entry
                           :name "x"
                           :value (castam::eval-core
                                   (cv-literal :integer 42) nil nil)))))
    (let ((forced (castam::force-semantic-value projected)))
      (is (castam::sem-literal-p forced))
      (is (= 42 (castam::sem-literal-value forced))))))

(test core-check-project-record-from-higher-order-blocked-case
  ;; Regression for map(xs, f) where f returns a record from an opaque-oracle branch
  (let ((checked
          (castam::check-source
           "Item = { name: String, value: Int }
Box = { items: List(Item) }
rewriteItem: Item -> Item
rewriteItem = item =>
  if item.name == \"a\" then
    { name = item.name, value = item.value + 1 }
  else
    item
rewriteBox: Box -> Box
rewriteBox = box => { items = map(box.items, rewriteItem) }
checkFirst: () -> Int
checkFirst = () =>
  let out = rewriteBox({ items = [{ name = \"a\", value = 1 }] }) in
  let @[first] = out.items else 0 in
  first.value")))
    (is (castam::checked-program-p checked))))

(test core-kernel-lazy-let-defers-unneeded-evaluation
  ;; Dependent let still forces on demand for zeta conversion
  (let ((dep-ok
          (castam::check-source
           "depProof: () -> Equal(S(S(Z)), S(S(Z)))
depProof = () =>
  let x = plus(S(Z), S(Z)) in
  let eq = Refl as Equal(x, S(S(Z))) in
  eq")))
    (is (castam::checked-program-p dep-ok)))
  ;; Non-dependent let must not force its value cell during kernel type checking
  (let* ((cell (castam::kernel-make-lazy-value
                nil (castam::empty-kernel-context)
                (cv-literal :integer 42)
                :name "x"))
         (substituted (castam::kernel-subst-semantic
                       cell 0 (cv-literal :integer 0))))
    (is (eq :uninitialized (castam::sem-cell-state cell)))
    (is (eq cell substituted))
    (is (eq :uninitialized (castam::sem-cell-state cell)))
    (let ((forced (castam::force-semantic-value cell)))
      (is (castam::sem-literal-p forced))
      (is (= 42 (castam::sem-literal-value forced)))
      (is (eq :ready (castam::sem-cell-state cell))))))
