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
