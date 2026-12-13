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
