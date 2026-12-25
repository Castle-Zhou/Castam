(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun runtime-interface-recording-backend (calls)
  (let ((base castam::*cl-runtime-backend*))
    (flet ((record (operation function)
             (lambda (&rest arguments)
               (push operation (car calls))
               (apply function arguments))))
      (castam::make-runtime-backend
       :name :recording
       :resolve-primitive
       (record :resolve-primitive
               (castam::runtime-backend-resolve-primitive base))
       :invoke-primitive
       (record :invoke-primitive
               (castam::runtime-backend-invoke-primitive base))
       :invoke-foreign
       (record :invoke-foreign
               (castam::runtime-backend-invoke-foreign base))
       :register-foreign-adapter
       (record :register-foreign-adapter
               (castam::runtime-backend-register-foreign-adapter base))
       :lookup-foreign-adapter
       (record :lookup-foreign-adapter
               (castam::runtime-backend-lookup-foreign-adapter base))
       :literal-value
       (record :literal-value
               (castam::runtime-backend-literal-value base))
       :boolean-constructor
       (record :boolean-constructor
               (castam::runtime-backend-boolean-constructor base))
       :condition-boolean
       (record :condition-boolean
               (castam::runtime-backend-condition-boolean base))
       :format-value
       (record :format-value
               (castam::runtime-backend-format-value base))
       :values-equal-p
       (record :values-equal-p
               (castam::runtime-backend-values-equal-p base))
       :release-value
       (record :release-value
               (castam::runtime-backend-release-value base))
       :make-io-witness
       (record :make-io-witness
               (castam::runtime-backend-make-io-witness base))
       :make-osworld-handle
       (record :make-osworld-handle
               (castam::runtime-backend-make-osworld-handle base))
       :eval-term
       (record :eval-term
               (castam::runtime-backend-eval-term base))))))

(defun runtime-interface-error-code (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (castam::runtime-error (condition)
      (castam::runtime-error-code condition))))

(test runtime-interface-dispatches-all-operations
  (let* ((calls (list nil))
         (backend (runtime-interface-recording-backend calls))
         (castam::*runtime-backend* backend)
         (castam::*foreign-effect-adapters* (make-hash-table :test #'equal)))
    (let* ((primitive (castam::lookup-oracle-primitive "std:addInt")))
      (is (castam::rt-primitive-p primitive))
      (let ((sum (castam::apply-oracle-primitive
                  primitive
                  (list (castam::make-rt-integer :value 1)
                        (castam::make-rt-integer :value 2))
                  nil)))
        (is (castam::rt-integer-p sum))
        (is (= 3 (castam::rt-integer-value sum)))))
    (let ((literal (castam::oracle-literal-value
                    (castam::make-erased-literal :kind :integer :value 5))))
      (is (castam::rt-integer-p literal))
      (is (= 5 (castam::rt-integer-value literal))))
    (let* ((true-value (castam::oracle-boolean-constructor t))
           (false-value (castam::oracle-boolean-constructor nil)))
      (is (eq t (castam::oracle-condition-boolean true-value)))
      (is (eq nil (castam::oracle-condition-boolean false-value)))
      (is (equal "True" (castam::oracle-format-value true-value)))
      (is (castam::oracle-primitive-equal true-value true-value))
      (is (not (castam::oracle-primitive-equal true-value false-value))))
    (let ((io (castam::runtime-make-io-witness))
          (world (castam::runtime-make-osworld-handle :ready :token "w0")))
      (is (castam::rt-io-witness-p io))
      (is (castam::rt-handle-p world))
      (is (eq :ready (castam::rt-handle-state world)))
      (is (equal "w0" (castam::rt-handle-token world))))
    (let ((adapter (lambda () :ok)))
      (is (eq adapter (castam::register-foreign-effect-adapter
                       "lib" "sym" adapter)))
      (is (eq adapter (castam::foreign-effect-adapter "lib" "sym"))))
    (let* ((foreign
             (castam::make-rt-foreign
              :id "m:sqrt"
              :binding (list :library "libm" :symbol "sqrt" :abi "c"
                             :purity "pure" :args '("f64") :result "f64"
                             :failure "none")))
           (result (castam::apply-foreign-oracle
                    foreign
                    (list (castam::make-rt-float :value 9.0d0))
                    nil)))
      (is (castam::rt-float-p result))
      (is (= 3.0d0 (castam::rt-float-value result))))
    (let* ((channel (castam::make-rt-channel :capacity 1))
           (sender (castam::make-rt-sender :channel channel)))
      (is (null (castam::release-runtime-value sender)))
      (is (castam::rt-channel-tx-closed channel)))
    (let* ((program (castam::make-erased-program :definitions nil))
           (value (castam::eval-erased-term
                   (castam::make-erased-literal :kind :integer :value 7)
                   program)))
      (is (castam::rt-integer-p value))
      (is (= 7 (castam::rt-integer-value value))))
    (dolist (operation '(:resolve-primitive :invoke-primitive
                         :invoke-foreign :register-foreign-adapter
                         :lookup-foreign-adapter :literal-value
                         :boolean-constructor :condition-boolean
                         :format-value :values-equal-p :release-value
                         :make-io-witness :make-osworld-handle :eval-term))
      (is (member operation (car calls)))))
  (let* ((calls (list nil))
         (backend (runtime-interface-recording-backend calls))
         (value (let ((castam::*runtime-backend* backend))
                  (castam:run-source "main: () -> Int = () => 1 + 2"))))
    (is (castam::rt-integer-p value))
    (is (= 3 (castam::rt-integer-value value)))
    (is (member :eval-term (car calls)))
    (is (member :literal-value (car calls)))
    (is (member :resolve-primitive (car calls)))
    (is (member :invoke-primitive (car calls)))))

(test runtime-interface-value-representation-contract
  (let* ((integer (castam::oracle-literal-value
                   (castam::make-erased-literal :kind :integer :value 42)))
         (float (castam::oracle-literal-value
                 (castam::make-erased-literal :kind :float :value 1.5d0)))
         (string (castam::oracle-literal-value
                  (castam::make-erased-literal :kind :string :value "hi")))
         (character (castam::oracle-literal-value
                     (castam::make-erased-literal :kind :character :value #\x))))
    (is (castam::rt-integer-p integer))
    (is (= 42 (castam::rt-integer-value integer)))
    (is (castam::rt-float-p float))
    (is (= 1.5d0 (castam::rt-float-value float)))
    (is (castam::rt-string-p string))
    (is (equal "hi" (castam::rt-string-value string)))
    (is (castam::rt-char-p character))
    (is (char= #\x (castam::rt-char-value character)))
    (is (equal "42" (castam::oracle-format-value integer)))
    (is (equal "1.5" (castam::oracle-format-value float)))
    (is (equal "\"hi\"" (castam::oracle-format-value string)))
    (is (equal "'x'" (castam::oracle-format-value character))))
  (is (eq :invalid-erased-term
          (runtime-interface-error-code
           (lambda ()
             (castam::oracle-literal-value
              (castam::make-erased-literal
               :kind :integer :value "not-an-integer"))))))
  (let* ((true-value (castam::oracle-boolean-constructor t))
         (false-value (castam::oracle-boolean-constructor nil)))
    (is (castam::rt-constructor-p true-value))
    (is (equal "std:True" (castam::rt-constructor-unique-id true-value)))
    (is (equal "std:False" (castam::rt-constructor-unique-id false-value)))
    (is (eq t (castam::oracle-condition-boolean true-value)))
    (is (eq nil (castam::oracle-condition-boolean false-value)))
    (is (eq :not-a-boolean
            (runtime-interface-error-code
             (lambda ()
               (castam::oracle-condition-boolean
                (castam::make-rt-integer :value 1)))))))
  (let* ((one (castam::make-rt-integer :value 1))
         (two (castam::make-rt-integer :value 2))
         (same (castam::make-rt-integer :value 1))
         (left (castam::make-rt-record
                :slots (list one
                             (castam::make-rt-array
                              :elements (vector one two)))))
         (right (castam::make-rt-record
                 :slots (list same
                              (castam::make-rt-array
                               :elements (vector same two)))))
         (different (castam::make-rt-record
                     :slots (list two
                                  (castam::make-rt-array
                                   :elements (vector one two))))))
    (is (castam::oracle-primitive-equal one same))
    (is (not (castam::oracle-primitive-equal one two)))
    (is (castam::oracle-primitive-equal left right))
    (is (not (castam::oracle-primitive-equal left different)))
    (is (not (castam::oracle-primitive-equal
              one (castam::make-rt-string :value "1"))))
    (is (castam::oracle-primitive-equal
         (castam::make-rt-handle :token "h1")
         (castam::make-rt-handle :token "h1")))
    (is (not (castam::oracle-primitive-equal
              (castam::make-rt-handle :token "h1")
              (castam::make-rt-handle :token "h2"))))))

(test runtime-interface-effect-token-and-osworld-contract
  (let* ((exec (castam::make-runtime-exec
                :context (castam::make-runtime-context
                          :session (castam::make-runtime-session
                                    :program-arguments (list "arg1")))))
         (world (castam::runtime-make-osworld-handle :ready :token "w-init"))
         (io (castam::runtime-make-io-witness)))
    (let* ((start
             (castam::apply-oracle-primitive
              (castam::lookup-oracle-primitive "std:osStart")
              (list world) nil exec))
           (slots (castam::rt-record-slots start))
           (running-world (first slots))
           (io1 (second slots))
           (args (third slots)))
      (is (= 3 (length slots)))
      (is (castam::rt-handle-p running-world))
      (is (eq :os-world (castam::rt-handle-representation running-world)))
      (is (eq :running (castam::rt-handle-state running-world)))
      (is (castam::rt-io-witness-p io1))
      (is (equal "[\"arg1\"]"
                 (castam::oracle-format-value args)))
      (let* ((result nil)
             (printed
               (with-output-to-string (stream)
                 (let ((*standard-output* stream))
                   (setf result
                         (castam::apply-oracle-primitive
                          (castam::lookup-oracle-primitive "std:osPrint")
                          (list (castam::make-rt-string :value "hello") io1)
                          nil))))))
        (is (castam::rt-record-p result))
        (is (= 2 (length (castam::rt-record-slots result))))
        (is (castam::rt-record-p (first (castam::rt-record-slots result))))
        (is (null (castam::rt-record-slots
                   (first (castam::rt-record-slots result)))))
        (is (eq io1 (second (castam::rt-record-slots result))))
        (is (equal "hello" printed)))
      (is (eq :invalid-osworld-token
              (runtime-interface-error-code
               (lambda ()
                 (castam::apply-oracle-primitive
                  (castam::lookup-oracle-primitive "std:osExit")
                  (list world io1) nil)))))
      (is (eq :invalid-argument
              (runtime-interface-error-code
               (lambda ()
                 (castam::apply-oracle-primitive
                  (castam::lookup-oracle-primitive "std:osExitFailure")
                  (list running-world
                        (castam::make-rt-integer :value 0)
                        io1)
                  nil)))))
      (let ((done
              (castam::apply-oracle-primitive
               (castam::lookup-oracle-primitive "std:osExitWithCode")
               (list running-world
                     (castam::make-rt-integer :value 7)
                     io1)
               nil)))
        (is (castam::rt-handle-p done))
        (is (eq :done (castam::rt-handle-state done)))
        (is (= 7 (castam::rt-handle-exit-code done))))))
  (let* ((io (castam::runtime-make-io-witness))
         (channel-result
           (castam::apply-oracle-primitive
            (castam::lookup-oracle-primitive "std:channel")
            (list (castam::oracle-rt-nat 1) io)
            nil))
         (slots (castam::rt-record-slots channel-result))
         (tx (first slots))
         (rx (second slots))
         (io1 (third slots))
         (channel (castam::rt-sender-channel tx)))
    (is (castam::rt-sender-p tx))
    (is (castam::rt-receiver-p rx))
    (is (castam::rt-io-witness-p io1))
    (is (not (castam::rt-channel-tx-closed channel)))
    (is (not (castam::rt-channel-rx-closed channel)))
    (castam::release-runtime-value
     (castam::make-rt-record :slots (list tx)))
    (is (castam::rt-channel-tx-closed channel))
    (let* ((io2 (castam::runtime-make-io-witness))
           (results
             (castam::rt-record-slots
              (castam::apply-oracle-primitive
               (castam::lookup-oracle-primitive "std:channel")
               (list (castam::oracle-rt-nat 1) io2)
               nil)))
           (rx2 (second results)))
      (castam::release-runtime-value rx2)
      (is (castam::rt-channel-rx-closed
           (castam::rt-receiver-channel rx2))))))

(test runtime-interface-handle-and-foreign-contract
  (let ((handle (castam::foreign-descriptor-wrap-result
                 "token-1" '(:handle "Device"))))
    (is (castam::rt-handle-p handle))
    (is (equal "token-1" (castam::rt-handle-token handle)))
    (is (equal "Device" (castam::rt-handle-representation handle)))
    (is (eq :live (castam::rt-handle-state handle)))
    (is (equal (list :handle "Device" :token "token-1")
               (castam::foreign-descriptor-coerce-argument
                handle '(:handle "Device") nil)))
    (is (eq :ffi-handle-mismatch
            (runtime-interface-error-code
             (lambda ()
               (castam::foreign-descriptor-coerce-argument
                handle '(:handle "Other") nil)))))
    (let ((closed (castam::make-rt-handle
                   :token "closed"
                   :representation "Device"
                   :state :closed)))
      (is (eq :ffi-handle-mismatch
              (runtime-interface-error-code
               (lambda ()
                 (castam::foreign-descriptor-coerce-argument
                  closed '(:handle "Device") nil))))))))

(test runtime-interface-scheduler-contract
  (let* ((calls (list nil))
         (backend (runtime-interface-recording-backend calls))
         (result
           (let ((castam::*runtime-backend* backend))
             (castam:run-source
              "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(1, io0) in
  let sr = channelSend<Int>(tx, 7, io1) in
  let @{ res = result, io2 = io } = sr in
  let @Sent = res else os.exitWithCode(w1, 1, io2) in
  let rr = channelRecv<Int>(rx, io2) in
  let @{ res2 = result, io3 = io } = rr in
  let @Msg(v) = res2 else os.exitWithCode(w1, 2, io3) in
  os.exitWithCode(w1, v, io3)"))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 7 (castam::rt-handle-exit-code result)))
    (is (member :eval-term (car calls)))
    (is (member :make-osworld-handle (car calls)))
    (is (member :make-io-witness (car calls)))
    (is (member :invoke-primitive (car calls))))
  (let* ((calls (list nil))
         (backend (runtime-interface-recording-backend calls))
         (channel (castam::make-rt-channel :capacity 1))
         (sender (castam::make-rt-sender :channel channel))
         (term
           (castam::make-erased-let
            :binder "unused"
            :value (castam::make-erased-runtime-value :value sender)
            :body (castam::make-erased-literal :kind :integer :value 1)
            :release-p t))
         (value
           (let ((castam::*runtime-backend* backend))
             (castam::eval-erased-term
              term
              (castam::make-erased-program :definitions nil)))))
    (is (castam::rt-integer-p value))
    (is (= 1 (castam::rt-integer-value value)))
    (is (castam::rt-channel-tx-closed channel))
    (is (member :release-value (car calls)))))
