(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun numeric-code (source)
  (let ((result (castam:check-source source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun numeric-run (source)
  (castam:run-source source))

(defun numeric-format (source)
  (let ((result (castam:run-source source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        (castam::oracle-format-value result))))

(test numeric-fixed-width-literals-and-ranges
  (is (eq :ok (numeric-code "x: Int8 = 127
y: UInt8 = 255
z: Int32 = 42
w: Int64 = 9007199254740993")))
  (is (eq :ok (numeric-code "main: () -> Float32 = () => 1.5")))
  (is (eq :ok (numeric-code "main: () -> Float32 = () => 1")))
  (is (eq :ok (numeric-code "main: () -> Float64 = () => 1.5")))
  (is (equal "\"9007199254740993\""
             (numeric-format
              "main: () -> String = () => show(9007199254740993 as Int64)")))
  (dolist (source '("x: Int8 = 128"
                    "x: Int8 = -129"
                    "x: UInt8 = -1"
                    "x: UInt8 = 256"
                    "x: Int32 = 2147483648"))
    (is (eq :integer-literal-out-of-range (numeric-code source))))
  (is (eq :type-mismatch
          (numeric-code "x: Int32 = \"no\""))))

(test numeric-fixed-width-wrapping-and-division
  (is (equal "\"-128\""
             (numeric-format
              "main: () -> String = () => show((127 as Int8) + (1 as Int8))")))
  (is (equal "\"0\""
             (numeric-format
              "main: () -> String = () => show((255 as UInt8) + (1 as UInt8))")))
  (is (equal "\"-2\""
             (numeric-format
              "main: () -> String = () => show((127 as Int8) * (2 as Int8))")))
  (is (equal "\"-128\""
             (numeric-format
              "main: () -> String = () => show(-(-128 as Int8))")))
  (is (equal "\"-3\""
             (numeric-format
              "main: () -> String = () => show((-7 as Int8) / (2 as Int8))")))
  (is (equal "\"66\""
             (numeric-format
              "main: () -> String = () => show((200 as UInt8) / (3 as UInt8))")))
  (let ((result
          (numeric-run
           "main: () -> Int8 = () => (1 as Int8) / (0 as Int8)")))
    (is (castam::diagnostic-p result))
    (is (eq :division-by-zero (castam::diagnostic-code result)))))

(test numeric-modulo
  (dolist (pair '(("7 % 3" . "1")
                  ("-7 % 3" . "-1")
                  ("7 % -3" . "1")
                  ("-7 % -3" . "-1")
                  ("0 % 5" . "0")))
    (is (equal (cdr pair)
               (numeric-format
                (format nil "main: () -> Int = () => ~A" (car pair))))))
  (is (equal "\"1\""
             (numeric-format
              "main: () -> String = () => show((7 as Int8) % (3 as Int8))")))
  (is (equal "\"-1\""
             (numeric-format
              "main: () -> String = () => show((-7 as Int8) % (3 as Int8))")))
  (is (equal "\"4\""
             (numeric-format
              "main: () -> String = () => show((200 as UInt8) % (7 as UInt8))")))
  (is (equal "1"
             (numeric-format
              "modulo: <A: Type | Mod(A)>(A, A) -> A = <A>(x, y) => x % y
main: () -> Int = () => modulo(10, 3)")))
  (let ((result (numeric-run "main: () -> Int = () => 1 % 0")))
    (is (castam::diagnostic-p result))
    (is (eq :division-by-zero (castam::diagnostic-code result)))))

(test numeric-conversions-and-cast
  (is (equal "-1"
             (numeric-format
              "main: () -> Int = () => cast(-1 as Int8)")))
  (is (equal "255"
             (numeric-format
              "main: () -> Int = () => cast(255 as UInt8)")))
  (is (equal "44"
             (numeric-format
              "main: () -> Int = () => cast(cast(300) as Int8)")))
  (is (equal "4294967295"
             (numeric-format
              "main: () -> Int = () => cast(cast(-1) as UInt32)")))
  (is (equal "-1"
             (numeric-format
              "main: () -> Int = () => cast(cast(cast(-1 as Int8) as Int) as Int16)")))
  (is (equal "255"
             (numeric-format
              "main: () -> Int = () => cast(cast(cast(255 as UInt8) as Int) as UInt16)")))
  (is (equal "255"
             (numeric-format
              "main: () -> Int = () => cast(cast(-1) as UInt8)")))
  (is (equal "-1"
             (numeric-format
              "main: () -> Int = () => cast(cast(255) as Int8)")))
  (is (equal "42"
             (numeric-format
              "main: () -> Int = () => cast(42 as Int8)")))
  (is (equal "1.0"
             (numeric-format
              "main: () -> Float = () => cast(1)")))
  (is (equal "1.0"
             (numeric-format
              "main: () -> Float32 = () => cast(1)")))
  (is (equal "42"
             (numeric-format
              "main: () -> Int32 = () => 42 as Int32")))
  (is (eq :type-mismatch
          (numeric-code
           "main: () -> Int32 = () => let x = 42 in x as Int32")))
  (is (eq :integer-literal-out-of-range
          (numeric-code "main: () -> Int8 = () => 300 as Int8"))))

(test numeric-float32
  (is (equal "1.5"
             (numeric-format "main: () -> Float32 = () => 1.5")))
  (is (equal "\"4.0\""
             (numeric-format
              "main: () -> String = () => show((1.5 as Float32) + (2.5 as Float32))")))
  (is (equal "1.5"
             (numeric-format
              "main: () -> Float = () => cast(1.5 as Float32)")))
  (is (equal "1.5"
             (numeric-format
              "main: () -> Float32 = () => cast(1.5)")))
  (is (equal "True"
             (numeric-format
              "main: () -> Bool = () => (1.5 as Float32) == (1.5 as Float32)"))))

(test numeric-float-division-by-zero
  (is (equal "Infinity"
             (numeric-format "main: () -> Float = () => 1.0 / 0.0")))
  (is (equal "-Infinity"
             (numeric-format "main: () -> Float = () => 1.0 / -0.0")))
  (is (equal "-Infinity"
             (numeric-format "main: () -> Float = () => -1.0 / 0.0")))
  (is (equal "Infinity"
             (numeric-format "main: () -> Float = () => -1.0 / -0.0")))
  (is (equal "NaN"
             (numeric-format "main: () -> Float = () => 0.0 / 0.0")))
  (is (equal "Infinity"
             (numeric-format
              "main: () -> Float32 = () => (1.0 as Float32) / (0.0 as Float32)")))
  (is (equal "NaN"
             (numeric-format
              "main: () -> Float32 = () => (0.0 as Float32) / (0.0 as Float32)")))
  (is (equal "\"Infinity\""
             (numeric-format
              "main: () -> String = () => show(1.0 / 0.0)")))
  (is (equal "\"-Infinity\""
             (numeric-format
              "main: () -> String = () => show(1.0 / -0.0)")))
  (is (equal "\"NaN\""
             (numeric-format
              "main: () -> String = () => show(0.0 / 0.0)")))
  (is (equal "False"
             (numeric-format
              "main: () -> Bool = () => (0.0 / 0.0) == (0.0 / 0.0)")))
  (is (equal "False"
             (numeric-format
              "main: () -> Bool = () => (0.0 / 0.0) < 1.0")))
  (is (equal "True"
             (numeric-format
              "main: () -> Bool = () => (1.0 / 0.0) == (1.0 / 0.0)")))
  (is (equal "\"NaN\""
             (numeric-format
              "main: () -> String = () => show((1.0 / 0.0) + (-1.0 / 0.0))")))
  (is (equal "\"NaN\""
             (numeric-format
              "main: () -> String = () => show(0.0 * (1.0 / 0.0))")))
  (is (equal "\"Infinity\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(1.0 / 0.0, 2)"
              :import-impl nil)))
  (is (equal "\"NaN\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(0.0 / 0.0, 2)"
              :import-impl nil)))
  (let ((result (numeric-run "main: () -> Int = () => 1 / 0")))
    (is (castam::diagnostic-p result))
    (is (eq :division-by-zero (castam::diagnostic-code result)))))

(test numeric-show-and-unrestricted
  (is (equal "\"1\""
             (numeric-format
              "main: () -> String = () => show(1 as Int8)")))
  (is (equal "\"1\""
             (numeric-format
              "main: () -> String = () => show(1 as Int32)")))
  (is (equal "\"1.5\""
             (numeric-format
              "main: () -> String = () => show(1.5 as Float32)")))
  (is (equal "True"
             (numeric-format
              "main: () -> Bool = () => (1 as Int32) == (1 as Int32)")))
  (is (eq :ok
          (numeric-code
           "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
main: () -> Int32 = () => useU(42 as Int32)")))
  (is (eq :ok
          (numeric-code
           "main: () -> Int32 = () => 42 as Int32"))))

(test numeric-kernel-rejects-out-of-range-literal
  (let* ((env (castam::standard-core-environment))
         (ctx (castam::empty-kernel-context))
         (int8 (castam::make-core-global :id "std:Int8"))
         (int8-type (castam::kernel-evaluate-type env ctx int8))
         (literal (castam::make-core-literal :kind :integer :value 300))
         (code
           (handler-case
               (progn
                 (castam::check-core-term env ctx literal int8-type)
                 nil)
             (castam::core-type-error (condition)
               (castam::core-type-error-code condition)))))
    (is (eq :integer-literal-out-of-range code))))

(test numeric-ffi-descriptors-and-marshalling
  (dolist (descriptor '("i8" "i16" "i32" "i64"
                        "u8" "u16" "u32" "u64"
                        "f32" "f64"))
    (is (castam::ffi-pure-scalar-p descriptor)))
  (let ((coerced
          (castam::foreign-descriptor-coerce-argument
           (castam::make-rt-integer :value 127) "i8" nil)))
    (is (= 127 (castam::rt-integer-value coerced))))
  (is (eq :ffi-value-out-of-range
          (runtime-error-code*
           (lambda ()
             (castam::foreign-descriptor-coerce-argument
              (castam::make-rt-integer :value 128) "i8" nil)))))
  (is (eq :ffi-value-out-of-range
          (runtime-error-code*
           (lambda ()
             (castam::foreign-descriptor-coerce-argument
              (castam::make-rt-integer :value -1) "u8" nil)))))
  (let ((wrapped (castam::foreign-descriptor-wrap-result 1.5d0 "f32")))
    (is (castam::rt-float-p wrapped))
    (is (typep (castam::rt-float-value wrapped) 'single-float)))
  (is (eq :ffi-value-out-of-range
          (runtime-error-code*
           (lambda ()
             (castam::foreign-descriptor-wrap-result 128 "i8"))))))

(test numeric-format-stdlib-module
  (is (equal "\"ff\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => showIntHex(255)"
              :import-impl nil)))
  (is (equal "\"-ff\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => showIntHex(-255)"
              :import-impl nil)))
  (is (equal "\"1010\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => showIntBinary(10)"
              :import-impl nil)))
  (is (equal "Some(\"z\")"
             (stdlib-format-module
              "std:format"
              "main: () -> Maybe(String) = () => showIntBase(35, 36)"
              :import-impl nil)))
  (is (equal "None"
             (stdlib-format-module
              "std:format"
              "main: () -> Maybe(String) = () => showIntBase(35, 1)"
              :import-impl nil)))
  (is (equal "\"3.14\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(3.14159, 2)"
              :import-impl nil)))
  (is (equal "\"1.2000\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(1.2, 4)"
              :import-impl nil)))
  (is (equal "\"2\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(2.5, 0)"
              :import-impl nil)))
  (is (equal "\"4\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(3.5, 0)"
              :import-impl nil)))
  (is (equal "\"-0.00\""
             (stdlib-format-module
              "std:format"
              "main: () -> String = () => formatFixed(-0.0, 2)"
              :import-impl nil))))

(test float-parse-rounding-and-subnormal-contract
  ;; Runtime floatParse handler path returns the subnormal for 5e-324.
  (is (equal "True"
             (stdlib-format-module
              "std:float"
              "main: () -> Bool = () => let @Some(v) = parse(\"5e-324\") else False in 0.0 < v"
              :import-impl nil)))
  (is (equal "True"
             (stdlib-format-module
              "std:float"
              "main: () -> Bool = () => let @Some(v) = parse(\"0.1\") else False in v == 0.1"
              :import-impl nil)))
  (multiple-value-bind (ok v) (castam::oracle-parse-float-string "0.1")
    (is (eq t ok))
    (when ok (is (= v 0.1d0))))
  (multiple-value-bind (ok v) (castam::oracle-parse-float-string "5e-324")
    (is (eq t ok))
    (when ok
      (is (> v 0.0d0))
      (is (< v 1.0d-320))))
  (multiple-value-bind (ok v) (castam::oracle-parse-float-string "9007199254740994")
    (is (eq t ok))
    (when ok (is (= v 9007199254740994.0d0))))
  (multiple-value-bind (ok v) (castam::oracle-parse-float-string "1e309")
    (declare (ignore v))
    (is (not ok)))
  (multiple-value-bind (ok v) (castam::oracle-parse-float-string "1e-99999")
    (is (eq t ok))
    (when ok (is (= v 0.0d0))))
  (dolist (bad '("" "." "#x10" "1d3" "foo" " 1.0" "1.0 " "1e"))
    (multiple-value-bind (ok v) (castam::oracle-parse-float-string bad)
      (declare (ignore v))
      (is (not ok))))
  (dolist (good '("0.5" "1." ".5" "+1.5e2" "-2.5e-1"))
    (multiple-value-bind (ok v) (castam::oracle-parse-float-string good)
      (declare (ignore v))
      (is (eq t ok)))))

(test float-non-finite-rounding-runtime-error
  (dolist (expr '("F.floor(1.0 / 0.0)"
                  "F.ceil(0.0 / 0.0)"
                  "F.round(0.0 / 0.0)"))
    (let* ((root (modules-make-project
                  "main"
                  (format nil "F = import(\"std:float\")~%main: () -> Int = () => ~A" expr)))
           (result (unwind-protect
                        (castam:run-project root :module "main")
                     (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
      (is (castam::diagnostic-p result))
      (when (castam::diagnostic-p result)
        (is (eq :invalid-argument (castam::diagnostic-code result)))))))
